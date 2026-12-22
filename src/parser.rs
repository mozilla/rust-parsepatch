use log::trace;
use std::fmt::{self, Debug, Display, Formatter};
use std::fs::File;
use std::io::Read;
use std::path::PathBuf;
use std::result;

#[derive(Debug)]
pub enum ParsepatchError {
    InvalidHunkHeader(usize),
    NewModeExpected(usize),
    NoFilename(usize),
    IOError(String),
    InvalidString(usize),
}

pub type Result<T> = result::Result<T, ParsepatchError>;

impl Display for ParsepatchError {
    fn fmt(&self, f: &mut Formatter) -> result::Result<(), fmt::Error> {
        match self {
            ParsepatchError::InvalidHunkHeader(n) => {
                writeln!(f, "Invalid hunk header at line {}", n)
            }
            ParsepatchError::NewModeExpected(n) => {
                writeln!(f, "New mode expected after old mode at line {}", n)
            }
            ParsepatchError::NoFilename(n) => writeln!(f, "Cannot get filename at line {}", n),
            ParsepatchError::IOError(s) => writeln!(f, "Cannot read the file {}", s),
            ParsepatchError::InvalidString(n) => writeln!(f, "Invalid utf-8 at line {}", n),
        }
    }
}

/// A type to handle lines in a diff
pub trait Diff {
    /// Set the file info
    fn set_info(
        &mut self,
        old_name: &str,
        new_name: &str,
        op: FileOp,
        binary_sizes: Option<Vec<BinaryHunk>>,
        file_mode: Option<FileMode>,
    );

    /// Add a line in the diff
    ///
    /// If a line is added (+) then old_line is 0 and new_line is the line in the destination file.
    ///
    /// If a line is removed (-) then old_line is the line in the source file and new_line is 0.
    ///
    /// If a line is nothing ( ) then old_line is the line in the source file and new_line is the line in the destination file.
    fn add_line(&mut self, old_line: u32, new_line: u32, line: &[u8]);

    /// A new hunk is created
    fn new_hunk(&mut self);

    /// Close the diff: no more lines will be added
    fn close(&mut self);
}

/// An enum containing the size of binary hunks
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum BinaryHunk {
    Literal(usize),
    Delta(usize),
}

/// File mode change
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct FileMode {
    pub old: u32,
    pub new: u32,
}

/// A type to handle patch
pub trait Patch<D: Diff> {
    /// Create a new diff where lines will be added
    fn new_diff(&mut self) -> &mut D;

    /// Close the patch
    fn close(&mut self);
}

/// The different file operation
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum FileOp {
    /// The file is new with its mode
    New(u32),
    /// The file is deleted with its mode
    Deleted(u32),
    /// The file is renamed
    Renamed,
    /// The file is copied
    Copied,
    /// The file is touched
    None,
}

impl FileOp {
    pub fn is_new_or_deleted(self) -> bool {
        matches!(self, FileOp::New(_) | FileOp::Deleted(_))
    }
}

/// Type to read a patch
pub struct PatchReader<'a> {
    buf: &'a [u8],
    line: usize,
}

pub struct LineReader<'a> {
    pub buf: &'a [u8],
    line: usize,
}

impl<'a> Debug for LineReader<'a> {
    fn fmt(&self, f: &mut Formatter) -> fmt::Result {
        write!(f, "buffer: !{}!", std::str::from_utf8(self.buf).unwrap())
    }
}

impl<'a> LineReader<'a> {
    fn is_diff(&self) -> bool {
        self.buf.starts_with(b"diff -")
    }

    fn is_binary(&self) -> bool {
        self.buf == b"GIT binary patch"
            || (self.buf.starts_with(b"Binary files ") && self.buf.ends_with(b" differ"))
    }

    fn is_index(&self) -> bool {
        self.buf.starts_with(b"index ")
            || self.buf.starts_with(b"similarity index ")
            || self.buf.starts_with(b"dissimilarity index ")
    }

    fn is_triple_minus(&self) -> bool {
        self.buf.starts_with(b"--- ")
    }

    fn is_triple_plus(&self) -> bool {
        self.buf.starts_with(b"+++ ")
    }

    fn get_line(&self) -> usize {
        self.line
    }

    pub fn parse_numbers(&self) -> Result<(u32, u32, u32, u32)> {
        let buf = self
            .buf
            .strip_prefix(b"@@ -")
            .ok_or(ParsepatchError::InvalidHunkHeader(self.line))?;

        // NUMS_PAT = re.compile(r'^@@ -([0-9]+),?([0-9]+)? \+([0-9]+),?([0-9]+)? @@')
        let iter = &mut buf.iter();
        let old_start = iter
            .take_while(|&&c| c.is_ascii_digit())
            .fold(0, |r, &c| r * 10 + u32::from(c - b'0'));

        let c = *iter
            .next()
            .ok_or_else(|| ParsepatchError::InvalidHunkHeader(self.get_line()))?;
        let old_lines = if c.is_ascii_digit() {
            iter.take_while(|&&c| c.is_ascii_digit())
                .fold(u32::from(c - b'0'), |r, &c| r * 10 + u32::from(c - b'0'))
        } else {
            1
        };

        if c != b'+' {
            iter.find(|&&c| c == b'+');
        }

        let new_start = iter
            .take_while(|&&c| c.is_ascii_digit())
            .fold(0, |r, &c| r * 10 + u32::from(c - b'0'));

        let c = *iter
            .next()
            .ok_or_else(|| ParsepatchError::InvalidHunkHeader(self.get_line()))?;
        let new_lines = if c.is_ascii_digit() {
            iter.take_while(|&&c| c.is_ascii_digit())
                .fold(u32::from(c - b'0'), |r, &c| r * 10 + u32::from(c - b'0'))
        } else {
            1
        };

        Ok((old_start, old_lines, new_start, new_lines))
    }

    fn get_filename(buf: &[u8], line: usize) -> Result<&str> {
        let mut iter = buf.iter();
        let pos1 = iter
            .position(|c| *c != b' ')
            .ok_or(ParsepatchError::NoFilename(line))?;
        let pos2 = iter.position(|c| *c == b'\t');
        let buf = if let Some(pos2) = pos2 {
            unsafe { buf.get_unchecked(pos1..=pos1 + pos2) }
        } else {
            unsafe { buf.get_unchecked(pos1..) }
        };
        let buf = if let Some(start) = buf.get(..2) {
            if start == b"a/" || start == b"b/" {
                unsafe { buf.get_unchecked(2..) }
            } else {
                buf
            }
        } else {
            buf
        };

        if buf == b"/dev/null" {
            Ok("")
        } else {
            std::str::from_utf8(buf).map_err(|_| ParsepatchError::InvalidString(line))
        }
    }

    fn get_file<'b>(slice: Option<&'b [u8]>, starter: &[u8]) -> &'b [u8] {
        if let Some(path) = slice {
            if let Some(start) = path.get(..2) {
                if start == starter {
                    unsafe { path.get_unchecked(2..) }
                } else {
                    path
                }
            } else {
                path
            }
        } else {
            &[]
        }
    }

    fn parse_files(&self) -> Result<(&str, &str)> {
        // We know we start with 'diff '
        let buf = unsafe { self.buf.get_unchecked(5..) };
        let mut iter = buf.split(|c| *c == b' ');

        // skip --git or -r
        iter.next();

        let old_path = LineReader::get_file(iter.next(), b"a/");
        let new_path = LineReader::get_file(iter.next(), b"b/");

        let old = std::str::from_utf8(old_path)
            .map_err(|_| ParsepatchError::InvalidString(self.get_line()))?;
        let new = std::str::from_utf8(new_path)
            .map_err(|_| ParsepatchError::InvalidString(self.get_line()))?;

        Ok((old, new))
    }

    fn parse_mode(&self, start: &'static str) -> Result<u32> {
        let mode = self
            .buf
            .strip_prefix(start.as_bytes())
            .and_then(|buf| std::str::from_utf8(buf).ok())
            .and_then(|mode| u32::from_str_radix(mode, 8).ok());
        mode.ok_or(ParsepatchError::InvalidHunkHeader(self.line))
    }

    // Git's rename/copy headers contain repository-relative paths without diff prefixes.
    fn operation_path(&self, prefix: &str) -> Result<&'a str> {
        let path = self
            .buf
            .strip_prefix(prefix.as_bytes())
            .filter(|path| !path.is_empty())
            .ok_or(ParsepatchError::NoFilename(self.line))?;
        std::str::from_utf8(path).map_err(|_| ParsepatchError::InvalidString(self.line))
    }
}

impl<'a> PatchReader<'a> {
    /// Read a patch from the given path
    pub fn by_path<D: Diff, P: Patch<D>>(path: &PathBuf, patch: &mut P) -> Result<()> {
        match File::open(path) {
            Ok(mut reader) => {
                let mut data = Vec::new();
                reader
                    .read_to_end(&mut data)
                    .map_err(|_| ParsepatchError::IOError(format!("{:?}", path)))?;
                PatchReader::by_buf(&data, patch)
            }
            _ => Err(ParsepatchError::IOError(format!("{:?}", path))),
        }
    }

    /// Read a patch from the given buffer
    pub fn by_buf<D: Diff, P: Patch<D>>(buf: &[u8], patch: &mut P) -> Result<()> {
        PatchReader { buf, line: 1 }.parse(patch)
    }

    fn parse<D: Diff, P: Patch<D>>(&mut self, patch: &mut P) -> Result<()> {
        while let Some(line) = self.next_line() {
            if line.is_diff() {
                self.parse_diff(line, patch)?;
            } else if line.is_triple_minus() {
                // In a Git patch, a leading "--- " can be part of the commit message.
                let marker = b"\ndiff -";
                if let Some(pos) = self.buf.windows(marker.len()).position(|w| w == marker) {
                    self.line += self.buf[..=pos].iter().filter(|&&c| c == b'\n').count();
                    self.buf = &self.buf[pos + 1..];
                } else {
                    self.parse_minus(line, FileOp::None, None, None, patch)?;
                }
            }
        }
        patch.close();
        Ok(())
    }

    fn parse_diff<D: Diff, P: Patch<D>>(
        &mut self,
        header: LineReader,
        patch: &mut P,
    ) -> Result<()> {
        let mut op = FileOp::None;
        let mut file_mode = None;
        let mut paths = None;
        let mut binary_sizes = None;
        let mut has_header = false;

        // Index and (dis)similarity headers can be ignored in any position.
        while let Some(line) = self.next_if(|line| !line.is_diff() && !line.buf.is_empty()) {
            if line.is_triple_minus() {
                return self.parse_minus(line, op, file_mode, paths, patch);
            }
            if line.is_binary() {
                has_header = true;
                binary_sizes = Some(self.skip_binary());
                break;
            }
            if line.buf.starts_with(b"old mode ") {
                let old = line.parse_mode("old mode ")?;
                let new = self
                    .next_line()
                    .ok_or(ParsepatchError::NewModeExpected(self.line))?;
                let new = new
                    .parse_mode("new mode ")
                    .map_err(|_| ParsepatchError::NewModeExpected(new.line))?;
                file_mode = Some(FileMode { old, new });
            } else if line.buf.starts_with(b"new file") {
                op = FileOp::New(line.parse_mode("new file mode ")?);
            } else if line.buf.starts_with(b"deleted file") {
                op = FileOp::Deleted(line.parse_mode("deleted file mode ")?);
            } else if line.buf.starts_with(b"rename from") {
                op = FileOp::Renamed;
                paths = Some(self.operation_paths(line, "rename from ", "rename to ")?);
            } else if line.buf.starts_with(b"copy from") {
                op = FileOp::Copied;
                paths = Some(self.operation_paths(line, "copy from ", "copy to ")?);
            } else if !has_header && !line.is_index() {
                // Not a diff header (e.g. some text in the commit message).
                return Ok(());
            }
            has_header = true;
        }

        // Only a Git diff can stand alone without any file headers.
        if !has_header && !header.buf.starts_with(b"diff --git ") {
            return Ok(());
        }

        let (old, new) = match paths {
            Some(paths) => paths,
            None => header.parse_files()?,
        };
        trace!("{:?}: {} -> {}", op, old, new);
        let diff = patch.new_diff();
        diff.set_info(old, new, op, binary_sizes, file_mode);
        diff.close();
        Ok(())
    }

    fn operation_paths(
        &mut self,
        line: LineReader<'a>,
        from: &str,
        to: &str,
    ) -> Result<(&'a str, &'a str)> {
        let old = line.operation_path(from)?;
        let new = self
            .next_line()
            .ok_or(ParsepatchError::NoFilename(self.line))?
            .operation_path(to)?;
        Ok((old, new))
    }

    fn parse_minus<D: Diff, P: Patch<D>>(
        &mut self,
        minus: LineReader,
        op: FileOp,
        file_mode: Option<FileMode>,
        paths: Option<(&str, &str)>,
        patch: &mut P,
    ) -> Result<()> {
        let plus = self
            .next_line()
            .ok_or(ParsepatchError::InvalidHunkHeader(self.line))?;
        if !plus.is_triple_plus() {
            return Ok(());
        }
        let (old, new) = match paths {
            Some(paths) => paths,
            None => (
                LineReader::get_filename(&minus.buf[3..], minus.line)?,
                LineReader::get_filename(&plus.buf[3..], plus.line)?,
            ),
        };

        trace!("{:?}: {} -> {}", op, old, new);
        let diff = patch.new_diff();
        diff.set_info(old, new, op, None, file_mode);
        let mut hunk = self
            .next_line()
            .ok_or(ParsepatchError::InvalidHunkHeader(self.line))?;
        loop {
            let (o1, o2, n1, n2) = hunk.parse_numbers()?;
            self.parse_hunk(o1, o2, n1, n2, diff);
            match self.next_if(|line| line.buf.starts_with(b"@@ -")) {
                Some(next) => hunk = next,
                None => break,
            }
        }
        diff.close();
        Ok(())
    }

    fn parse_hunk<D: Diff>(
        &mut self,
        mut old_count: u32,
        mut old_lines: u32,
        mut new_count: u32,
        mut new_lines: u32,
        diff: &mut D,
    ) {
        diff.new_hunk();

        while let Some(line) = self.next_if(Self::hunk_change) {
            if let Some(first) = line.buf.first() {
                match *first {
                    b'-' => {
                        diff.add_line(old_count, 0, unsafe { line.buf.get_unchecked(1..) });
                        old_count += 1;
                        old_lines -= 1;
                    }
                    b'+' => {
                        diff.add_line(0, new_count, unsafe { line.buf.get_unchecked(1..) });
                        new_count += 1;
                        new_lines -= 1;
                    }
                    b' ' => {
                        diff.add_line(old_count, new_count, unsafe { line.buf.get_unchecked(1..) });
                        old_count += 1;
                        new_count += 1;
                        old_lines -= 1;
                        new_lines -= 1;
                    }
                    _ => {}
                }
            } else {
                diff.add_line(old_count, new_count, b"");
                old_count += 1;
                new_count += 1;
                old_lines -= 1;
                new_lines -= 1;
            }
            if old_lines == 0 && new_lines == 0 {
                break;
            }
        }
    }

    fn next_line(&mut self) -> Option<LineReader<'a>> {
        self.next_if(|_| true)
    }

    // Leave the line for the next parser if it doesn't match.
    fn next_if(&mut self, accept: impl FnOnce(&LineReader) -> bool) -> Option<LineReader<'a>> {
        let raw = self.buf.split_inclusive(|&c| c == b'\n').next()?;
        let buf = raw
            .strip_suffix(b"\r\n")
            .or_else(|| raw.strip_suffix(b"\n"))
            .unwrap_or(raw);
        let line = LineReader {
            buf,
            line: self.line,
        };
        if !accept(&line) {
            return None;
        }
        self.buf = &self.buf[raw.len()..];
        self.line += 1;
        Some(line)
    }

    fn skip_until_empty_line(&mut self) {
        while let Some(line) = self.next_line() {
            if line.buf.is_empty() {
                break;
            }
        }
    }

    fn parse_usize(buf: &[u8]) -> usize {
        buf.iter()
            .take_while(|&&c| c.is_ascii_digit())
            .fold(0, |r, &c| r * 10 + usize::from(c - b'0'))
    }

    fn skip_binary(&mut self) -> Vec<BinaryHunk> {
        let mut sizes = Vec::new();
        loop {
            if let Some(size) = self.buf.strip_prefix(b"literal ") {
                sizes.push(BinaryHunk::Literal(Self::parse_usize(size)));
            } else if let Some(size) = self.buf.strip_prefix(b"delta ") {
                sizes.push(BinaryHunk::Delta(Self::parse_usize(size)));
            } else {
                break;
            }
            self.skip_until_empty_line();
        }
        sizes
    }

    fn hunk_change(line: &LineReader) -> bool {
        if let Some(c) = line.buf.first() {
            let c = *c;
            c == b'-' || c == b'+' || c == b' ' || line.buf.starts_with(b"\\ No newline")
        } else {
            true
        }
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    #[test]
    fn test_numbers() {
        let cases = [
            ("@@ -123,456 +789,101112 @@", (123, 456, 789, 101112)),
            ("@@ -123 +789,101112 @@", (123, 1, 789, 101112)),
            ("@@ -123,456 +789 @@", (123, 456, 789, 1)),
            ("@@ -123 +789 @@", (123, 1, 789, 1)),
        ];
        for c in cases.iter() {
            let buf = c.0.as_bytes();
            let line = LineReader { buf, line: 1 };
            assert_eq!(line.parse_numbers().unwrap(), c.1);
        }
    }

    #[test]
    fn test_get_filename() {
        let cases = [
            (" a/hello/world", "hello/world"),
            (" b/world/hello", "world/hello"),
            ("  a/hello/world", "hello/world"),
            ("   b/world/hello\t", "world/hello"),
            (" /dev/null\t", ""),
        ];
        for c in cases.iter() {
            let buf = c.0.as_bytes();
            let p = LineReader::get_filename(buf, 0).unwrap();
            assert!(p == c.1);
        }
    }

    #[test]
    fn test_line_starts_with() {
        let cases = [("+++ hello", "+++"), ("+++ hello", "++++")];
        for c in cases.iter() {
            let buf = c.0.as_bytes();
            let line = LineReader { buf, line: 1 };
            let pat = c.1.as_bytes();
            assert!(line.buf.starts_with(pat) == c.0.starts_with(c.1));
        }
    }

    #[test]
    fn test_skip_until_empty_line() {
        let mut p = PatchReader {
            buf: b"a. string1\nb. string2\n\nc. string3",
            line: 1,
        };
        p.skip_until_empty_line();
        assert_eq!(p.buf, b"c. string3");
    }

    #[test]
    fn test_skip_binary() {
        let mut p = PatchReader {
            buf: b"literal 1\nabcdef\nghijkl\n\ndelta 2\nabcdef\nghijkl\n\nHello",
            line: 1,
        };
        let sizes = p.skip_binary();
        assert_eq!(p.buf, b"Hello");
        assert_eq!(sizes, vec![BinaryHunk::Literal(1), BinaryHunk::Delta(2)]);
    }

    #[test]
    fn test_parse_files() {
        let diffs = vec![
            (
                "diff --git a/foo/bar.cpp b/Foo/Bar/bar.cpp",
                ("foo/bar.cpp", "Foo/Bar/bar.cpp"),
            ),
            (
                "diff -r a/foo/bar.cpp b/Foo/Bar/bar.cpp",
                ("foo/bar.cpp", "Foo/Bar/bar.cpp"),
            ),
            (
                "diff --git foo/bar.cpp Foo/Bar/bar.cpp",
                ("foo/bar.cpp", "Foo/Bar/bar.cpp"),
            ),
        ];
        for s in diffs {
            let line = LineReader {
                buf: s.0.as_bytes(),
                line: 1,
            };
            let (old, new) = line.parse_files().unwrap();
            assert!(old == (s.1).0);
            assert!(new == (s.1).1);
        }
    }
}
