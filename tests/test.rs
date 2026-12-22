extern crate chardet;
extern crate encoding;
extern crate env_logger;
extern crate parsepatch;
extern crate serde;

#[macro_use]
extern crate serde_derive;

extern crate serde_json;

use chardet::{charset2encoding, detect};
use encoding::all::UTF_8;
use encoding::label::encoding_from_whatwg_label;
use encoding::{DecoderTrap, Encoding};
use std::convert::TryInto;
use std::fmt::{Debug, Formatter, Result};
use std::fs::{self, File};
use std::io::BufReader;
use std::path::{Path, PathBuf};

use crate::parsepatch::*;

#[derive(Deserialize, PartialEq)]
pub struct LineChange {
    pub line: u32,
    pub deleted: bool,
    pub data: String,
}

#[derive(Default, Deserialize, PartialEq)]
pub struct Hunk {
    pub lines: Vec<LineChange>,
}

#[derive(Default, Deserialize, PartialEq)]
pub struct FileModeChange {
    pub old: u32,
    pub new: u32,
}

#[derive(Default, Deserialize)]
pub struct DiffImpl {
    pub filename: String,
    pub new: bool,
    pub deleted: bool,
    pub binary: bool,
    #[serde(skip)]
    pub binary_sizes: Option<Vec<BinaryHunk>>,
    pub copied_from: Option<String>,
    pub renamed_from: Option<String>,
    pub hunks: Vec<Hunk>,
    pub file_mode: Option<FileModeChange>,
}

#[derive(Default, Deserialize)]
struct PatchImpl {
    diffs: Vec<DiffImpl>,
}

impl Debug for LineChange {
    fn fmt(&self, f: &mut Formatter) -> Result {
        write!(
            f,
            "line: {}, deleted: {}, data: {}",
            self.line, self.deleted, self.data
        )
    }
}

impl Debug for DiffImpl {
    fn fmt(&self, f: &mut Formatter) -> Result {
        writeln!(f, "filename: {}", self.filename)?;
        writeln!(
            f,
            "new: {}, deleted: {}, binary: {}",
            self.new, self.deleted, self.binary
        )?;
        writeln!(
            f,
            "copied_from: {:?}, renamed_from: {:?}",
            self.copied_from, self.renamed_from
        )?;
        if let Some(file_mode) = &self.file_mode {
            writeln!(
                f,
                "old mode: {:06o}, new mode: {:06o}",
                file_mode.old, file_mode.new
            )?;
        }
        for hunk in self.hunks.iter() {
            writeln!(f, " @@")?;
            for line in hunk.lines.iter() {
                writeln!(f, " - {:?}", *line)?;
            }
        }
        Ok(())
    }
}

impl Debug for PatchImpl {
    fn fmt(&self, f: &mut Formatter) -> Result {
        for diff in self.diffs.iter() {
            writeln!(f, "Diff:\n{:?}", *diff)?;
        }
        Ok(())
    }
}

impl Patch<DiffImpl> for PatchImpl {
    fn new_diff(&mut self) -> &mut DiffImpl {
        self.diffs.push(DiffImpl::default());
        self.diffs.last_mut().unwrap()
    }

    fn close(&mut self) {}
}

impl Diff for DiffImpl {
    fn set_info(
        &mut self,
        old_name: &str,
        new_name: &str,
        op: FileOp,
        binary_sizes: Option<Vec<BinaryHunk>>,
        file_mode: Option<FileMode>,
    ) {
        match op {
            FileOp::New(m) => {
                self.new = true;
                self.filename = new_name.to_string();
                self.file_mode = Some(FileModeChange { old: 0, new: m });
            }
            FileOp::Deleted(m) => {
                self.deleted = true;
                self.filename = old_name.to_string();
                self.file_mode = Some(FileModeChange { old: m, new: 0 });
            }
            FileOp::Copied => {
                self.filename = new_name.to_string();
                self.copied_from = Some(old_name.to_string());
            }
            FileOp::Renamed => {
                self.filename = new_name.to_string();
                self.renamed_from = Some(old_name.to_string());
            }
            _ => {
                self.filename = new_name.to_string();
            }
        }
        self.binary = binary_sizes.is_some();
        self.binary_sizes = binary_sizes;

        if self.file_mode.is_none() {
            self.file_mode = file_mode.map(|c| FileModeChange {
                old: c.old,
                new: c.new,
            });
        }
    }

    fn add_line(&mut self, old_line: u32, new_line: u32, line: &[u8]) {
        if old_line == 0 {
            self.hunks.last_mut().unwrap().lines.push(LineChange {
                line: new_line,
                deleted: false,
                data: get_line(line),
            });
        } else if new_line == 0 {
            self.hunks.last_mut().unwrap().lines.push(LineChange {
                line: old_line,
                deleted: true,
                data: get_line(line),
            });
        }
    }

    fn new_hunk(&mut self) {
        self.hunks.push(Hunk::default());
    }

    fn close(&mut self) {}
}

fn get_line(buf: &[u8]) -> String {
    match std::str::from_utf8(buf) {
        Ok(s) => s.to_string(),
        Err(_) => {
            let res = detect(buf);
            let coder = encoding_from_whatwg_label(charset2encoding(&res.0));
            if let Some(coder) = coder {
                coder.decode(buf, DecoderTrap::Ignore).unwrap()
            } else {
                UTF_8.decode(buf, DecoderTrap::Ignore).unwrap()
            }
        }
    }
}

fn compare(path: PathBuf, json: &PatchImpl, patch: &mut PatchImpl) {
    if path == Path::new("./tests/patches/6f5fc0d644dd.patch") {
        let modes = patch.diffs[0].file_mode.as_ref().unwrap();
        assert_eq!(modes.old, 0o100644);
        assert_eq!(modes.new, 0o100755);
    }

    if path == Path::new("./tests/patches/d8571fb523a0.patch") {
        let modes = patch.diffs[1].file_mode.as_ref().unwrap();
        assert_eq!(modes.new, 0o100644);
        assert_eq!(modes.old, 0);
    }

    if path == Path::new("./tests/patches/d7a700707ddb.patch") {
        //eprintln!("{:?}", patch);
        for diff in patch.diffs.iter() {
            if diff.filename == "layout/style/test/test_overscroll_behavior_pref.html" {
                let modes = diff.file_mode.as_ref().unwrap();
                assert_eq!(modes.new, 0);
                assert_eq!(modes.old, 0o100644);
            }
        }
    }

    //eprintln!("{:?}", patch);

    assert!(
        json.diffs.len() == patch.diffs.len(),
        "Not the same length in patch {:?}: {} ({} expected)",
        path,
        patch.diffs.len(),
        json.diffs.len(),
    );

    for (cj, cp) in json.diffs.iter().zip(patch.diffs.iter()) {
        if path == Path::new("./tests/patches/D174915.patch") && cp.filename == "toolkit/content/tests/widgets/test_videocontrols_scrubber_position_nopreload.html" {
            assert!(cp.copied_from.as_ref().is_some(), "The file must have been copied");
            assert!(cp.copied_from.as_ref().unwrap() == "toolkit/content/tests/widgets/test_videocontrols_scrubber_position.html", "Source file must be correct");
        }

        assert!(
            cj.filename == cp.filename,
            "Not the same filename: {} ({} expected)",
            cp.filename,
            cj.filename
        );
        assert!(
            cj.copied_from == cp.renamed_from || cj.copied_from == cp.copied_from,
            "Not renamed/copied (in {}): {:?} {:?} {:?}",
            cp.filename,
            cj.copied_from,
            cp.renamed_from,
            cp.copied_from
        );
        assert!(
            cj.hunks.len() == cp.hunks.len(),
            "Not the same length for hunks: {} ({} expected)",
            cp.hunks.len(),
            cj.hunks.len()
        );
        for (hj, hp) in cj.hunks.iter().zip(cp.hunks.iter()) {
            assert!(
                hj.lines.len() == hp.lines.len(),
                "Not the same length for changed lines: {} ({} expected)",
                hp.lines.len(),
                hj.lines.len()
            );
            for (lj, lp) in hj.lines.iter().zip(hp.lines.iter()) {
                assert!(
                    lj == lp,
                    "Not the same line change: {:?} ({:?} expected",
                    lp,
                    lj
                );
            }
        }
    }
}

#[test]
fn test_parse() {
    env_logger::init();
    for entry in fs::read_dir(PathBuf::from("./tests/output")).unwrap() {
        let entry = entry.unwrap();
        let path = entry.path();
        if !path.is_dir() && path.extension().unwrap() == "json" {
            /*if path != PathBuf::from("./tests/output/issue68.json") {
                continue;
            }*/
            let file = File::open(&path).unwrap();
            let reader = BufReader::new(file);
            let json_patch = serde_json::from_reader::<_, PatchImpl>(reader).unwrap();

            let filename = path.with_extension("patch");
            let filename = filename.file_name().unwrap();
            let path = PathBuf::from("./tests/patches/").join(filename);

            println!("Parse patch {:?}", path);

            let mut patch = PatchImpl::default();
            PatchReader::by_path(&path, &mut patch).unwrap();

            if path.ends_with(PathBuf::from(".patch")) {
                println!("Patch:\n{:?}", patch);
            }

            compare(path, &json_patch, &mut patch);
        }
    }
}

fn try_parse(patch: &str) -> parsepatch::Result<Vec<DiffImpl>> {
    let mut result = PatchImpl::default();
    PatchReader::by_buf(patch.as_bytes(), &mut result)?;
    Ok(result.diffs)
}

// Destructuring the result also checks the number of diffs.
fn parse<const N: usize>(patch: &str) -> [DiffImpl; N] {
    try_parse(patch).unwrap().try_into().unwrap()
}

fn assert_added(diff: &DiffImpl, line: u32, data: &str) {
    assert_eq!(diff.hunks.len(), 1);
    assert_eq!(
        diff.hunks[0].lines,
        [LineChange {
            line,
            deleted: false,
            data: data.to_string(),
        }]
    );
}

const RENAME: &str = "\
diff --git a/my old b/my new
similarity index 100%
rename from my old
rename to my new";

fn assert_rename(diff: &DiffImpl) {
    assert_eq!(diff.filename, "my new");
    assert_eq!(diff.renamed_from.as_deref(), Some("my old"));
    assert!(!diff.new && !diff.deleted && !diff.binary);
    assert!(diff.hunks.is_empty());
}

// See https://github.com/mozilla/pyo3-parsepatch/issues/139.
#[test]
fn test_git_rename_without_changes() {
    // At EOF (without a final newline) and before another diff.
    let [last] = parse(RENAME);
    let [first, next] = parse(&format!(
        "\
{RENAME}
diff --git a/noop b/noop
new file mode 100644
index 0000000..e69de29
--\x20
2.53.0
"
    ));
    assert_rename(&first);
    assert_rename(&last);
    assert_eq!(next.filename, "noop");
    assert!(next.new);
    assert!(next.renamed_from.is_none());
}

#[test]
fn test_git_rename_or_copy_with_changes() {
    // 'a' and 'b' are real directory names in the extended headers.
    for (op, renamed, copied) in [
        ("rename", Some("a/bob"), None),
        ("copy", None, Some("a/bob")),
    ] {
        let patch = format!(
            "\
diff --git a/a/bob b/b/bobles
similarity index 50%
{op} from a/bob
{op} to b/bobles
index 696fb6b..69e5bf7 100644
--- a/a/bob
+++ b/b/bobles
@@ -1 +1,2 @@
 bob
+les
"
        );
        let [last] = parse(&patch);
        let [first, next] = parse(&format!(
            "\
{patch}diff --git a/x b/x
index 1..2 100644
--- a/x
+++ b/x
@@ -1 +1,2 @@
 x
+y
"
        ));
        for diff in [first, last] {
            assert_eq!(diff.filename, "b/bobles");
            assert_eq!(diff.renamed_from.as_deref(), renamed);
            assert_eq!(diff.copied_from.as_deref(), copied);
            assert_added(&diff, 2, "les");
        }
        assert_eq!(next.filename, "x");
        assert!(next.renamed_from.is_none() && next.copied_from.is_none());
        assert_added(&next, 2, "y");
    }
}

#[test]
fn test_git_rename_with_mode_change() {
    let [diff] = parse(
        "\
diff --git a/old b/new
old mode 100644
new mode 100755
similarity index 100%
rename from old
rename to new
",
    );
    assert_eq!(diff.filename, "new");
    assert_eq!(diff.renamed_from.as_deref(), Some("old"));
    let modes = diff.file_mode.unwrap();
    assert_eq!((modes.old, modes.new), (0o100644, 0o100755));
}

#[test]
fn test_git_binary_rename() {
    let binary = "\
GIT binary patch
delta 10
RcmZ3&xQTIs6aXBR1Hu3R

delta 6
NcmdnQxPftk6aWfF0+Ii@

";
    let summary = "Binary files a/old.bin and b/new.bin differ\n";
    let deltas = [BinaryHunk::Delta(10), BinaryHunk::Delta(6)];
    for (body, sizes) in [(binary, &deltas[..]), (summary, &[])] {
        let patch = format!(
            "\
diff --git a/old.bin b/new.bin
similarity index 90%
rename from old.bin
rename to new.bin
index 696fb6b..69e5bf7 100644
{body}{RENAME}"
        );
        for ending in ["\n", "\r\n"] {
            let [diff, next] = parse(&patch.replace('\n', ending));
            assert_eq!(diff.filename, "new.bin");
            assert_eq!(diff.renamed_from.as_deref(), Some("old.bin"));
            assert_eq!(diff.binary_sizes.as_deref(), Some(sizes));
            assert_rename(&next);
        }
    }
}

#[test]
fn test_git_incomplete_headers() {
    for header in [
        "similarity index 100%\nrename from",
        "similarity index 100%\nrename from a\nrename to",
        "copy from ",
        "copy from a\ncopy to ",
        "copy from a\nrename to b",
        "new file",
        "deleted file",
        "--- a/a\n+++ b/b\n@@",
    ] {
        let patch = format!("diff --git a/a b/b\n{header}");
        assert!(
            try_parse(&patch).is_err(),
            "accepted incomplete header {:?}",
            header
        );
    }
}

#[test]
fn test_diff_line_without_header() {
    let [] = parse("diff -u was failing");
    let [standalone] = parse("diff --git a/bar b/bar");
    assert_eq!(standalone.filename, "bar");

    for text in [
        // Some text in a commit message.
        "diff -u was failing\n",
        "diff -u was failing\n\n",
        "diff -u was failing\non some files\n\n",
        // A binary file in a non-git patch from Mercurial.
        "diff -r 111111 -r 222222 img/foo.png\nBinary file img/foo.png has changed\n",
    ] {
        let [diff] = parse(&format!("{text}{RENAME}"));
        assert_rename(&diff);
    }
}

#[test]
fn test_git_old_mode_without_new_mode() {
    for next in ["new", "index 696fb6b..69e5bf7"] {
        let patch = format!("diff --git a/a b/a\nold mode 100644\n{next}");
        assert!(matches!(
            try_parse(&patch),
            Err(ParsepatchError::NewModeExpected(3))
        ));
    }
}

#[test]
fn test_git_dissimilarity_index() {
    let [rewrite, next] = parse(
        "\
diff --git a/a b/a
dissimilarity index 100%
index 696fb6b..69e5bf7 100644
--- a/a
+++ b/a
@@ -1 +1 @@
-foo
+bar
diff --git a/x.bin b/x.bin
index 696fb6b..69e5bf7 100644
Binary files a/x.bin and b/x.bin differ",
    );
    assert_eq!(rewrite.filename, "a");
    assert_eq!(rewrite.hunks[0].lines.len(), 2);
    assert_eq!(next.filename, "x.bin");
    assert_eq!(next.binary_sizes, Some(vec![]));
}
