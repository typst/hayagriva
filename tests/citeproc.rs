//! Parse and execute the citeproc test suite.

use std::io::{BufWriter, Write};
use std::path::PathBuf;
use std::str::FromStr;
use std::sync::OnceLock;
use std::{fmt, fs};

mod common;
use citationberg::taxonomy::Locator;
use citationberg::{Locale, LocaleCode, Style, XmlDeError};
use common::{CACHE_PATH, ensure_repo, iter_files_with_name};

use citationberg::json as csl_json;
use hayagriva::archive::{ArchivedStyle, locales};
use hayagriva::io::from_biblatex_str;
use hayagriva::{
    BibliographyDriver, BibliographyRequest, CitationItem, CitationRequest, CitePurpose,
    Entry, LocatorPayload, SpecificLocator,
};
use unscanny::Scanner;

const TEST_REPO_NAME: &str = "test-suite";
const TEST_REPO: &str = "https://github.com/citation-style-language/test-suite";

#[derive(Debug, Clone, Copy)]
enum SectionTag {
    /// Which output mode to test.
    Mode,
    /// The expected output.
    Result,
    /// The CSL file to use.
    Csl,
    /// The CSL-JSON input.
    Input,
    /// A 2D vector containing keys of items in the input.
    BibEntries,
    /// Selects what to include in the bibliography output. A JSON object.
    BibSection,
    /// List of citations with citation items.
    CitationItems,
    /// List of arguments to pass to the citation processor.
    Citations,
    /// Version of the test suite.
    Version,
    /// Other sections are ignored.
    Unknown,
}

impl FromStr for SectionTag {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "MODE" => Ok(SectionTag::Mode),
            "RESULT" => Ok(SectionTag::Result),
            "CSL" => Ok(SectionTag::Csl),
            "INPUT" => Ok(SectionTag::Input),
            "BIBENTRIES" => Ok(SectionTag::BibEntries),
            "BIBSECTION" => Ok(SectionTag::BibSection),
            "CITATION-ITEMS" => Ok(SectionTag::CitationItems),
            "CITATIONS" => Ok(SectionTag::Citations),
            "VERSION" => Ok(SectionTag::Version),
            _ => Ok(Self::Unknown),
        }
    }
}

impl fmt::Display for SectionTag {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            SectionTag::Mode => write!(f, "MODE"),
            SectionTag::Result => write!(f, "RESULT"),
            SectionTag::Csl => write!(f, "CSL"),
            SectionTag::Input => write!(f, "INPUT"),
            SectionTag::BibEntries => write!(f, "BIBENTRIES"),
            SectionTag::BibSection => write!(f, "BIBSECTION"),
            SectionTag::CitationItems => write!(f, "CITATION-ITEMS"),
            SectionTag::Citations => write!(f, "CITATIONS"),
            SectionTag::Version => write!(f, "VERSION"),
            SectionTag::Unknown => write!(f, "UNKNOWN"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TestMode {
    Citation,
    Bibliography,

    /// Same as bibliography but made for hayagriva's local tests.
    /// Includes links, which are normally not printed by citeproc tests.
    BibliographyFull,
}

impl TestMode {
    fn is_bibliography(self) -> bool {
        matches!(self, Self::Bibliography | Self::BibliographyFull)
    }
}

impl FromStr for TestMode {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "citation" => Ok(TestMode::Citation),
            "bibliography" => Ok(TestMode::Bibliography),
            "bibliography-full" => Ok(TestMode::BibliographyFull),
            _ => Err(()),
        }
    }
}

#[derive(Debug)]
enum TestParseError {
    UnknownSection(String),
    SyntaxError(usize),
    WrongClosingTag,
    MissingRequiredSection(SectionTag),
    CslError(XmlDeError),
    JsonError(serde_json::Error),
}

impl fmt::Display for TestParseError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            TestParseError::UnknownSection(s) => write!(f, "unknown section {s}"),
            TestParseError::SyntaxError(pos) => write!(f, "syntax error at char {pos}"),
            TestParseError::WrongClosingTag => write!(f, "wrong closing tag"),
            TestParseError::MissingRequiredSection(s) => {
                write!(f, "missing required section {s}")
            }
            TestParseError::CslError(e) => write!(f, "csl error: {e}; {}", e.source),
            TestParseError::JsonError(e) => write!(f, "json error: {e}"),
        }
    }
}

fn eat_void(s: &mut Scanner) {
    s.eat_until(">>==");
}

fn eat_equals(s: &mut Scanner) -> usize {
    s.eat_while(|c| c == '=').len()
}

fn eat_n_equals(s: &mut Scanner, count: usize) {
    for _ in 0..count {
        s.eat_if('=');
    }
}

fn expect_header(s: &mut Scanner) -> Result<SectionTag, TestParseError> {
    let start = ">>==";
    s.eat_until(start);
    if s.done() {
        return Err(TestParseError::SyntaxError(s.cursor()));
    }

    s.jump(s.cursor() + start.len());
    eat_equals(s);
    s.eat_whitespace();

    let tag = s.eat_while(is_section_tag);
    let tag = SectionTag::from_str(tag)
        .map_err(|_| TestParseError::UnknownSection(tag.to_string()))?;
    if s.done() {
        return Err(TestParseError::SyntaxError(s.cursor()));
    }

    s.eat_until('\n');
    s.eat_whitespace();

    Ok(tag)
}

fn eat_section<'s>(
    s: &mut Scanner<'s>,
    tag: SectionTag,
) -> Result<&'s str, TestParseError> {
    let end = "<<==";
    let content = s.eat_until(end);
    if s.done() {
        return Err(TestParseError::SyntaxError(s.cursor()));
    }

    s.jump(s.cursor() + end.len());
    let eq = eat_equals(s);
    s.eat_whitespace();
    if s.done() {
        return Err(TestParseError::SyntaxError(s.cursor()));
    }

    if matches!(tag, SectionTag::Unknown) {
        s.eat_while(is_section_tag);
    } else if !s.eat_if(tag.to_string().as_str()) {
        return Err(TestParseError::WrongClosingTag);
    }

    s.eat_whitespace();

    eat_n_equals(s, eq);
    if !s.eat_if("==<<") && !s.eat_if("==") {
        return Err(TestParseError::SyntaxError(s.cursor()));
    }

    Ok(content)
}

fn section<'s>(s: &mut Scanner<'s>) -> Result<(SectionTag, &'s str), TestParseError> {
    let header = expect_header(s)?;
    let content = eat_section(s, header)?;
    Ok((header, content))
}

fn is_section_tag(c: char) -> bool {
    c.is_ascii_alphabetic() || c == '-'
}

#[derive(Debug)]
struct TestCase {
    mode: TestMode,
    result: String,
    csl: Style,
    input: Vec<csl_json::Item>,
    bib_entries: Option<Vec<Vec<String>>>,
    bib_section: Option<String>,
    citation_items: Option<Vec<Vec<csl_json::CitationItem>>>,
    citations: Option<citeproc_js::CitationRequestList>,
}

/// Types to parse the `citations` field of CSL test cases.
mod citeproc_js {
    use super::csl_json;
    use indexmap::IndexMap;
    use serde::Deserialize;
    use std::{fmt, iter};

    #[derive(Deserialize)]
    struct RawCitationRef(String, usize);

    #[derive(Debug, Deserialize)]
    #[serde(from = "RawCitationRef")]
    pub struct CitationRef {
        citation_id: String,
        note_number: usize,
    }
    impl From<RawCitationRef> for CitationRef {
        fn from(raw: RawCitationRef) -> Self {
            Self { citation_id: raw.0, note_number: raw.1 }
        }
    }

    #[derive(Deserialize)]
    struct RawCitationRequest(csl_json::Citation, Vec<CitationRef>, Vec<CitationRef>);

    /// An invocation of citeproc.js [`processCitationCluster`](https://citeproc-js.readthedocs.io/en/latest/running.html#processcitationcluster).
    #[derive(Debug, Deserialize)]
    #[serde(from = "RawCitationRequest")]
    struct CitationRequest {
        citation: csl_json::Citation,
        citations_pre: Vec<CitationRef>,
        citations_post: Vec<CitationRef>,
    }
    impl From<RawCitationRequest> for CitationRequest {
        fn from(raw: RawCitationRequest) -> Self {
            Self {
                citation: raw.0,
                citations_pre: raw.1,
                citations_post: raw.2,
            }
        }
    }

    /// The `citations` field of a CSL test case.
    ///
    /// It serves as an alternative to the `citation_items` field. This field
    /// mimics a list of interactions with a word processor plugin, and the exact
    /// format is tightly coupled to citeproc.js.
    ///
    /// In most cases, the `citations` field is simple enough to be converted
    /// to `citation_items` with [`TryInto`].
    #[derive(Debug, Deserialize)]
    pub struct CitationRequestList(Vec<CitationRequest>);

    #[derive(Debug)]
    pub enum NormalizationError {
        NonSequentialCitations {
            seen: Vec<String>,
            current: String,
            pre: Vec<String>,
            post: Vec<String>,
        },
        NonSequentialNoteNumbers {
            pre: Vec<usize>,
            post: Vec<usize>,
        },
        MissingResultPrefix {
            line: String,
            index: usize,
        },
    }

    impl fmt::Display for NormalizationError {
        fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
            match self {
                NormalizationError::NonSequentialCitations {
                    seen,
                    current,
                    pre,
                    post,
                } => write!(
                    f,
                    "only sequential citations can be tested at present, but got seen = {seen:?}, current = {current:?}, pre = {pre:?}, post = {post:?}"
                ),
                NormalizationError::NonSequentialNoteNumbers { pre, post } => write!(
                    f,
                    "only sequential note numbers can be tested at present, but got pre = {pre:?}, post = {post:?}"
                ),
                NormalizationError::MissingResultPrefix { line, index } => write!(
                    f,
                    "expected the line to start with `>>[{index}] ` or `..[{index}] `, but got {line:?}"
                ),
            }
        }
    }

    impl TryInto<Vec<Vec<csl_json::CitationItem>>> for CitationRequestList {
        type Error = NormalizationError;
        fn try_into(self) -> Result<Vec<Vec<csl_json::CitationItem>>, Self::Error> {
            let is_note_number_sequential = |cites: &[CitationRef]| {
                let Some(first) = cites.first().map(|c| c.note_number) else {
                    return true;
                };
                cites.iter().enumerate().all(|(i, c)| c.note_number == i + first)
            };

            let mut seen = IndexMap::new();
            for cites in self.0 {
                // Check if the test case is simple enough.

                if !is_note_number_sequential(&cites.citations_pre)
                    || !is_note_number_sequential(&cites.citations_post)
                {
                    return Err(NormalizationError::NonSequentialNoteNumbers {
                        pre: cites.citations_pre.iter().map(|c| c.note_number).collect(),
                        post: cites
                            .citations_post
                            .iter()
                            .map(|c| c.note_number)
                            .collect(),
                    });
                }

                let pre = || cites.citations_pre.iter().map(|c| &c.citation_id);
                let current = &cites.citation.citation_id;
                let post = || cites.citations_post.iter().map(|c| &c.citation_id);
                // Either adding a new citation or replacing an existing citation.
                if !(pre().eq(seen.keys()) && post().next().is_none()
                    || pre().chain(iter::once(current)).chain(post()).eq(seen.keys()))
                {
                    return Err(NormalizationError::NonSequentialCitations {
                        seen: seen.keys().cloned().collect(),
                        current: current.clone(),
                        pre: pre().cloned().collect(),
                        post: post().cloned().collect(),
                    });
                }

                // If the `citation_id` already exists, replace it in position.
                seen.insert(cites.citation.citation_id, cites.citation.citation_items);
            }

            Ok(seen.into_values().collect())
        }
    }

    /// Remove the special prefixes from the citation result.
    ///
    /// For test cases that use the `citations` field and in the citation mode,
    /// the citeproc.js test runner prepends `>>` to entries updated in the last
    /// citation request, and prepends `..` to others. It also prepends indices
    /// as `[n] ` (with a trailing space).
    ///
    /// https://github.com/Juris-M/citeproc-js/blob/cc9153c45293af878de08cafddbefe6ea150c380/src/test_runner.js#L179-L212
    /// https://github.com/Juris-M/citeproc-js/blob/cc9153c45293af878de08cafddbefe6ea150c380/src/test_runner.js#L352-L354
    ///
    /// However, Hayagriva works differently with citeproc.js. It is meaningless
    /// to test which entries were updated by Hayagriva. Therefore, we trim
    /// these prefixes before comparison.
    pub fn trim_result_prefixes(result: &str) -> Result<String, NormalizationError> {
        Ok(result
            .lines()
            .enumerate()
            .map(|(index, line)| {
                line.strip_prefix("..")
                    .or(line.strip_prefix(">>"))
                    .and_then(|line| line.strip_prefix(&format!("[{index}] ")))
                    .ok_or(NormalizationError::MissingResultPrefix {
                        line: line.to_string(),
                        index,
                    })
            })
            .collect::<Result<Vec<_>, _>>()?
            .join("\n"))
    }
}

impl TestCase {
    /// Normalize `citations` to `citation_items` if possible.
    ///
    /// Returns an error if [`can_test`] is expected to be false after normalization.
    fn normalize(self) -> Result<Self, citeproc_js::NormalizationError> {
        let mut case = self;
        if case.citation_items.is_none()
            && let Some(citations) = case.citations.take()
        {
            case.citation_items = Some(citations.try_into()?);
            if !case.mode.is_bibliography() {
                case.result = citeproc_js::trim_result_prefixes(&case.result)?;
            }
        }
        Ok(case)
    }
}

#[derive(Debug, Default)]
struct TestCaseBuilder<'s> {
    mode: Option<TestMode>,
    result: Option<&'s str>,
    csl: Option<&'s str>,
    input: Option<&'s str>,
    bib_entries: Option<&'s str>,
    bib_section: Option<&'s str>,
    citation_items: Option<&'s str>,
    citations: Option<&'s str>,
}

impl<'s> TestCaseBuilder<'s> {
    fn new() -> Self {
        Self::default()
    }

    fn process(&mut self, tag: SectionTag, content: &'s str) {
        match tag {
            SectionTag::Mode => {
                self.mode = Some(TestMode::from_str(content.trim()).unwrap());
            }
            SectionTag::Result => {
                self.result = Some(content);
            }
            SectionTag::Csl => {
                self.csl = Some(content);
            }
            SectionTag::Input => {
                self.input = Some(content);
            }
            SectionTag::BibEntries => {
                self.bib_entries = Some(content);
            }
            SectionTag::BibSection => {
                self.bib_section = Some(content);
            }
            SectionTag::CitationItems => {
                self.citation_items = Some(content);
            }
            SectionTag::Citations => {
                self.citations = Some(content);
            }
            SectionTag::Version | SectionTag::Unknown => {}
        }
    }

    fn finish(self) -> Result<TestCase, TestParseError> {
        Ok(TestCase {
            mode: self
                .mode
                .ok_or(TestParseError::MissingRequiredSection(SectionTag::Mode))?,
            result: self
                .result
                .ok_or(TestParseError::MissingRequiredSection(SectionTag::Result))?
                .replace("&#38;", "&")
                // [`test_file`] uses LF, even on Windows. Therefore, unify CRLF to LF.
                .replace("\r\n", "\n"),
            csl: Style::from_xml(
                self.csl
                    .ok_or(TestParseError::MissingRequiredSection(SectionTag::Csl))?,
            )
            .map_err(TestParseError::CslError)?,
            input: serde_json::from_str(
                self.input
                    .ok_or(TestParseError::MissingRequiredSection(SectionTag::Input))?,
            )
            .map_err(TestParseError::JsonError)?,
            bib_entries: self
                .bib_entries
                .map(|e| serde_json::from_str(e).map_err(TestParseError::JsonError))
                .transpose()?,

            bib_section: self.bib_section.map(ToString::to_string),
            citation_items: self
                .citation_items
                .map(|e| serde_json::from_str(e).map_err(TestParseError::JsonError))
                .transpose()?,
            citations: self
                .citations
                .map(|e| serde_json::from_str(e).map_err(TestParseError::JsonError))
                .transpose()?,
        })
    }
}

#[test]
fn test_parse_tests() {
    let mut results = TestSuiteResults::obtain();

    eprintln!(
        "Total: {}, skipped: {}, passed: {}",
        results.total,
        results.skipped,
        results.passed.len()
    );
    let percentage =
        results.passed.len() as f64 / (results.total - results.skipped) as f64 * 100.0;
    eprintln!("{percentage:.2}% passed");

    let should_pass = load_passing_tests();
    // Enable binary search.
    results.passed.sort_unstable();
    results.failed.sort_unstable();

    let mut fail = false;

    // Check that all tests that should pass actually passed.
    for test in &should_pass {
        if results.passed.binary_search(test).is_err() {
            if results.failed.binary_search(test).is_ok() {
                eprintln!("❌ Test {test} should pass but failed");
            } else {
                eprintln!("🤨 Test {test} should pass but was not found");
            }

            fail = true;
        }
    }

    if fail {
        panic!("Some tests that should pass failed or were not found");
    }

    // Only retain the tests that were not marked as passing.
    results.passed.retain(|t| !should_pass.contains(t));

    // Check that the `passing` file contains all passed tests.
    for test in &results.passed {
        eprintln!("👁️ Test {test} passed but is not in the `passing` file");
        fail = true;
    }

    if fail {
        panic!(
            "⚠️ Some test passed but were not found in the `passing` file.\nRebuild the file by running `cargo test --test citeproc --features csl-json -- write_passing --ignored`"
        )
    }

    eprintln!("✅ All tests expected to pass passed");
}

#[test]
#[ignore]
fn write_passing() {
    let results = TestSuiteResults::obtain();
    let mut passing = results.passed;
    passing.sort_unstable();
    write_passing_test(passing.as_ref());
}

struct TestSuiteResults {
    pub total: usize,
    pub skipped: usize,
    pub passed: Vec<String>,
    pub failed: Vec<String>,
}

impl TestSuiteResults {
    fn obtain() -> Self {
        let locales = locales();
        ensure_repo(TEST_REPO, TEST_REPO_NAME, "master").unwrap();
        let test_path = PathBuf::from(CACHE_PATH)
            .join(TEST_REPO_NAME)
            .join("processor-tests/humans/");

        let mut total = 0;
        let mut skipped = 0;
        let mut passed = vec![];
        let mut failed = vec![];

        for path in iter_files_with_name(&test_path, "txt", |name| {
            ![
                "flipflop_ApostropheInsideTag",
                // Upstream bug: https://github.com/tafia/quick-xml/issues/674
                "bugreports_SelfLink",
                "bugreports_SingleQuoteXml",
                "position_NearNoteWithPlugin",
            ]
            .contains(&name)
        }) {
            let str = std::fs::read_to_string(&path).unwrap();
            let case = match build_case(&str) {
                Ok(c) => c,
                Err(e) => panic!("Could not parse test {}: {e}", path.to_string_lossy()),
            };
            total += 1;

            let print = false;
            let case = match case.normalize() {
                Ok(c) => c,
                Err(e) => {
                    if print {
                        eprintln!(
                            "Skipping test {}\t(cannot normalize: {e})",
                            path.to_string_lossy()
                        );
                    }
                    skipped += 1;
                    continue;
                }
            };
            if !can_test(&case, || path.display(), print) {
                skipped += 1;
                continue;
            }

            let file_stem = path.file_stem().unwrap().to_string_lossy().to_string();
            if test_file(case, &locales, || path.display()) {
                passed.push(file_stem);
            } else {
                failed.push(file_stem);
            }
        }

        Self { total, skipped, passed, failed }
    }
}

#[test]
#[ignore]
fn test_single_file() {
    let locales = locales();
    let name = "date_YearSuffixImplicitWithNoDate.txt";
    let test_path = PathBuf::from(CACHE_PATH)
        .join(TEST_REPO_NAME)
        .join("processor-tests/humans/");
    let path = test_path.join(name);
    let case = match build_case(&std::fs::read_to_string(&path).unwrap()) {
        Ok(c) => c,
        Err(e) => panic!("Could not parse test {}: {e}", path.to_string_lossy()),
    };
    assert!(can_test(&case, || path.display(), true));
    assert!(test_file(case, &locales, || path.display()));
}

#[test]
#[ignore]
fn test_single_local_file() {
    let locales = locales();
    let name = "disamb_Issue507.txt";
    let test_path = PathBuf::from("tests/local");
    let path = test_path.join(name);
    let case = match build_case(&std::fs::read_to_string(&path).unwrap()) {
        Ok(c) => c,
        Err(e) => panic!("Could not parse test {}: {e}", path.to_string_lossy()),
    };
    assert!(can_test(&case, || path.display(), true));
    assert!(test_file(case, &locales, || path.display()));
}

#[test]
fn test_local_files() {
    let locales = locales();
    let test_path = PathBuf::from("tests/local");

    for path in iter_files_with_name(&test_path, "txt", |_| true) {
        let case = match build_case(&std::fs::read_to_string(&path).unwrap()) {
            Ok(c) => c,
            Err(e) => panic!("Could not parse test {}: {e}", path.to_string_lossy()),
        };
        assert!(can_test(&case, || path.display(), true));
        assert!(test_file(case, &locales, || path.display()));
    }
}

fn build_case(s: &str) -> Result<TestCase, TestParseError> {
    let mut s = Scanner::new(s);
    let mut builder = TestCaseBuilder::new();
    while !s.done() {
        let (tag, section) = section(&mut s)?;
        builder.process(tag, section);
        eat_void(&mut s);
    }
    builder.finish()
}

fn can_test<F, D>(case: &TestCase, mut display: F, print: bool) -> bool
where
    F: FnMut() -> D,
    D: fmt::Display,
{
    let can_test = case.bib_entries.is_none()
        && case.bib_section.is_none()
        && case.citations.is_none()
        && case.citation_items.as_ref().is_none_or(|cites| {
            cites.iter().flatten().all(|i| {
                i.prefix.is_none()
                    && i.suffix.is_none()
                    && i.near_note.is_none()
                    && i.position.is_none()
            })
        });

    let contains_date_ranges = case
        .input
        .iter()
        .flat_map(|i| i.0.values())
        .filter_map(|v| if let csl_json::Value::Date(d) = v { Some(d) } else { None })
        .any(|d| {
            csl_json::FixedDateRange::try_from(d.clone()).is_ok_and(|d| d.end.is_some())
        });

    if !can_test {
        if print {
            eprintln!("Skipping test {}\t(cause: unsupported test feature)", display());
        }
        false
    } else if !case.mode.is_bibliography() && case.result.contains('<') {
        if print {
            eprintln!(
                "Skipping test {}\t(cause: HTML suspected in citation result)",
                display()
            );
        }
        false
    } else if contains_date_ranges {
        if print {
            eprintln!("Skipping test {}\t(cause: date ranges)", display());
        }
        false
    } else if case.input.iter().any(|i| i.has_html() || i.may_have_hack()) {
        if print {
            eprintln!("Skipping test {}\t(cause: HTML suspected in input)", display());
        }
        false
    } else {
        true
    }
}

fn test_file<F, D>(case: TestCase, locales: &[Locale], mut display: F) -> bool
where
    F: FnMut() -> D,
    D: fmt::Display,
{
    let Style::Independent(style) = case.csl else {
        panic!("test {} has dependent style", display());
    };

    let mut driver: BibliographyDriver<'_, csl_json::Item> = BibliographyDriver::new();
    let mut output = String::new();
    if let Some(cites) = &case.citation_items {
        for (n, cite) in cites.iter().enumerate() {
            driver.citation(CitationRequest::new(
                cite.iter()
                    .map(|i| {
                        CitationItem::new(
                            case.input
                                .iter()
                                .find(|e| e.id().unwrap_or_default() == i.id.as_str())
                                .unwrap(),
                            i.locator.as_deref().map(|lo| {
                                SpecificLocator(
                                    i.label
                                        .as_deref()
                                        .map(|l| Locator::from_str(l).unwrap())
                                        .unwrap_or(Locator::Page),
                                    LocatorPayload::Str(lo),
                                )
                            }),
                            None,
                            false,
                            if i.suppress_author {
                                Some(hayagriva::CitePurpose::Author)
                            } else {
                                None
                            },
                        )
                    })
                    .collect(),
                &style,
                None,
                locales,
                Some(n + 1),
            ));
        }
    } else {
        driver.citation(CitationRequest::new(
            case.input.iter().map(CitationItem::with_entry).collect(),
            &style,
            None,
            locales,
            Some(1),
        ));
    }

    let rendered = driver.finish(BibliographyRequest::new(&style, None, locales));

    let formatted_result = match case.mode {
        TestMode::Citation => {
            for citation in rendered.citations {
                citation
                    .citation
                    .write_buf(&mut output, hayagriva::BufWriteFormat::Plain)
                    .unwrap();
                output.push('\n');
            }

            case.result.trim()
        }
        TestMode::Bibliography | TestMode::BibliographyFull => {
            static INDENT_REGEX: OnceLock<regex::Regex> = OnceLock::new();

            let bib = rendered
                .bibliography
                .expect("Bibliography mode test but no bibliography was rendered");
            citeproc_bib::render(
                &bib,
                &mut output,
                case.mode == TestMode::BibliographyFull,
            )
            .unwrap();
            output.push('\n');

            // Remove indentation from original result to match our own output,
            // which is not indented or pretty-printed. It appears that
            // citeproc test results simply indent elements with two spaces at
            // the start when the line gets too long, or for each inner bib
            // entry.
            &*INDENT_REGEX
                .get_or_init(|| regex::Regex::new(r#"\n\s*"#).unwrap())
                .replace_all(case.result.trim(), "")
        }
    };

    if output.trim() == formatted_result {
        true
    } else {
        eprintln!("Test {} failed", display());
        eprintln!("Expected:\n{}", formatted_result);
        eprintln!("Got:\n{}", output);
        false
    }
}

/// Functions to format bibliography rendered by hayagriva using citeproc's HTML
/// output format, in order to be able to compare the generated HTML.
mod citeproc_bib {
    use core::fmt;

    use citationberg::{
        Display, FontStyle, FontVariant, FontWeight, TextDecoration, VerticalAlign,
    };
    use hayagriva::{BufWriteFormat, Elem, ElemChild, Formatting};

    pub(super) fn render(
        bib: &hayagriva::RenderedBibliography,
        output: &mut String,
        is_full: bool,
    ) -> Result<(), fmt::Error> {
        output.push_str(r#"<div class="csl-bib-body">"#);
        for item in &bib.items {
            render_item(item, output, is_full)?;
        }
        output.push_str("</div>");
        Ok(())
    }

    fn render_item(
        item: &hayagriva::BibliographyItem,
        output: &mut String,
        is_full: bool,
    ) -> Result<(), fmt::Error> {
        let mut second_field_align_suffix = "";
        output.push_str(r#"<div class="csl-entry">"#);
        if let Some(field) = &item.first_field {
            // Uses 'second-field-align', so add implicit alignment
            // (cf. test bugreports_AsmJournals.txt)
            output.push_str("<div class=\"csl-left-margin\">");
            render_child(field, output, is_full)?;
            output.push_str("</div><div class=\"csl-right-inline\">");
            second_field_align_suffix = "</div>";
        }
        for child in &item.content.0 {
            render_child(child, output, is_full)?;
        }
        output.push_str(second_field_align_suffix);
        output.push_str("</div>");
        Ok(())
    }

    fn render_child(
        child: &ElemChild,
        output: &mut String,
        is_full: bool,
    ) -> Result<(), fmt::Error> {
        match child {
            ElemChild::Text(formatted) => render_formatted_text(formatted, output),
            ElemChild::Elem(e) => render_elem(e, output, is_full),

            ElemChild::Link { text, url } if is_full => {
                output.push_str(&format!("<a href=\"{url}\">"));
                render_formatted_text(text, output)?;
                output.push_str("</a>");
                Ok(())
            }

            // Citeproc bib tests do not output <a href=...></a> for links
            ElemChild::Link { text, url: _ } => render_formatted_text(text, output),
            elem => elem.write_buf(output, BufWriteFormat::Html),
        }
    }

    /// Applies the appropriate HTML tags to formatted text, according to
    /// citeproc test output.
    ///
    /// Note that citeproc (csl-json) input accepts
    /// '<span class="nodecor">...</span>' within text to nullify outer
    /// formatting, for example apply 'font-style:normal' inside bold and
    /// italics (see flipflop_ItalicsWithOk), or 'font-variant:normal' inside
    /// smallcaps (see flipflop_ItalicsWithOkAndTextcase). We do not support
    /// this notation, especially since we do not expose csl-json input to
    /// hayagriva users anyway.
    fn render_formatted_text(
        text: &hayagriva::Formatted,
        output: &mut String,
    ) -> Result<(), fmt::Error> {
        let formatting = text.formatting;
        if formatting == Formatting::default() {
            output.push_str(&text.text);
            return Ok(());
        }

        // NOTE: There are no tests with multiple CSS styles, so for now we
        // join them without any spacing.
        let mut css = String::new();
        let mut suffix = String::new();
        let mut push_elem = |start, end| {
            output.push_str(start);
            suffix.insert_str(0, end);
        };

        match formatting.vertical_align {
            VerticalAlign::Sub => {
                push_elem("<sub>", "</sub>");
            }
            VerticalAlign::Sup => {
                push_elem("<sup>", "</sup>");
            }
            VerticalAlign::Baseline => {
                push_elem(r#"<span style="baseline">"#, "</span>");
            }
            VerticalAlign::None => {}
        }

        match formatting.font_weight {
            FontWeight::Bold => {
                // Make regular texts bold, but keep whitespaces unformatted.
                //
                // A CSL style may set `font-weight="bold"` on `<group>` with
                // whitespace affixes. It does not matter whether such affixes
                // are bold or regular. Citeproc tests prefer regular at present.
                // (cf. test sort_VariousNameMacros1.txt)
                if text.text.chars().any(|c| !c.is_whitespace()) {
                    push_elem("<b>", "</b>");
                }
            }
            FontWeight::Light => {
                // NOTE: This is not used in any tests, so we can only assume
                // this is done through this CSS style for now.
                css.push_str("font-weight:lighter;");
            }
            FontWeight::Normal => {}
        }

        match formatting.font_style {
            FontStyle::Italic => {
                // NOTE: This has to come after (be inside) bold
                // (Citeproc tests use <b><i>...</i></b> when both are present)
                push_elem("<i>", "</i>")
            }
            FontStyle::Normal => {}
        }

        match formatting.font_variant {
            FontVariant::SmallCaps => css.push_str("font-variant:small-caps;"),
            FontVariant::Normal => {}
        }

        match formatting.text_decoration {
            // NOTE: No existing citeproc tests use this, so this is guesswork.
            // However, we can use this in local tests.
            TextDecoration::Underline => push_elem("<u>", "</u>"),
            TextDecoration::None => {}
        }

        if !css.is_empty() {
            push_elem(&format!("<span style=\"{css}\">"), "</span>");
        }

        output.push_str(&text.text);
        output.push_str(&suffix);
        Ok(())
    }

    fn render_elem(
        elem: &Elem,
        output: &mut String,
        is_full: bool,
    ) -> Result<(), fmt::Error> {
        let mut div_suffix = "";
        if let Some(display) = elem.display {
            div_suffix = "</div>";
            let div_class = match display {
                Display::Block => "csl-block",
                Display::LeftMargin => "csl-left-margin",
                Display::RightInline => "csl-right-inline",
                Display::Indent => "csl-indent",
            };

            output.push_str(&format!("<div class=\"{div_class}\">"));
        }

        for child in &elem.children.0 {
            render_child(child, output, is_full)?;
        }

        if !div_suffix.is_empty() {
            output.push_str(div_suffix);
        }
        Ok(())
    }
}

#[test]
fn purposes() {
    let style = ArchivedStyle::by_name("apa").unwrap().get();
    let locales = locales();
    let Style::Independent(style) = style else {
        panic!("test has dependent style");
    };

    let item: csl_json::Item = serde_json::from_str(
        r#"{
        "id": "ITEM-1",
        "title": "Book A",
        "author": [
            {
                "family": "Doe",
                "given": "John"
            }
        ],
        "issued": {
           "date-parts": [
             [
               "2000"
             ]
           ]
        },
        "type": "book"
    }"#,
    )
    .unwrap();

    for (purpose, res) in [
        (CitePurpose::Author, "Doe"),
        (CitePurpose::Prose, "Doe (2000)"),
        (CitePurpose::Year, "2000"),
        (CitePurpose::Full, "Doe, J. (2000). Book A."),
    ] {
        let mut driver: BibliographyDriver<'_, csl_json::Item> =
            BibliographyDriver::new();
        driver.citation(CitationRequest::new(
            vec![CitationItem::new(&item, None, None, false, Some(purpose))],
            &style,
            None,
            &locales,
            Some(1),
        ));

        let rendered = driver.finish(BibliographyRequest::new(&style, None, &[]));
        let mut buf = String::new();
        rendered.citations[0]
            .citation
            .write_buf(&mut buf, hayagriva::BufWriteFormat::Plain)
            .unwrap();
        assert_eq!(buf, res);
    }
}

/// Load the file with the names of the test cases that should pass.
/// The file should be located at `tests/citeproc-pass.txt`.
/// It contains one test case name per line.
fn load_passing_tests() -> Vec<String> {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("citeproc-pass.txt");
    std::fs::read_to_string(path)
        .unwrap()
        .lines()
        .filter(|l| !l.is_empty() && !l.starts_with('#'))
        .map(ToString::to_string)
        .collect()
}

/// Write the names of the test cases that should pass to the file
/// `tests/citeproc-pass.txt`.
fn write_passing_test(tests: &[String]) {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("citeproc-pass.txt");
    let comment = "# This file contains all test cases that should pass.\n\
        # The test fails if a test case in this file fails or if a test case\n\
        # that is not in this file passes.\n#\n\
        # This file is automatically generated by running `cargo test --test citeproc --features csl-json -- write_passing --ignored`.\n\n";

    let mut w = BufWriter::new(fs::File::create(path).unwrap());
    w.write_all(comment.as_bytes()).unwrap();
    for test in tests {
        w.write_all(test.as_bytes()).unwrap();
        w.write_all(b"\n").unwrap();
    }
    w.flush().unwrap();
}

#[test]
fn case_folding() {
    let style = ArchivedStyle::by_name("chicago-author-date").unwrap().get();
    let Style::Independent(style) = style else {
        panic!("test has dependent style");
    };

    let item: csl_json::Item = serde_json::from_str(
        r#"{
        "id": "ITEM-1",
        "container-title": "my lowercase container title",
        "type": "paper-conference"
    }"#,
    )
    .unwrap();

    let mut driver: BibliographyDriver<'_, csl_json::Item> = BibliographyDriver::new();
    driver.citation(CitationRequest::new(
        vec![CitationItem::new(&item, None, None, false, None)],
        &style,
        Some(LocaleCode("de-DE".to_string())),
        &[],
        Some(1),
    ));

    let rendered = driver.finish(BibliographyRequest::new(
        &style,
        Some(LocaleCode("de-DE".to_string())),
        &[],
    ));
    let mut buf = String::new();
    rendered.bibliography.unwrap().items[0]
        .content
        .write_buf(&mut buf, hayagriva::BufWriteFormat::Plain)
        .unwrap();
    assert_eq!(buf, "my lowercase container title.");
}

#[test]
fn access_date() {
    let style = ArchivedStyle::by_name("apa").unwrap().get();
    let locales = locales();
    let Style::Independent(style) = style else {
        panic!("test has dependent style");
    };

    let lib = from_biblatex_str(
        r#"@test{test,
        url={https://example.com},
        urldate={2021}
      }"#,
    )
    .unwrap();
    let entry = lib.get("test").unwrap();
    assert_eq!(entry.url().unwrap().visit_date.unwrap().year, 2021);

    let mut driver: BibliographyDriver<'_, Entry> = BibliographyDriver::new();
    driver.citation(CitationRequest::new(
        vec![CitationItem::new(entry, None, None, false, None)],
        &style,
        None,
        &locales,
        Some(1),
    ));

    let rendered = driver.finish(BibliographyRequest::new(&style, None, &locales));
    let mut buf = String::new();
    rendered.bibliography.unwrap().items[0]
        .content
        .write_buf(&mut buf, hayagriva::BufWriteFormat::Plain)
        .unwrap();
    assert_eq!(buf, "(n.d.). Retrieved 2021, from https://example.com/");
}

#[test]
fn no_author() {
    let style = ArchivedStyle::by_name("apa").unwrap().get();
    let locales = locales();
    let Style::Independent(style) = style else {
        panic!("test has dependent style");
    };

    let lib = from_biblatex_str(
        r#"
        @misc{test,
          title = {Definition and objectives of systems development},
          url = {https://www.opentextbooks.org.hk/ditatopic/25323},
          language = {en},
          urldate = {2023-11-24},
          journal = {Open Textbooks for Hong Kong},
          date = {2016-01-19},
        }
      }"#,
    )
    .unwrap();
    let entry = lib.get("test").unwrap();

    let mut driver: BibliographyDriver<'_, Entry> = BibliographyDriver::new();
    driver.citation(CitationRequest::new(
        vec![CitationItem::new(entry, None, None, false, None)],
        &style,
        None,
        &locales,
        Some(1),
    ));

    let rendered = driver.finish(BibliographyRequest::new(&style, None, &locales));
    let mut buf = String::new();
    rendered.bibliography.unwrap().items[0]
        .content
        .write_buf(&mut buf, hayagriva::BufWriteFormat::Plain)
        .unwrap();

    assert_eq!(
        buf,
        "Definition and objectives of systems development. (2016, January 19). https://www.opentextbooks.org.hk/ditatopic/25323"
    );

    let mut buf = String::new();
    rendered.citations[0]
        .citation
        .write_buf(&mut buf, hayagriva::BufWriteFormat::Plain)
        .unwrap();
    assert_eq!(buf, "(Definition and Objectives of Systems Development, 2016)");
}

#[test]
fn disambiguation_year_suffix_follows_bibliography_order() {
    let style = ArchivedStyle::by_name("apa").unwrap().get();
    let locales = locales();
    let Style::Independent(style) = style else {
        panic!("test has dependent style");
    };

    let lib = hayagriva::io::from_yaml_str(
        r#"
        test3:
          type: misc
          author: Author
          title: Title 3
          date: 2025-01-01
        test1:
          type: misc
          author: Author
          title: Title 1
          date: 2025-01-01
        test2:
          type: misc
          author: Author
          title: Title 2
          date: 2025-01-01
        "#,
    )
    .unwrap();

    let mut driver: BibliographyDriver<'_, Entry> = BibliographyDriver::new();
    driver.citation(CitationRequest::new(
        lib.iter()
            .map(|e| CitationItem::new(e, None, None, false, None))
            .collect(),
        &style,
        None,
        &locales,
        Some(1),
    ));

    let rendered = driver.finish(BibliographyRequest::new(&style, None, &locales));
    let items: Vec<String> = rendered
        .bibliography
        .unwrap()
        .items
        .iter()
        .map(|item| {
            let mut buf = String::new();
            item.content
                .write_buf(&mut buf, hayagriva::BufWriteFormat::Plain)
                .unwrap();
            buf
        })
        .collect();

    assert_eq!(
        items,
        vec![
            "Author. (2025a, January 1). Title 1.",
            "Author. (2025b, January 1). Title 2.",
            "Author. (2025c, January 1). Title 3.",
        ]
    );
}

#[test]
fn author_cites_different_years_no_year_suffix() {
    let style = ArchivedStyle::by_name("chicago-author-date").unwrap().get();
    let locales = locales();
    let Style::Independent(style) = style else {
        panic!("test has dependent style");
    };

    let lib = from_biblatex_str(
        r#"
        @thesis{carlson1977,
          title = {Reference to Kinds in English},
          author = {Carlson, Gregory Norman},
          date = {1977},
        }

        @article{carlson2003,
          title = {Weak Indefinites},
          author = {Carlson, Gregory Norman},
          date = {2003-07-17},
        }
        "#,
    )
    .unwrap();
    let first = lib.get("carlson1977").unwrap();
    let second = lib.get("carlson2003").unwrap();

    let mut driver: BibliographyDriver<'_, Entry> = BibliographyDriver::new();
    for (entry, purpose) in [
        (first, Some(CitePurpose::Author)),
        (second, Some(CitePurpose::Author)),
        (first, Some(CitePurpose::Prose)),
    ] {
        driver.citation(CitationRequest::new(
            vec![CitationItem::new(entry, None, None, false, purpose)],
            &style,
            None,
            &locales,
            Some(1),
        ));
    }

    let rendered = driver.finish(BibliographyRequest::new(&style, None, &locales));
    let render = |i: usize| {
        let mut buf = String::new();
        rendered.citations[i]
            .citation
            .write_buf(&mut buf, hayagriva::BufWriteFormat::Plain)
            .unwrap();
        buf
    };

    assert_eq!(render(0), "Carlson");
    assert_eq!(render(1), "Carlson");
    assert_eq!(render(2), "Carlson (1977)");
}
