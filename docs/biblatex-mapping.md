# Bib(La)TeX to Hayagriva mapping

This document describes how Hayagriva converts Bib(La)TeX entries into Hayagriva
`Entry` values.

> **Source of truth:** the implementation in [`src/interop.rs`](../src/interop.rs)
> (primarily `TryFrom<&biblatex::Entry> for Entry`). If this document and the code
> disagree, the code is authoritative; please update this document when changing the
> mapping.

## Scope and entry points

- Direction: **Bib(La)TeX -> Hayagriva** (import only). Hayagriva currently does not
  export Hayagriva entries back to BibLaTeX.
- Parser/library: Hayagriva uses the [`biblatex`](https://docs.rs/biblatex/0.12.0/biblatex/)
  Rust crate (version `0.12.x`, see `Cargo.toml`) to parse Bib(La)TeX input. This is
  the parser/model version used by Hayagriva (not a claim about a specific BibLaTeX
  package release). BibTeX input is accepted insofar as the `biblatex` crate parses it;
  BibLaTeX-specific fields/types are the primary model.
- API entry points:
  - `hayagriva::io::from_biblatex_str(&str)` parses a BibLaTeX source string.
  - `hayagriva::io::from_biblatex(&biblatex::Bibliography)` converts a parsed
    bibliography.
  - `Entry` implements `TryFrom<&biblatex::Entry>`.

## How conversion behaves

- The converter maps fields that are present. It does **not** enforce BibLaTeX
  "required/optional" field rules per entry type; missing fields are generally
  ignored.
- Conversion is type-aware: the BibLaTeX entry type selects the Hayagriva
  `EntryType`, may create a parent entry, and may place some fields on the item,
  its parent, or a multi-volume ("mv") parent.
- Some values are lossy or intentionally not mapped (see [Limitations](#limitations)).
- Known mapping bugs may exist; see the issue tracker (for example, issue #437 was
  reported in the discussion that requested this document).

## Entry type mapping

The table below reflects `tex_kinds!` in `src/interop.rs`. "Parent type" means a
parent `Entry` is created with that type. "MV expansion" means a multi-volume
parent layer is created when the source has both `maintitle` and `volume`.

| BibLaTeX type | Hayagriva type | Parent type | MV expansion |
|---|---|---|---|
| `@article` | `article` | `periodical` | no |
| `@book` | `book` | none | yes |
| `@mvbook` | `book` | none | no |
| `@inbook` | `chapter` | `book` | yes |
| `@bookinbook` | `book` | `book` | yes |
| `@suppbook` | `misc` | `book` | yes |
| `@booklet` | `misc` | none | no |
| `@collection` | `anthology` | none | yes |
| `@mvcollection` | `anthology` | none | no |
| `@incollection` | `anthos` | `anthology` | yes |
| `@suppcollection` | `misc` | `anthology` | yes |
| `@manual` | `reference` | none | no |
| `@misc` | `misc` | none | no |
| `@online` | `web` | none | no |
| `@patent` | `patent` | none | no |
| `@periodical` | `periodical` | none | yes |
| `@suppperiodical` | `misc` | `periodical` | yes |
| `@proceedings` | `proceedings` | none | yes |
| `@mvproceedings` | `proceedings` | none | no |
| `@inproceedings` | `article` | `proceedings` | yes |
| `@reference` | `reference` | none | yes |
| `@mvreference` | `reference` | none | no |
| `@inreference` | `entry` | `reference` | yes |
| `@report` | `report` | none | yes |
| `@techreport` | `report` | none | yes |
| `@thesis` | `thesis` | none | no |
| `@mastersthesis` | `thesis` | none | no |
| `@phdthesis` | `thesis` | none | no |
| `@unpublished` | `manuscript` | none | yes |
| `@software` | `misc` | none | no |
| `@dataset` | `repository` | none | no |
| `@set` | `misc` | none | no |
| `@xdata` | `misc` | none | no |
| unknown type | `misc` | none | no |

Special case: an unknown BibLaTeX type named `legislation` (case-insensitively) is
mapped to Hayagriva `legislation`. If such an entry has `journaltitle`, a `misc`
parent is created so the journal title can be attached.

## Field mapping

"Target" indicates where the value is stored:

- **item**: the converted Hayagriva entry.
- **parent**: the immediate parent created by the type mapping (when present).
- **mv parent**: the multi-volume parent (when MV expansion applies).

Note: some fields use the immediate type-mapped parent (`book()` in `src/interop.rs`), not an mv parent. MV-only parents do not receive those fields unless explicitly noted.

| BibLaTeX field(s) | Hayagriva target | Notes |
|---|---|---|
| `author` | `item.authors` | Person names are parsed into Hayagriva person structures. |
| `editor` / `editora` / `editorb` / `editorc` (+ `editortype`/role) | `item.editors` or `item.affiliated` | Roleless/default editors become `editors`; typed roles become affiliated people (see [Roles](#editor-and-related-roles)). |
| `holder` | `item.affiliated` (holder) |  |
| `bookauthor` | `parent.authors` | Only when an immediate type-mapped parent exists. |
| `annotator` | `item.affiliated` (annotator) |  |
| `commentator` | `item.affiliated` (commentator) |  |
| `translator` | `item.affiliated` (translator) |  |
| `afterword` | `item.affiliated` (afterword) |  |
| `foreword` | `item.affiliated` (foreword) |  |
| `introduction` | `item.affiliated` (introduction) |  |
| `title` | `item.title` |  |
| `shorttitle` | `item.title.short` | Stored as the short form of the title. |
| `subtitle`, `titleaddon` | (not mapped) | Currently ignored. |
| `maintitle` | `mv parent.title` | Used when an mv parent exists (mv expansion requires both `maintitle` and `volume`). |
| `booktitle` | `parent.title` | For entries with an immediate type-mapped parent, except article/unknown journal handling below. |
| `journaltitle` / `journal` | `parent.title` | For `@article` and unknown types (including `legislation` special case). |
| `eventdate` | conference parent `date` | Only for proceedings-like types (`@proceedings`, `@mvproceedings`, `@inproceedings`) and only when event info is present. |
| `eventtitle` | conference parent `title` | Same condition as `eventdate`; creates a `conference` parent. |
| `venue` | conference parent `location` | Same condition as `eventdate`. |
| `date` | `item.date` | Only typed/parsed BibLaTeX date values are mapped. |
| `edition` | `parent.edition` or `item.edition` | Placed on parent when an immediate type-mapped parent exists. |
| `issue` | `parent.issue` or `item.issue` | Only for `@article` and `@proceedings`. |
| `issuetitle` | `parent.title` or `item.title` | Only for `@article` and `@proceedings` (can override title on that target). |
| `number` | `parent.issue` or `item.issue` / `item.serial-number` | If an immediate type-mapped parent exists, mapped to parent `issue`. Otherwise mapped to `serial-number` (key `serial`) for `report`, `patent`, `entry`, `reference`; mapped to `issue` for other item types. |
| `eid` | `item.serial-number` (key `serial`) | Only for `@article`. |
| `volume` | `parent.volume` or `item.volume` | Placed on parent when an immediate type-mapped parent exists. |
| `volumes` | `mv parent.volume-total` | Only when an mv parent exists. |
| `version` | `item.serial-number` (key `version`) |  |
| `doi` | `item.doi` |  |
| `isbn` | `item.isbn` |  |
| `issn` | `item.issn` |  |
| `isan` | `item.serial-number` (key `isan`) |  |
| `ismn` | `item.serial-number` (key `ismn`) |  |
| `iswc` | `item.serial-number` (key `iswc`) |  |
| `eprint` + `eprinttype` | `item.arxiv` or `item.pmid` | `eprinttype=arxiv` -> `arxiv`; `eprinttype=pubmed` -> `pmid`; other eprint types are not mapped. |
| `url` | `item.url.value` | Parsed as a URL; invalid URLs are not set. |
| `urldate` | `item.url.date` | Only when `url` is parsed successfully and the date is typed/parsed. |
| `location` / `address` | `parent.publisher.location` or `item.publisher.location` |  |
| `publisher` | `parent.publisher.name` or `item.publisher.name` | Combined with `location` when present. Multiple publisher values are joined with commas. |
| `organization` | `parent.organization` or `item.organization` |  |
| `institution` / `school` | `parent.organization` or `item.organization` | Used when `organization` is not present. |
| `howpublished` | `parent.note` or `item.note` | Placed on parent when an immediate type-mapped parent exists. |
| `pages` | `item.page-range` | Supports typed ranges and verbatim/fallback string ranges. |
| `pagetotal` | `parent.page-total` or `item.page-total` | Placed on parent when an immediate type-mapped parent exists. Only set when the value parses as a number. |
| `note` | `item.note` |  |
| `annotation` / `addendum` | `item.note` | Used as a fallback only when `note` is not already set (`annotation` preferred over `addendum`). |
| `abstract` | `item.abstract` |  |
| `type` | `item.genre` | BibLaTeX `type` is mapped to Hayagriva `genre` (not entry type). Some common thesis/report/media values are normalized (e.g. `phdthesis` -> `Doctoral dissertation`, `mathesis` -> `Master's thesis`, `techreport` -> `technical report`). If `type` is absent, Hayagriva sets default genres for `@mastersthesis` (`Master's thesis`), `@phdthesis` (`Doctoral dissertation`), and `@techreport` (`technical report`). |
| `series` | new parent `title` | Creates/attaches a parent entry carrying the series title; when mv/book parents exist, the series is attached above the relevant parent. |
| `chapter` | `item.chapter` | Mapped to Hayagriva chapter number/section (not a chapter entry type). |
| `language` / `langid` | `item.language` | Uses the first `language` value when available, otherwise `langid`. Non-typed/unsupported chunked language values are ignored. |

## Editor and related roles

BibLaTeX editor-like fields are converted as follows:

| BibLaTeX editor type | Hayagriva role |
|---|---|
| `editor` | editors (`item.editors`) |
| `compiler` | affiliated compiler |
| `founder` | affiliated founder |
| `collaborator` | affiliated collaborator |
| `organizer` | affiliated organizer |
| `director` | affiliated director |
| `producer` (unknown role string) | affiliated producer |
| `scriptwriter` (unknown role string) | affiliated writer |
| `writer` for `@video` (unknown role string) | affiliated writer |
| `none` for `@video` or `@music` (unknown role string) | affiliated cast member |
| other unknown role | affiliated unknown role (preserved) |
| `continuator`, `redactor`, `reviser` | currently no Hayagriva role mapping |

## Limitations and notes

- **No export mapping:** there is no Hayagriva -> BibLaTeX writer in this crate.
- **No required-field validation:** conversion does not reject entries missing
  BibLaTeX-required fields; it maps available data.
- **Lossy/unsupported fields:** some BibLaTeX fields are not mapped (notably
  `subtitle` and `titleaddon`). Unsupported eprint types are also not mapped.
- **Date handling:** only typed/parsed date values are used for `date`,
  `eventdate`, and `urldate`; chunked/unparsed date values may be dropped.
- **Language handling:** chunked language values are currently ignored.
- **Heuristic type handling:** unknown BibLaTeX types default to `misc`, except the
  special-case `legislation` handling described above.
- **BibTeX/BibLaTeX differences:** the `biblatex` crate provides a unified parse
  model, but BibTeX's older/looser conventions can be less expressive than
  BibLaTeX. When in doubt, inspect `src/interop.rs` and the resulting Hayagriva
  entry.

For the Hayagriva data model and field names, see [`docs/file-format.md`](file-format.md).
