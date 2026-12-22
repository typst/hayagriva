//! Alphanumeric labels for citations.

use citationberg::{
    LongShortForm,
    taxonomy::{DateVariable, NameVariable, StandardVariable},
};
use std::{borrow::Cow, fmt::Write};
use unicode_segmentation::UnicodeSegmentation;

use crate::{csl::taxonomy::EntryLike, types::Person};

/// Citation labels in the form of numbers.
///
/// For example, the output could be Rass97 or MKG+21. \
/// Corresponds to LaTeX's `alphabetical` style.
#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub struct Alphanumerical {
    /// Defines how many letters are allowed to describe an entry.
    pub letters: usize,
}

impl Default for Alphanumerical {
    fn default() -> Self {
        Self::new()
    }
}

impl Alphanumerical {
    /// Create a new instance of this [`CitationStyle`].
    pub fn new() -> Self {
        Self { letters: 3 }
    }

    fn creators<E: EntryLike>(&self, entry: &E) -> String {
        let creators = get_creators(entry);

        match creators.len() {
            0 => {
                let pseudo_creator = if let Some(org) = entry.resolve_standard_variable(
                    LongShortForm::Long,
                    StandardVariable::Authority,
                ) {
                    org.to_string()
                } else if let Some(title) = entry.resolve_standard_variable(
                    LongShortForm::Long,
                    StandardVariable::Title,
                ) {
                    title.to_string()
                } else {
                    entry.key().chars().filter(|c| c.is_alphabetic()).collect::<String>()
                };

                pseudo_creator.graphemes(true).take(self.letters).collect()
            }
            1 => creators[0].name.graphemes(true).take(self.letters).collect(),
            2 | 3 => creators
                .iter()
                .filter_map(|person| person.name.graphemes(true).next())
                .collect(),
            _ => creators[0]
                .name
                .graphemes(true)
                .take(self.letters)
                .chain(std::iter::once("+"))
                .collect(),
        }
    }

    fn year<E: EntryLike>(entry: &E) -> Option<String> {
        let year = entry
            .resolve_date_variable(DateVariable::Issued)
            .or_else(|| entry.resolve_date_variable(DateVariable::Accessed))
            .map(|date| {
                let mut year = i32::abs(date.year % 100);
                if date.year <= 0 {
                    year += 1;
                }
                year
            });

        year.and_then(|y| {
            let mut num = String::with_capacity(2);
            write!(&mut num, "{y:02}").ok()?;
            Some(num)
        })
    }

    pub fn citation<E: EntryLike>(self, entry: &E) -> String {
        let creators = self.creators(entry);
        let mut res = creators.clone();
        let year_opt = Self::year(entry);
        if let Some(year) = year_opt.as_ref() {
            res += year;
        }

        res
    }
}

/// Get the creator of an entry.
fn get_creators<E: EntryLike>(entry: &E) -> Vec<Cow<'_, Person>> {
    let authors = entry.resolve_name_variable(NameVariable::Author);
    let editors = entry.resolve_name_variable(NameVariable::Editor);
    if !authors.is_empty() {
        authors
    } else if !editors.is_empty() {
        editors
    } else if let Some(creators) = entry.video_label_creators() {
        creators
    } else {
        let compilers = entry.resolve_name_variable(NameVariable::Compiler);
        if !compilers.is_empty() {
            return compilers;
        }

        entry.resolve_name_variable(NameVariable::Translator)
    }
}
