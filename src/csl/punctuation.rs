use crate::{ElemChild, ElemChildren};

/// Quotation marks of the current locale.
pub(super) struct QuoteMarks<'a> {
    pub outer: (&'a str, &'a str),
    pub inner: (&'a str, &'a str),
}

/// Normalize punctuation on rendered [ElemChildren], i.e., collapse spaces and
/// punctuation where appropriate and pull punctuation into quotes iff `quotes`
/// is passed.
pub(super) fn normalize(children: &mut ElemChildren, quotes: Option<&QuoteMarks>) {
    let mut leaves = Vec::new();
    collect_leaves(&mut children.0, &mut leaves);
    if let Some(quotes) = quotes {
        pull_into_quotes(&mut leaves, quotes);
    }
    collapse(&mut leaves);
}

/// Text of one [ElemChild].
type Leaf<'a> = Option<&'a mut String>;

/// Collect all [Leaf]s of `children` into `out`.
fn collect_leaves<'a>(children: &'a mut [ElemChild], out: &mut Vec<Leaf<'a>>) {
    for child in children {
        match child {
            ElemChild::Text(t) => out.push(Some(&mut t.text)),
            ElemChild::Elem(e) => collect_leaves(&mut e.children.0, out),
            ElemChild::Markup(_)
            | ElemChild::Link { .. }
            | ElemChild::Transparent { .. } => out.push(None),
        }
    }
}

/// Move punctuation (`.`, `,`, `!`, `?`) following a closing quotation mark
/// inside of the quote, e.g., `"Title".`=> `"Title."`. The punctuation is
/// dropped if the quoted text already ends in the same punctuation, or if it
/// is a period after terminal punctuation (e.g., `"Why?".` => `"Why?"`).
///
/// Quote depth is tracked so that a lone `’` (an apostrophe) is not taken for
/// a closing inner quote.
fn pull_into_quotes(leaves: &mut [Leaf], quotes: &QuoteMarks) {
    let pairs = [quotes.outer, quotes.inner];
    let mut depth = [0usize; 2];
    // Where the last closing quote was: (leaf, start, end).
    let mut last_close: Option<(usize, usize, usize)> = None;

    for i in 0..leaves.len() {
        let mut pos = 0;
        while let Some(rest) = leaves[i]
            .as_deref()
            .and_then(|s| s.get(pos..))
            .filter(|r| !r.is_empty())
        {
            // Check closing mark: for quotes whose opening and closing marks
            // are the same, a mark at depth > 0 closes.
            let mut matched = None;
            for (k, (open, close)) in pairs.iter().enumerate() {
                if !close.is_empty() && rest.starts_with(close) && depth[k] > 0 {
                    matched = Some((k, close.len(), true));
                    break;
                }
                if !open.is_empty() && rest.starts_with(open) {
                    matched = Some((k, open.len(), false));
                    break;
                }
            }

            let Some((k, len, closing)) = matched else {
                pos += rest.chars().next().unwrap().len_utf8();
                continue;
            };

            if !closing {
                depth[k] += 1;
                pos += len;
                continue;
            }

            depth[k] -= 1;
            let quote_start = pos;
            pos += len;
            // A closing quote directly following another one (`’”`).
            let outer_start = match last_close {
                Some((li, start, end)) if li == i && end == quote_start => start,
                _ => quote_start,
            };

            // Pull punctuation inside all closing quotes that end here, in the
            // correct order.
            let mut insert = outer_start;
            while let Some((j, at, c @ ('.' | ',' | '!' | '?'))) = char_at(leaves, i, pos)
            {
                leaves[j].as_mut().unwrap().remove(at);
                // Drop the moved char if it would duplicate some punctuation.
                let before = char_before(leaves, i, insert);
                if before == Some(c) || (c == '.' && matches!(before, Some('?' | '!'))) {
                    continue;
                }
                leaves[i].as_mut().unwrap().insert(insert, c);
                insert += c.len_utf8();
                pos += c.len_utf8();
            }
            last_close = Some((i, insert, pos));
        }
    }
}

/// Collapse spaces and periods across leaf boundaries. Within a leaf the text
/// is preserved, so that an ellipsis (`...`) in not affected.
fn collapse(leaves: &mut [Leaf]) {
    let mut prev: Option<char> = None;
    for leaf in leaves {
        let Some(s) = leaf else {
            prev = None;
            continue;
        };
        if prev == Some(' ') {
            let cut = s.len() - s.trim_start_matches(' ').len();
            s.drain(..cut);
        }
        if matches!(prev, Some('.' | '?' | '!')) && s.starts_with('.') {
            s.remove(0);
        }
        if let Some(c) = s.chars().next_back() {
            prev = Some(c);
        }
    }
}

/// The last char before byte `pos` of leaf `i`, looking back through earlier
/// leaves if necessary.
fn char_before(leaves: &[Leaf], i: usize, pos: usize) -> Option<char> {
    if let Some(c) = leaves[i].as_ref()?[..pos].chars().next_back() {
        return Some(c);
    }
    for leaf in leaves[..i].iter().rev() {
        let s = leaf.as_ref()?;
        if let Some(c) = s.chars().next_back() {
            return Some(c);
        }
    }
    None
}

/// The position (leaf position, char position in that leaf, and char) of the
/// first character at or after byte `pos` of leaf `i`, looking ahead through
/// later leaves if needed.
fn char_at(leaves: &[Leaf], i: usize, pos: usize) -> Option<(usize, usize, char)> {
    if let Some(c) = leaves[i].as_ref()?[pos..].chars().next() {
        return Some((i, pos, c));
    }
    // Not found in leaf `i`. Take the first char of the next existing leaf.
    for (j, leaf) in leaves.iter().enumerate().skip(i + 1) {
        let s = leaf.as_ref()?;
        if let Some(c) = s.chars().next() {
            return Some((j, 0, c));
        }
    }
    None
}
