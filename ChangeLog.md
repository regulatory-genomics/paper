# Changelog for paper

## Unreleased changes

- Keep supplement floats in the section where they are declared in PDF output:
  the LaTeX template now inserts a float barrier before every `Supplementary
  Note` heading, so figures and tables declared in a supplement section are
  flushed before the next note starts instead of drifting into it
  (double-column floats included). Main-text figures are not barriered and may
  float across section boundaries as usual. A supplement figure declared near
  a note's end may appear on the page where the next note begins, directly
  above its heading.
- Add optional `abstract-title` metadata field: when set, the value is rendered
  as a heading above the abstract in PDF (LaTeX), HTML, and DOCX output. Some
  journals require an "Abstract" subtitle; e.g. `abstract-title: Abstract`.
  Pandoc's HTML and DOCX writers previously forced an "Abstract" title even
  when the field was unset; the subtitle is now opt-in and absent by default,
  and the HTML template no longer emits an empty abstract-title div.
- Render bare URLs in Markdown as hyperlinks: the LaTeX reader now enables
  `autolink_bare_uris`, so URLs written as plain text (including those wrapped
  in parentheses) become clickable `\url{}` links that break at any character
  in PDF output.
- Left-align the title and author list in the title block of PDF, HTML, and
  DOCX output; affiliations, equal-contribution, lead-contact, and
  correspondence notes were already left-aligned.
- Register `sec:`-labelled headings in the cross-reference filter. Section
  references such as `[@sec:methods]` now resolve to the referenced section's
  title, hyperlinked to the heading, instead of rendering an undefined
  reference marker. Duplicate `sec:` labels are build errors.
- Add optional `lead-contact` author field. At most one author may set
  `lead-contact: true`; the author receives a numeric superscript mark (the
  next number after the affiliation marks) and a `ⁿLead contact` note is
  rendered in the institute block — affiliations, equal-contribution note,
  lead contact, and correspondence, left-aligned as one block directly below
  the author names — in PDF, HTML, and DOCX output. The
  corresponding-author envelope mark (✉) is always the last author mark.
- Change the equal-contribution author mark from `*` to a shared number
  allocated after the affiliation marks; the note now reads
  `ⁿThese authors contributed equally`.
- Add `citation-key` metadata field: a map of citation key aliases, e.g.
  `citation-key: {id1: doi:10.1038/s41592-023-02139-9}`. Citations written as
  `[@cite:id1]` are replaced by the mapped identifier before citations are
  processed; citing an undefined key is a build error.
