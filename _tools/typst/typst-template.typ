// Layout of the PDF version of the best practice guide (guide/index.qmd).
// Replaces Quarto's default Typst title block with front matter in the style
// of published technical guides: cover, publication details, contents, then
// one chapter per page run. Image paths are relative to guide/.

#let guide-green = rgb("#00452c")
#let guide-tint = rgb("#e3efe6")
#let guide-grey = luma(95)
// Filled from the document by _tools/pdf.lua (guide-version metadata and the
// #disclaimer section of guide/_glance.qmd)
#let guide-version = state("guide-version", none)
#let guide-disclaimer = state("guide-disclaimer", none)
#let guide-long-table = state("guide-long-table", false) // set by .long-table divs (pdf.lua)

#let article(
  title: none,
  subtitle: none,
  authors: none,
  keywords: (),
  date: none,
  abstract-title: none,
  abstract: none,
  thanks: none,
  cols: 1,
  lang: "en",
  region: "US",
  font: none,
  fontsize: 11pt,
  title-size: 1.5em,
  subtitle-size: 1.25em,
  heading-family: none,
  heading-weight: "bold",
  heading-style: "normal",
  heading-color: black,
  heading-line-height: 0.65em,
  mathfont: none,
  codefont: none,
  linestretch: 1,
  sectionnumbering: none,
  linkcolor: none,
  citecolor: none,
  filecolor: none,
  toc: false,
  toc_title: none,
  toc_depth: none,
  toc_indent: 1.5em,
  lof: false,
  lof-title: none,
  lot: false,
  lot-title: none,
  doc,
) = {
  let author-names = if authors != none { authors.map(a => a.name) } else { () }
  set document(title: title, keywords: keywords)
  set document(author: author-names.map(n => content-to-string(n)).join(", ", last: " & ")) if author-names != ()

  // Body text: readable sans-serif (Segoe UI 11 pt, size set in guide/index.qmd), light letter and word
  // spacing, ragged right, no italics (see the authors' typography preferences)
  set text(lang: lang, region: region, size: fontsize,
           font: ("Segoe UI", "Verdana"),
           tracking: 0.01em, spacing: 110%)
  show emph: it => text(style: "normal", weight: "bold", it.body)
  set par(justify: false, leading: 0.72em, spacing: 1.05em)
  set list(spacing: 0.95em, indent: 0.3em, body-indent: 0.6em)
  set enum(spacing: 0.95em, indent: 0.3em, body-indent: 0.6em)
  set terms(spacing: 1.1em, hanging-indent: 1.2em)
  show terms.item: it => block(above: 1.1em, below: 1.1em, breakable: false)[#strong(it.term) \ #pad(left: 1.2em, it.description)]
  show link: set text(fill: guide-green)
  set heading(numbering: sectionnumbering)

  // Tables and figures: never split across pages, with room around them
  set table(
    inset: (x: 7pt, y: 6pt),
    stroke: (x, y) => if y == 0 { (bottom: 0.9pt + guide-green) } else { (bottom: 0.4pt + luma(205)) },
  )
  show table.cell.where(y: 0): set text(weight: "bold")
  show table: it => context { if guide-long-table.get() { it } else { block(breakable: false, it) } }
  show figure: set block(breakable: false, above: 1.8em, below: 1.8em)
  show figure.caption: set text(size: 10.5pt, fill: guide-grey)

  // Headings: each chapter starts on a new page
  show heading.where(level: 1): it => {
    pagebreak(weak: true)
    v(0.4cm)
    block(below: 1.6em, sticky: true)[
      #if it.numbering != none [
        #text(size: 11pt, weight: "bold", fill: guide-green, tracking: 0.08em)[SECTION #counter(heading).display("1")]
        #v(0.3em)
      ]
      #text(size: 22pt, weight: "bold", fill: guide-green)[#it.body]
      #v(0.2em)
      #line(length: 100%, stroke: 1.2pt + guide-green)
    ]
  }
  show heading.where(level: 2): it => block(above: 1.7em, below: 0.8em, sticky: true)[
    #set text(size: 14.5pt, weight: "bold", fill: guide-green)
    #if it.numbering != none [#counter(heading).display(it.numbering)#h(0.6em)]#it.body
  ]
  show heading.where(level: 3): it => block(above: 1.4em, below: 0.7em, sticky: true)[
    #set text(size: 12pt, weight: "bold")
    #it.body
  ]

  // ---- Cover ----
  page(margin: 0pt, numbering: none, header: none, footer: none)[
    #block(width: 100%, height: 40%, fill: guide-green, inset: (x: 2.5cm, top: 2.5cm, bottom: 1.6cm))[
      #text(size: 12pt, fill: guide-tint, tracking: 0.1em)[MOOSE RESEARCH INITIATIVE · THEME 4]
      #v(1fr)
      #block(width: 90%)[#text(size: 30pt, weight: "bold", fill: white)[#title]]
      #v(0.5em)
      #if subtitle != none { text(size: 17pt, fill: guide-tint)[#subtitle] }
    ]
    #v(1.2cm)
    #align(center)[#image("../figures/hero.png", width: 78%)]
    #v(1fr)
    #pad(x: 2.5cm, bottom: 2.2cm)[
      #text(size: 13pt)[#author-names.map(n => box(n)).join([ #h(0.3em)·#h(0.3em) ])]
      #v(0.5em)
      #text(size: 12pt, fill: guide-grey)[#context { let v = guide-version.final(); if v != none [Version #v #h(0.4em)·#h(0.4em)] }#if date != none [Last updated #date]]
      #v(1.4cm)
      #grid(
        columns: (auto, auto),
        column-gutter: 1.4cm,
        align: horizon,
        image("../figures/logos/ubc-full.png", height: 1.45cm),
        image("../figures/logos/fri.png", height: 1.05cm),
      )
    ]
  ]

  // ---- Publication details ----
  page(numbering: none, footer: none)[
    #v(1fr)
    #set text(size: 11pt)
    #set par(spacing: 1em, leading: 0.75em)
    #text(size: 14pt, weight: "bold", fill: guide-green)[#title]
    #if subtitle != none [ \ #text(size: 12pt)[#subtitle]]

    *Authors:* #author-names.join(", ")

    *Published by:* Moose Research Initiative, Theme 4. A collaboration of the University of British Columbia, fRI Research and the Government of Alberta.

    *Funding:* This guide was funded by the Forest Resource Improvement Association of Alberta (FRIAA), grant FRI-24-08. #link("https://friaa.ab.ca/")

    #context { let v = guide-version.final(); if v != none [*Version #v.* ] }#if date != none [*Last updated #date.* The guide is revised as new results become available; the online version is always the most recent.]

    *Suggested citation:* \
    Hambrecht, L., Goto, H., Coops, N. C., & Stenhouse, G. (2026). Drones for moose and ungulate surveys: a best practice guide. Moose Research Initiative, Theme 4. University of British Columbia and fRI Research. #link("https://hambrecht.github.io/mri/guide/")

    *Online version:* #link("https://hambrecht.github.io/mri/guide/") \
    *Supporting research and code workflows:* #link("https://hambrecht.github.io/mri/")

    *Cover photo:* Tom Koerner, U.S. Fish and Wildlife Service, "Moose at Seedskadee National Wildlife Refuge" (public domain, via Wikimedia Commons), background removed.

    *Licence:* © 2026 the authors. This guide is licensed under a Creative Commons Attribution 4.0 International licence (CC BY 4.0): #link("https://creativecommons.org/licenses/by/4.0/"). You may copy, share and adapt it for any purpose, as long as you give appropriate credit. The University of British Columbia and fRI Research logos are not covered by this licence.
    #v(0.5cm)
  ]

  // ---- Disclaimer ----
  context {
    let d = guide-disclaimer.final()
    if d != none {
      page(numbering: none, footer: none)[
        #text(size: 22pt, weight: "bold", fill: guide-green)[Disclaimer]
        #v(0.2em)
        #line(length: 100%, stroke: 1.2pt + guide-green)
        #v(0.8em)
        #d
      ]
    }
  }

  // ---- Contents ----
  if toc {
    page(numbering: none, footer: none)[
      // The title is plain text, not a heading, so it gets no chapter page break
      #text(size: 22pt, weight: "bold", fill: guide-green)[#if toc_title != none { toc_title } else [Contents]]
      #v(0.2em)
      #line(length: 100%, stroke: 1.2pt + guide-green)
      #v(0.8em)
      #set text(size: 11pt)
      #set par(leading: 0.45em, spacing: 0.45em)
      #show outline.entry.where(level: 1): it => { v(0.6em, weak: true); text(size: 12pt, strong(it)) }
      #outline(title: none, depth: 2, indent: 1.4em)
    ]
  }

  // ---- Body ----
  set page(
    numbering: "1",
    footer: context {
      set text(size: 9pt, fill: guide-grey)
      line(length: 100%, stroke: 0.4pt + luma(200))
      v(-0.3em)
      grid(
        columns: (1fr, auto),
        [#title #h(0.5em)·#h(0.5em) © 2026 the authors, CC BY 4.0],
        counter(page).display("1"),
      )
    },
  )
  counter(page).update(1)
  doc
}

#set table(inset: 6pt, stroke: none)
