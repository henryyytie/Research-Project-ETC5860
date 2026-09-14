// Monash Honours Thesis — Typst template for Quarto by Rob J Hyndman


// ── Main template function ─────────────────────────────────────────────────────
#let thesis(
  title:       none,
  author:      none,
  degrees:     none,
  degreetype:  "Bachelor of Commerce (Honours)",
  affiliation: none,
  submitted:   none,
  supervisor:  none,
  margin: (left: 2cm, right: 2cm, top: 1.5cm, bottom: 2cm),
  paper: "a4",
  lang: "en",
  region: "AU",
  font:        "libertinus serif",
  fontsize:    11pt,
  heading-font: "Fira Sans",
  heading-weight: "bold",
  heading-style: "normal",
  linestretch: 1.4,
  sectionnumbering: "1.1",
  toc:         true,
  toc-title:   "Contents",
  toc-depth:   2,
  doc,
) = {

  // ── Colours ────────────────────────────────────────────────────────────────
  let monash-blue   = rgb("#253b72")

  // ── Document metadata ──────────────────────────────────────────────────────
  // set document(author: ...) requires a string, but author arrives as content
  // from the pandoc template, so we only set the title here.
  if title != none {
    set document(title: title)
  }

  // ── Typography ─────────────────────────────────────────────────────────────
  set text(font: font, size: fontsize, lang: lang, region: region)
  set par(
    justify: true,
    leading:  0.65em * linestretch,
    spacing:  1.0em  * linestretch,
  )

  // ── Heading numbering ──────────────────────────────────────────────────────
  set heading(numbering: (..nums) => {
    if nums.pos().len() <= 2 {
      numbering(sectionnumbering, ..nums)
    }
  })

  // ── Heading styles ─────────────────────────────────────────────────────────
  // Level 1 — chapter title with "Chapter N" prefix on numbered chapters
  show heading.where(level: 1): it => {
    pagebreak(weak: true)
    v(2cm)
    set text(font: heading-font, fill: monash-blue)
    if it.numbering != none {
      // Numbered chapter: "Chapter N" label then title on new line
      block(width: 100%, below: 1.2em)[
        #set par(spacing: 0pt)
        #text(size: 0.9em, weight: "regular")[
          #context [Chapter #counter(heading).at(here()).first()]
        ]
        #v(1.5em)
        #text(size: 1.65em, weight: "bold")[#it.body]
      ]
    } else {
      // Unnumbered (front-matter headings: Abstract, Declaration, etc.)
      block(width: 100%, below: 1.2em)[
        #text(size: 1.65em, weight: "bold")[#it.body]
      ]
    }
    v(0.7cm)
  }

  // Level 2 — section
  show heading.where(level: 2): it => {
    v(2em, weak: true)
    set text(font: heading-font, size: 1.1em, weight: "bold", fill: monash-blue)
    block(below: 0.5em)[#it]
    v(1.2em, weak: true)
  }

  // Level 3 — subsection
  show heading.where(level: 3): it => {
    v(1.6em, weak: true)
    set text(font: heading-font, size: 1.0em, weight: "bold", fill: monash-blue)
    block(below: 0.25em)[#it.body]
    v(1em, weak: true)
  }

  // ── Table of contents styling ──────────────────────────────────────────────
  show outline: it => {
    set text(font: heading-font, size: 10.5pt)
    it
  }
  show outline.entry.where(level: 1): it => {
    v(1.4em, weak: true)
    strong(it)
  }

  // ── Figure captions ────────────────────────────────────────────────────────
  show figure.caption: it => {
    set text(size: 0.9em)
    align(left)[
      #strong[#it.supplement #it.counter.display(it.numbering):]
      #emph[#it.body]
    ]
  }

  // ── Tables ─────────────────────────────────────────────────────────────────
  set table(inset: 6pt, stroke: none)
  show table.cell.where(y: 0): set text(weight: "bold")
  show table.hline: set line(stroke: 0.4pt)
  show figure.where(kind: table): set figure(placement: top)

  // ── Links ──────────────────────────────────────────────────────────────────
  show link: set text(fill: monash-blue)

  // ── Page layout (header / footer switch on body state) ─────────────────────
  // We manage all page numbering manually so we can freely switch between
  // roman numerals (front matter) and arabic (body) without set page changes.
  set page(
    paper: "a4",
    margin: 2.5cm
  )

  // ── Title page ─────────────────────────────────────────────────────────────
  // Rendered as an explicit page element so its own settings don't persist.
  page(
    paper: "a4",
    margin: 2.5cm,
    numbering: none,
    header: none,
    footer: none,
  )[
    #set align(center)
    #set text(font: heading-font)

    #image("figures/monash-logo.jpg", width: 10cm)

    #v(3cm)

    #text(size: 24pt, weight: "bold", fill: monash-blue)[#title]

    #v(1.5cm)

    #text(size: 18pt)[#author]

    #if degrees != none {
      v(0.3cm)
      text(size: 13pt, style: "italic")[#degrees]
    }

    #v(1fr)

    #text(size: 13pt)[
      A thesis submitted for the degree of \
      #strong[#degreetype] \
      at Monash University in #submitted \
      #if affiliation != none { affiliation }
    ]

    #if supervisor != none {
      v(0.6cm)
      text(size: 11pt)[Supervised by: #supervisor]
    }
  ]

  // Reset counter so front matter starts at page i
  counter(page).update(1)

  // ── Table of contents ─────────────────────────────────────────────────────
  if toc {
    pagebreak(weak: true)
    outline(
      title: text(
        font: heading-font,
        size: 24pt,
        weight: "bold",
        fill: monash-blue,
        toc-title,
      ),
      depth: toc-depth,
      indent: 1.5em,
    )
    pagebreak()
  }

  // ── Document body ──────────────────────────────────────────────────────────
  // Comprises front matter (index.qmd) followed by numbered chapters.
  // Front matter ends with  #thesis-body-start()  which switches pagination.
  doc
}
