// =============================================================================
// MISE EN PAGE DU RAPPORT (format Typst de Quarto) : sobre, texte en noir
// Rien à modifier ici pour rédiger : le texte est dans rapport.qmd.
// Police : Libertinus Serif (livrée avec Typst) pour tout le texte ; Inter
// (dossier polices/) ne sert qu'aux flèches ↩ et ↗, absentes de Libertinus.
// =============================================================================

// --- Couleurs et polices ------------------------------------------------------
#let noir      = black            // tout le texte, les titres, les liens et les filets
#let gris-txt  = black
#let serif = ("Libertinus Serif",)
#let sans  = ("Inter",)            // flèches seulement

#let content-to-text(c) = {
  if c == none { "" }
  else if type(c) == str { c }
  else if c.has("text") { c.text }
  else if c.has("children") { c.children.map(content-to-text).join("") }
  else if c.has("body") { content-to-text(c.body) }
  else { " " }
}

// --- La fonction principale -----------------------------------------------------
#let revue(
  title: none, subtitle: none, authors: (), rubrique: none, revue-nom: none,
  revue-detail: "", titre-court: none, pied: "", correspondance: none, doc,
) = {
  set document(title: content-to-text(title),
               author: authors.map(content-to-text).join(", "))
  set text(font: serif, size: 10pt, lang: "fr", region: "FR", hyphenate: true)
  set par(justify: true, leading: 0.56em, spacing: 0.75em)
  set columns(gutter: 0.6cm)

  set page(
    paper: "a4",
    margin: (top: 2.3cm, bottom: 2.2cm, x: 1.75cm),
    columns: 2,
    header-ascent: 30%,
    footer-descent: 30%,
    header: context {
      if counter(page).get().first() > 1 {
        set text(size: 8pt, style: "italic")
        grid(columns: (1fr, auto), align: (left, right), titre-court, revue-nom)
        v(-0.55em)
        line(length: 100%, stroke: 0.4pt)
      }
    },
    footer: context align(center, text(size: 9pt, str(counter(page).get().first()))),
  )

  // Titres numérotés, en noir
  set heading(numbering: "1.1")
  show heading: set text(font: serif, hyphenate: false)
  show heading.where(level: 1): it => {
    set text(size: 12pt, weight: "bold")
    block(above: 1.15em, below: 0.6em, sticky: true)[
      #if it.numbering != none { counter(heading).display(it.numbering) + h(0.6em) }#it.body
    ]
  }
  show heading.where(level: 2): it => {
    set text(size: 10.5pt, weight: "bold")
    block(above: 1em, below: 0.5em, sticky: true)[
      #if it.numbering != none { counter(heading).display(it.numbering) + h(0.5em) }#it.body
    ]
  }
  show heading.where(level: 3): it => block(above: 0.9em, below: 0.45em, sticky: true,
    text(size: 10pt, style: "italic", it.body))

  // Liens en noir ; flèches dans la police Inter (qui contient ↩ ↗ →)
  show "↩": set text(font: sans, size: 0.9em)
  show "↗": set text(font: sans, size: 0.85em)
  show "→": set text(font: sans, size: 0.9em)

  // Notes de bas de page : en petit, sous un filet
  set footnote.entry(separator: line(length: 30%, stroke: 0.4pt), gap: 0.4em,
                     clearance: 0.8em)
  show footnote.entry: set text(size: 7.8pt)
  show footnote.entry: set par(leading: 0.45em, justify: true)

  // Figures et tableaux : « Figure 1. » en gras, légende en petit
  show figure.caption: it => {
    set par(justify: false, leading: 0.45em)
    set text(size: 8.5pt)
    text(weight: "bold", it.supplement + [ ] + context it.counter.display(it.numbering) + [.])
    [ ]
    it.body
  }
  set figure(gap: 0.55em)
  show figure: set block(above: 1em, below: 1em)
  show figure.where(kind: "quarto-float-tbl"): set figure.caption(position: top)
  show table: set text(size: 8pt, hyphenate: false)
  show table: set par(justify: false, leading: 0.4em)
  // Tableaux à trois filets (haut, sous l'en-tête, bas), sans fond
  set table(stroke: (_, y) => if y == 0 { (bottom: 0.5pt) }, inset: (x: 3.5pt, y: 2.6pt))
  show table.cell.where(y: 0): set text(weight: "bold")
  show table: it => block(stroke: (top: 0.9pt, bottom: 0.9pt), it)
  show raw.where(block: true): set text(size: 6.6pt)
  show raw.where(block: true): set par(justify: false, leading: 0.4em)
  show raw.where(block: true): set block(inset: (y: 4pt), width: 100%)
  // Code en noir, sans coloration syntaxique (chaque ligne réécrite en texte simple)
  show raw: set text(fill: black)
  show raw.line: it => text(fill: black, it.text)
  show math.equation: set text(size: 9.6pt)

  // Bloc de titre sur toute la largeur de la page 1
  place(top, float: true, scope: "parent", clearance: 0.9em)[
    #v(0.5em)
    #align(center)[
      #set par(justify: false)
      #text(size: 21pt, weight: "bold", hyphenate: false, title)
      #if subtitle != none { v(-0.35em); text(size: 12.5pt, style: "italic", subtitle) }
    ]
    #v(0.1em)
    #align(center, text(size: 10.5pt,
      authors.join(", ") + if correspondance != none {
        footnote(numbering: "*", correspondance)
      }))
    #if correspondance != none { counter(footnote).update(0) }
  ]
  doc
}

// --- Encadrés utilisés dans le texte ------------------------------------------
// resume-sommaire() : résumé, mots-clés, codes JEL et sommaire cliquable, sur
// toute la largeur de la page 1. Le résumé est écrit dans rapport.qmd (il
// contient des chiffres calculés par R).
#let titre-encadre(t) = text(size: 9pt, weight: "bold", t)

#let sommaire-cliquable() = block(width: 100%, inset: (y: 6pt),
                                  stroke: (top: 0.5pt, bottom: 0.5pt))[
  #titre-encadre("Sommaire")
  #v(-0.15em)
  #set text(size: 8.2pt)
  #show outline.entry.where(level: 1): set text(weight: "bold")
  #context {
    // Deux colonnes : l'article (parties 1 à 7, limité à 10 pages) à gauche,
    // les références et les annexes (hors limite) à droite. La fin de l'article
    // est repérée par l'étiquette <fin-corps>, placée après la conclusion.
    let fin = query(<fin-corps>)
    let sous-titre(t) = text(size: 8pt, style: "italic", t)
    if fin.len() == 0 {
      columns(2, gutter: 1cm, outline(title: none, depth: 2, indent: 1.1em))
    } else {
      let p = fin.first().location().page()
      grid(columns: (1fr, 1fr), column-gutter: 1cm,
        [#sous-titre("Article (pages 1 à " + str(p) + ")")
         #outline(title: none, depth: 2, indent: 1.1em,
                  target: selector(heading).before(<fin-corps>))],
        [#sous-titre("Références et annexes")
         #outline(title: none, depth: 2, indent: 1.1em,
                  target: selector(heading).after(<fin-corps>))])
    }
  }
]

// encadre() : encadré à simple filet noir (résultats clés, « l'ARDL expliqué »),
// jamais coupé entre deux colonnes (son titre resterait seul en bas de colonne)
#let encadre(titre: none, body) = block(
  width: 100%, inset: (x: 8pt, y: 6pt), stroke: 0.5pt,
  breakable: false, above: 0.9em, below: 0.9em,
)[
  #if titre != none { titre-encadre(titre); v(-0.25em) }
  #set text(size: 9.2pt)
  #set par(spacing: 0.55em)
  #set list(indent: 0.2em, body-indent: 0.45em, spacing: 0.5em)
  #body
]

// resume() : le résumé, en retrait, entre deux filets
#let resume(body) = block(width: 100%, inset: (x: 1.2em, y: 6pt),
  stroke: (top: 0.5pt, bottom: 0.5pt))[
  #set text(size: 9pt)
  #set par(spacing: 0.5em)
  #body
]

// retour() : ligne « ↩ Retour au texte » sous le titre d'une annexe. Elle reste
// collée au début de l'annexe (sticky), pour que le titre ne finisse jamais seul
// en bas de page.
#let retour(body) = block(sticky: true, above: 0.4em, below: 0.9em,
  text(size: 8pt, body))

// note-tableau() : note sous un tableau (sources, lecture, tests)
#let note-tableau(body) = block(above: -0.4em, below: 0.9em,
  text(size: 7.8pt, body))
