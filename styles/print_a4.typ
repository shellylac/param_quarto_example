// A4 body area: 184 × 271 mm at 13 mm margins. These panels have explicit
// figure heights and stay well within the body area; steering.R checks PDFs.
#let navy = rgb("#18354D")
#let teal = rgb("#00746F")
#let slate = rgb("#EAF1F7")
#let sage = rgb("#E6F2EB")
#let sand = rgb("#FAF0DE")
#let line = rgb("#BDCEDA")
#let grey = rgb("#586B77")

#show link: set text(fill: blue)
#show link: underline

#set page(footer: context {
  set text(size: 8pt, fill: navy)
  grid(columns: (1fr, auto),
    [Queensland Health reporting demonstration · Synthetic data],
    [#counter(page).display("1") / 4],
  )
})

#let qh-heading(label, size: 18pt) = block(above: 0pt, below: 2mm)[
  #text(size: size, fill: navy, weight: "bold", label)
]

#let small-copy(body) = block(width: 100%, above: 0pt, below: 0pt)[
  #set par(justify: false, leading: .42em)
  #text(size: 8.8pt, fill: navy, body)
]

#let cover-page(hhs, date, description) = {
  block(fill: navy, inset: 12mm, radius: 3mm, width: 100%)[
    #set text(fill: white)
    #set par(justify: false, leading: .7em)
    #text(size: 11pt, weight: "bold")[QUEENSLAND HEALTH · REPORTING DEMONSTRATION]
    #v(4mm)
    #box(fill: rgb("#FFE0A3"), inset: 2mm, radius: 1mm)[
      #text(fill: navy, size: 9pt, weight: "bold")[SYNTHETIC DATA · NOT FOR DECISION-MAKING]
    ]
    #v(14mm)
    #text(size: 32pt, weight: "bold")[Health & Wellbeing Profile]
    #v(4mm)
    #text(size: 21pt, weight: "semibold")[#hhs Hospital and Health Service]
    #v(14mm)
    #text(size: 12pt, weight: "bold", date)
    #v(3mm)
    #text(size: 10pt)[Prepared by: Public Health Intelligence Branch, Queensland Health\
      (demonstration attribution; not an official publication)]
  ]
  v(8mm)
  qh-heading("How to read this profile")
  block(width: 100%, below: 6mm)[#set par(justify: false); #description]
  block(width: 100%, fill: slate, radius: 2mm, inset: 5mm)[
    #text(weight: "bold")[Branch enquiries]\
    Route enquiries through #link("https://www.health.qld.gov.au/contact-us")[Queensland Health’s public contact page].
    No branch mailbox is implied by this demonstration.
  ]
  v(5mm)
  small-copy([This report was generated using AI under general human direction. At the time of generation, the contents have not been comprehensively reviewed by a human analyst.])
}

#let narrative(body) = block(width: 100%, above: 0pt, below: 2mm,
  fill: white, radius: 1mm, inset: (x: 2.5mm, y: 1.6mm), stroke: (left: 1.2pt + teal),
  small-copy(body),
)

#let kpi-card(item) = block(width: 100%, inset: (left: 2.7mm, right: 2.7mm, top: 1.5mm, bottom: 2.5mm),
  fill: white, radius: 1mm, stroke: .4pt + line)[
    #set par(leading: .3em)
    #text(size: 13pt, weight: "bold", fill: teal, item.at(1))\
    #text(size: 8pt, fill: navy, item.at(0)) #text(size: 7pt, fill: grey)[#box[(#item.at(2))]]\
    #text(size: 7pt, fill: grey)[Queensland: #item.at(3)]
  ]

#let chart-card(item, h) = block(width: 100%, inset: (x: 1.4mm, y: 1.25mm),
  fill: white, radius: 1mm, stroke: .4pt + line)[
  #text(size: 8.3pt, weight: "bold", fill: navy, item.at(0))
  #v(.6mm)
  #align(center, image(item.at(1), width: 100%, height: h, fit: "contain", alt: item.at(2)))
]

#let chart-pair(left, right, h) = grid(
  columns: (1.36fr, 1fr), column-gutter: 2.5mm,
  chart-card(left, h), chart-card(right, h),
)

#let acute-page(year, kpis, hosp, pph, plots) = {
  qh-heading("Acute care and hospitalisations")
  block(width: 100%, fill: slate, inset: 4mm, radius: 2mm)[
    #set par(justify: false)
    #qh-heading([Resident profile and activity · #year], size: 11pt)
    #grid(columns: (1fr, 1fr, 1fr), gutter: 2mm, ..kpis.map(kpi-card))
    #v(2.3mm)
    #qh-heading("All-cause hospitalisations", size: 11pt)
    #narrative(hosp)
    #chart-pair(plots.at(0), plots.at(1), 35mm)
    #v(1.5mm)
    #chart-pair(plots.at(2), plots.at(3), 40mm)
    #v(2.5mm)
    #qh-heading("Potentially preventable hospitalisations", size: 11pt)
    #narrative(pph)
    #chart-pair(plots.at(4), plots.at(5), 34mm)
  ]
}

#let focus-section(item, shade) = context {
  let section = block(width: 100%, fill: shade, inset: 4mm, radius: 2mm)[
    #set par(justify: false)
    #qh-heading(item.at(0), size: 13pt)
    #narrative(text(weight: "bold", item.at(1)))
    #small-copy(item.at(2))
    #v(2mm)
    #chart-pair(item.at(4), item.at(5), 43mm)
    #v(2mm)
    #small-copy(item.at(3))
    #v(2mm)
    #grid(columns: (1fr, 1fr, 1fr), gutter: 2mm, ..item.at(6).map(kpi-card))
  ]
  // Reserve room for the shared page heading, gap and footnote.
  assert(measure(section, width: 184mm).height <= 122mm,
    message: "Best Buys section exceeds its half-A4 layout budget: " + item.at(0))
  section
}

#let focus-page(items) = {
  qh-heading("Best Buys focus areas")
  focus-section(items.at(0), sage)
  v(3mm)
  focus-section(items.at(1), sand)
  v(2mm)
  small-copy([Equity charts: the dashed line is the overall HHS estimate. Only simulated groups with data are shown.])
}
