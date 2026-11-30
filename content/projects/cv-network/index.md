---
title: Interactive CV network
date: 2023-02-15
summary: A reproducible tutorial for turning dated CV entries into an interactive network.
tags:
  - Data visualization
  - R
  - Network analysis
---

Do you want to make your CV **shine**? This project turns the dated entries of a standard
CV into an interactive network. Each node represents an entry, while the links encode
career progression and the relationship between research stages and their outputs.

The project separates CV content from presentation by storing each entry as structured
data. The same source can then support a PDF, an HTML CV, or a visualization such as this
one.

<iframe class="career-network-frame" src="/network/" title="Interactive CV network for Albert Fradera Sola"></iframe>

<div class="network-page-link"><a href="/network/" target="_blank" rel="noopener">Open the interactive network full screen</a></div>

## Starting from CV entries

The starting point is a table in which each row is a CV entry and the columns describe
its section, title, start year, and end year. Entries without dates, such as general skills,
are excluded because they cannot contribute to the temporal network.

```r
network_entries <- cv_entries |>
  dplyr::filter(!is.na(start) | !is.na(end)) |>
  dplyr::mutate(
    start = dplyr::coalesce(start, end),
    end = dplyr::coalesce(end, start),
    id = dplyr::row_number()
  )
```

## Connecting entries through time

The original implementation expanded every entry into the years during which it was active
and connected all entries sharing a year. The current website keeps this reproducible dating
logic but makes each edge more specific:

- Education and experience entries form separate successive paths with solid links.
- Education and experience connect with dashed links wherever their dates overlap.
- Papers connect with dashed links to the education or experience stages that overlap their publication year.
- Each Shiny application connects only to its associated paper.

```r
edges <- network_entries |>
  dplyr::select(id, start, end) |>
  purrr::pmap_dfr(function(id, start, end) {
    dplyr::tibble(year = seq.int(start, end), id = id)
  }) |>
  dplyr::group_by(year) |>
  tidyr::nest(ids_for_year = c(id))
```

The browser version generates these relationships directly from the dated entries and passes
the resulting nodes and edges to a D3 force simulation.

## Colour and interaction

Colour identifies the four layers of the current extended CV: education, experience,
papers, and Shiny applications. Solid and dashed lines distinguish career progression from
research-output relationships. Titles remain out of the way until a node is hovered, leaving
the network structure visible while still allowing every entry to be inspected.

The network can be dragged and zoomed, and its layout is allowed to emerge from the data
rather than being manually arranged. Updating the dated entries automatically changes both
the connections and the final shape.

[View the source data and CV code](https://github.com/AFraderaSola/CV).
