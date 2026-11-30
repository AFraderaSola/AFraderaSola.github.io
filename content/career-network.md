---
title: Career Network
summary: An interactive view connecting Shiny applications, experience, education, and papers through time.
date: 2026-11-29
type: landing

sections:
  - block: markdown
    id: network
    content:
      title: A career in connected data
      subtitle: The CV network, updated with the current record and colours
      text: |-
        Each dated CV entry becomes a node. Education and experience are connected
        successively with solid lines and linked to one another where their dates overlap.
        Papers connect to overlapping education or experience stages with dashed lines,
        and every Shiny app connects to its associated paper and research role.

        Hover over a node to reveal its entry, drag nodes to reshape the graph, and scroll
        to zoom. The structure is produced by D3's force simulation rather than by a manual
        timeline or a fixed visual arrangement.

        <iframe class="career-network-frame" src="/network/" title="Interactive career network for Albert Fradera Sola"></iframe>

        <span class="network-fallback">Read the <a href="/projects/cv-network/">network tutorial and case study</a>, or <a href="/network/" target="_blank" rel="noopener">open the network full screen</a>.</span>
    design:
      columns: '1'
---
