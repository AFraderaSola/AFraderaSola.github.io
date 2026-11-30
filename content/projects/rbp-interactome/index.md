---
title: Network-based assignment of RNA-binding protein function
date: 2023-04-18
summary: Quantitative proteomics and network biology reveal protein-protein and RNA-dependent interaction patterns across 40 yeast RNA-binding proteins.
tags:
  - Proteomics
  - Network biology
  - R Shiny
---

RNA-binding proteins operate within dynamic ribonucleoprotein complexes that influence
the processing, localization, translation, and decay of RNA. Although the number of known
RNA-binding proteins has expanded considerably, many still lack a clear functional
assignment. My PhD work addressed this gap by combining quantitative proteomics with
network-based analysis and interactive data exploration.

## Building the interaction resource

The study systematically characterized 40 *Saccharomyces cerevisiae* RNA-binding proteins
associated with the mRNA life cycle. Protein immunoprecipitation and label-free quantitative
mass spectrometry were used to distinguish conventional protein-protein interactions from
interactions whose detection depended on RNA.

The computational workflow transformed the quantitative measurements into comparable
interaction profiles, applied quality control and statistical filtering, and retained the
distinction between protein-protein and RNA-dependent evidence. This produced a structured
resource in which each bait protein could be examined individually or compared with the
larger interaction landscape.

## From interaction lists to functional networks

Individual interaction lists are difficult to interpret in isolation. I therefore represented
the results as networks and integrated domain, molecular-function, biological-process, and
pathway enrichment. The analysis revealed a strong representation of RNA-associated
functions among enriched interactors and highlighted proteins that repeatedly appeared
within coherent functional neighbourhoods.

This network-level view supported two complementary aims: identifying putative new members
of established RNA-associated pathways and proposing potential functions for incompletely
characterized RNA-binding proteins. The emphasis was not simply on producing a larger
interactome, but on converting quantitative interaction evidence into testable biological
hypotheses.

## Turning the analysis into an accessible resource

To make the dataset useful beyond the publication, I developed the RBP Interaction Network
Explorer (RINE), an interactive Shiny application. Researchers can select a protein, compare
protein-protein and RNA-dependent interactions, inspect network neighbourhoods, and explore
the functional annotations supporting the interpretation.

The dashboard separates the analytical workflow from the exploration layer: the underlying
data are processed reproducibly, while the interface exposes the resulting networks without
requiring visitors to run the analysis themselves. This combination of proteomics, network
biology, and interactive communication became a recurring pattern in my later projects.

[Open RINE](https://butterlab.imb-mainz.de/RINE/),
[view the source code](https://github.com/AFraderaSola/Scerevisiae_RBPs_Interactome),
or [read the publication](https://doi.org/10.1093/nar/gkad245).
