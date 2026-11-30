---
title: Multi-omics analysis of lung adenocarcinoma
date: 2026-06-24
summary: Integrating tissue, plasma, proteomic, phosphoproteomic, and clinical data from a deeply characterized lung adenocarcinoma cohort.
tags:
  - Proteomics
  - Phosphoproteomics
  - Multi-omics
  - Cancer research
image:
  caption: Conceptual overview of stratifying lung adenocarcinoma growth patterns through integrated molecular analysis.
  focal_point: Center
  preview_only: false
---

I lead the computational analysis of a deeply characterized lung adenocarcinoma cohort
comprising tumour, patient-matched adjacent tumour-free tissue, and plasma specimens.

The project asks how molecular measurements collected across complementary sample types
can be analysed together without losing the biological and clinical context of each
measurement. Because the study is ongoing, this page focuses on the analytical strategy
and the computational techniques rather than unpublished findings.

After the 2026 DZL Annual Meeting in Wiesbaden, I was inspired to explain more of the
analytical thinking behind this ongoing work. This case study therefore shares the
strategy and techniques without disclosing unpublished results.

## Building comparable molecular profiles

My work starts with systematic quality assessment of quantitative proteomic and
phosphoproteomic data. This includes examining sample relationships, measurement depth,
missingness, technical variation, and potential batch effects before selecting appropriate
normalization and filtering strategies. The aim is to create analysis-ready datasets while
retaining a transparent record of every processing decision.

Tumour and patient-matched adjacent tissue provide a tissue-level view, while plasma adds
a complementary circulating compartment. I analyse each source in its own context before
evaluating patterns that can be compared or integrated across compartments.

## Proteomic and phosphoproteomic analysis

The analytical workflow combines several complementary perspectives:

- differential-abundance analysis to identify robust molecular changes;
- pathway and gene-set enrichment to move from individual proteins to biological processes;
- kinase-activity inference and phosphosite-centred analysis to examine signalling activity;
- correlation and network approaches to identify coordinated molecular programmes; and
- sensitivity analyses to test how modelling and preprocessing decisions affect conclusions.

Where appropriate, statistical models incorporate relevant clinical variables and the
paired structure of the study. Results are interpreted jointly with experimental and
clinical collaborators rather than as isolated computational outputs.

## Multi-omics and clinical integration

Integration is performed progressively instead of forcing every data layer into a single
model at the outset. I first establish the structure and reliability of each layer, then
compare patient-level patterns across proteomic, phosphoproteomic, plasma, and clinical
measurements. This supports the exploration of molecular subgroups, signalling states,
and relationships with clinically meaningful tumour characteristics while keeping the
analysis interpretable.

## Reproducibility and collaboration

The project is implemented through reusable, version-controlled R workflows. Modular
steps cover data validation, preprocessing, statistical analysis, visualization, pathway
interpretation, and report generation. Parameterized outputs make it possible to review
results with collaborators, trace figures back to their inputs, and rerun the analysis as
the study evolves.

This project is carried out in close collaboration with clinical and experimental teams
at the German Cancer Research Center and Thoraxklinik Heidelberg.
