---
title: RNA-seq differential-expression scoring framework
date: 2019-07-30
summary: A jury-vote scoring framework for comparing DESeq2, edgeR, limma-voom, and baySeq across drought-stress RNA-seq data.
tags:
  - Transcriptomics
  - RNA-seq
  - Statistical analysis
---

Different RNA-seq differential-expression methods can produce meaningfully different gene
lists from the same experiment. For my MSc research, I developed a unified scoring framework
to compare results across DESeq2, edgeR, limma-voom, and baySeq and to prioritize signals
supported by multiple analytical approaches.

## A biological and statistical test case

The framework was developed using root and leaf transcriptomes from perennial ryegrass
(*Lolium perenne*) exposed to progressively increasing water stress. Samples represented
several stages of decreasing water availability, allowing the analysis to distinguish early,
intermediate, and late transcriptional responses in two biologically different tissues.

The project required more than running several packages in parallel. Each method has its own
statistical assumptions, normalization behaviour, and significance estimates. I therefore
standardized gene identifiers, contrasts, filtering rules, and output structures before
comparing the results.

## Combining evidence across methods

Rather than treating one package as the definitive answer, the jury-vote approach summarized
how consistently each gene was identified across methods. Agreement increased confidence in
a differential-expression signal, while method-specific results remained visible for review
instead of being discarded automatically.

This provided a practical way to separate robust shared signals from calls that depended
strongly on a particular model. The resulting scores supported transparent prioritization for
downstream interpretation and made disagreements among analytical methods explicit.

## Connecting genes to biological responses

Prioritized differentially expressed genes were linked to functional annotations and enriched
Gene Ontology terms. Comparing roots and leaves across stress stages showed that the tissues
did not respond identically: the timing, direction, and functional composition of the
transcriptional response varied as water availability declined.

The framework was subsequently applied to a broader comparison spanning several related
grass and fescue genotypes. That extension helped distinguish conserved functional responses
from genotype-specific expression patterns and demonstrated that the scoring strategy could
be reused beyond the original dataset.

## What this project established

This work was an early foundation for my approach to reproducible bioinformatics: harmonize
outputs before comparison, preserve uncertainty and disagreement, and build summaries that
remain traceable to the underlying results. Those principles now inform my proteomic and
multi-omic workflows as well as my transcriptomic analyses.

[Read the original publication](https://doi.org/10.1371/journal.pone.0220518) or
[read the multi-genotype extension](https://doi.org/10.1371/journal.pone.0249636).
