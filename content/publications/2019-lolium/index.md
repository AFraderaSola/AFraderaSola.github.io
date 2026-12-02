---
abstract: Perennial ryegrass (Lolium perenne) is a forage and amenity grass species widely cultivated in temperate regions worldwide. As such, perennial ryegrass populations are exposed to a range of environmental conditions and stresses on a seasonal basis and from year to year. One source of potential stress is limitation on water availability. The ability of these perennial grasses to be able to withstand and recover after periods of water limitation or drought can be a key component of grassland performance. Thus, we were interested in looking at changes in patterns of gene expression associated with increasing water stress. Clones of a single genotype of perennial ryegrass were grown under non-flowering growth room conditions in vermiculite supplemented with nutrient solution. Leaf and root tissue was sampled at 4 times in quadruplicate relating to estimated water contents of 35%, 15%, 5% and 1%. RNA was extracted and RNAseq used to generate transcriptome profiles at each sampling point. Transcriptomes were assembled using the published reference genome sequence and differential gene expression analysed using 3 different programmes, DESeq2, edgeR and limma (with the voom transformation), individually and in combination, deriving Early, Middle and Late stage comparisons. Identified differentially expressed genes were then associated with enriched GO terms using BLAST2GO. For the leaf, up-regulated differentially expressed genes were strongly associated with GO terms only during the Early stage and the majority of GO terms were associated with only down-regulated genes at the Middle or Late stages. For the roots, few differentially expressed genes were identified at either Early or Middle stages. Only one replicate at 1% estimated water content produced high quality data for the root, however, this indicated a high level of differential expression. Again the majority of enriched GO terms were associated with down-regulated genes. The performance of the different analysis programmes and the annotations associated with identified differentially expressed genes is discussed.
# author_notes:
# - Equal contribution
# - Equal contribution
authors:
- me
- Ann Thomas
- Dagmara Gasior
- John Harper
- Matthew Hegarty
- Ian Armstead
- Narcis Fernandez-Fuentes
date: "2019-07-30T00:00:00Z"
hugoblox:
  ids:
    doi: 10.1371/journal.pone.0220518
featured: true
image:
  caption: 'The ryegrass Lolium Perenne'
  focal_point: ""
  preview_only: false
projects:
- Lolium
publication:
  name: PLOS ONE
publication_types:
- article-journal
peer_reviewed: true
open_access: true
publishDate: "2019-07-30T00:00:00Z"
# slides: example
summary: A jury vote style scoring function to assess differential gene expression in RNA-Seq data is applied to root and leaf Lolium perenne tissues under different water stress conditions. 
tags:
- Transcriptomics
- Differential expression
- Plant biology
title: Differential gene expression and gene ontologies associated with increasing water-stress in leaf and root transcriptomes of perennial ryegrass (Lolium perenne)
---

## My contribution

As first author, I led the comparative RNA-seq analysis of leaf and root responses across
progressive water-stress conditions. I evaluated results from DESeq2, edgeR, and limma-voom
and applied a consensus scoring strategy to identify robust differential-expression
patterns rather than relying on a single method.

I integrated the differential-expression results with gene-ontology enrichment, compared
stage- and tissue-specific responses, prepared the visualizations, and contributed to the
interpretation and writing of the study. The related [method-evaluation case study](/projects/rnaseq-scoring/)
describes the reasoning behind the comparative scoring framework.

