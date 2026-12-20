# Cell-free DNA enables snake species identification and reveals venom-induced immune signatures

This repository contains the analysis code for the study:

**Cell-free DNA enables snake species identification and reveals venom-induced immune signatures**

Snakebite envenoming is a major global health problem, and species-specific antivenom selection depends on early identification of the causative snake. However, direct identification is often unavailable and clinical syndromes overlap across species. This project explores whether plasma cell-free DNA (cfDNA) chromatin accessibility profiles can capture venom-associated host responses and enable non-invasive classification of snake species.

## Overview

The workflow includes:

- Whole-genome cfDNA sequencing data preprocessing
- Construction of gene-level chromatin accessibility features:
  - NDR: normalized coverage over the 200-bp nucleosome-depleted region centered on transcription start sites
  - TSS2K: normalized coverage over the 2-kb TSS-centered region
- Differential chromatin accessibility analysis
- CIBERSORT-based immune cell deconvolution
- Multilayer perceptron (MLP) classification of healthy controls and major snake species
- SHAP-based model interpretation and candidate gene identification
- External validation using clinical hematological indicators and gene-level NDR/TSS2K signals
- Prediction of snakebite cases with unknown causative species

## Cohort

The study profiled 297 plasma samples by whole-genome cfDNA sequencing:

- 150 healthy controls
- 147 snakebite patients:
  - 79 with clinically confirmed causative species
  - 68 with unknown causative species

Confirmed species included *Naja atra*, *Deinagkistrodon acutus*, *Protobothrops mucrosquamatus*, *Bungarus multicinctus*, and *Trimeresurus stejnegeri*.

## Main model results

Test-set one-vs-rest AUCs of the final NDR/TSS2K + MLP classifier:

- *Deinagkistrodon acutus*: 0.939
- *Protobothrops mucrosquamatus*: 0.838
- *Naja atra*: 0.904

Among 68 unknown snakebite cases, the model provisionally assigned:

- *Deinagkistrodon acutus*: 33
- *Naja atra*: 33
- *Protobothrops mucrosquamatus*: 2

## Note

Patient-level clinical data, raw sequencing data, and identifiable metadata are not included in this repository.
