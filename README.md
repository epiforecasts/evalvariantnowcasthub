# Collaborative estimation and evaluation of SARS-CoV-2 variant nowcasting in the United States

This repository contains the code to generate the results of analysing the SARS-CoV-2 variant nowcasts during the first "season" of the [U.S. SARS-CoV-2 Variant Nowcast Hub](https://github.com/reichlab/variant-nowcast-hub) (from October 9th, 2024 to June 4th, 2025). For up-to-date nowcasts and evaluation of nowcasts, please see the interactive [dashboard](https://reichlab.io/variant-nowcast-hub-dashboard/explore.html) associated with the Variant Nowcast Hub.
A pre-print describing the results of this work is available on [arXiv](https://arxiv.org/abs/2606.07129).

This README is organized into the following sections:

- [System requirements](#system-requirements)
- [Installation guide](#installation-guide)
- [Demo and instructions for use](#demo-and-instructions-for-use)
- [Project structure](#project-structure) describing the contents of this repository
- [Data sources](#data-sources) providing links and a description to external data sources used

## System requirements
**Hardware requirements**
Reproducing the analysis using the `evalvariantnowcasthub` analysis functions (which can be installed locally as an R package) requires a standard compute with enough RAM to support the operations of loading the nowcasts and scoring them. For optimal performance we recommend a computer with the following specs:
RAM: 16+ GB
CPU: 4+ cores, 3.3+ GHz/core

**OS Requirements**
The code has been tested on the following systems:
Mac OSX: Tahoe 26.7.3

It has not been tested on Linux or Windows, but it should be compatible with all operating systems.

**Software dependencies**

*R version*: R 4.6.2 (installed via Homebrew)

*Platform*: aarch64-apple-darwin25.6.0

*Running under*: macOS Tahoe 26.7.3

The exact versions of all R packages used to generate the results are recorded in [`renv.lock`](renv.lock).

## Installation guide
1. Clone the repo from `https://github.com/epiforecasts/evalvariantnowcasthub`
2. To install the exact package versions used in the analysis into a library isolated from your other projects, run the following from the project directory (this requires the [`renv`](https://rstudio.github.io/renv/) package):
   ```r
   renv::activate() # create a project-specific library and use it in this project
   renv::restore()  # install the package versions recorded in renv.lock into it
   ```
   Activating first matters: without it, `renv::restore()` installs into your default library and can replace packages used by other projects. Activation adds a `.Rprofile` and an `renv/` folder (both ignored by git) so that R sessions started in the project directory use the project library; run `renv::deactivate()` to undo this. Alternatively, run `devtools::load_all()` within the project directory and you will be prompted to install any missing dependencies into your default library, though package versions may then differ from those used in the analysis.

3. Install the analysis package itself into the project library. `renv.lock` records its dependencies but not the package, so `renv::restore()` does not install it:
   ```r
   install.packages(".", repos = NULL, type = "source")
   library(evalvariantnowcasthub)
   ```
   This installs only `evalvariantnowcasthub_0.0.0.1000`, without changing the dependency versions restored in step 2, and should take about 20 seconds. The pipeline does not need this step, because `_targets.R` sources the functions in `R/` directly, but it lets you load the package and its documentation outside the pipeline.

## Demo and instructions for use
To reproduce all results, simply run `targets::tar_make()` from the console in the project directory.
This will reproduce all figures (see [Project structure](#project-structure) for where they will be saved) and populate the `docs/supplement.qmd`.
All data is extracted from publicly available data sources (see [Data Sources](#data-sources) for more information) or provided in the repository.
The expected run-time to reproduce the full results is a 2-3 hours on a normal desktop computer.

## Project structure

| Folder or file | Purpose |
|---|---|
|[`_targets.R`](_targets.R) | The [targets](https://books.ropensci.org/targets/) pipeline used to generate the figures and results in this work. |
|[`targets`](targets) | The folder containing the files of targets lists grouped by their outputs. |
|[`input`](input) | Contains the configuration file to specify the evaluation runs plus a publicly available data source on the percent of ED visits due to COVID-19 in each U.S. jurisdiction. |
|[`output`](output) | Folder where all outputs will be saved. Figures are saved in the `figs` folder, with supplementary figures in the `figs/supp` folder. |
|[`R`](R) | Functions needed to generate targets. |
|[`docs`](docs) | Files needed to generate the supplement plus a rendered version of the latest Supplement. |


## Data sources

Most data used in this paper comes directly from the Hub data itself. The full-time series of variant data in the U.S. is accessed directly from [Nextstrain](https://nextstrain.org/), which curates data from the National Center for Biotechnology and Information (NCBI) [GenBank](https://www.ncbi.nlm.nih.gov/genbank/) database.

| Data type | Description | Link |
|---|---|---|
| Modeled clades | The clades modeled each week | https://raw.githubusercontent.com/reichlab/variant-nowcast-hub/refs/heads/main/auxiliary-data/modeled-clades/ |
| Energy and Brier scores | Energy and Brier scores for each model, nowcast date, target date, and location | https://raw.githubusercontent.com/reichlab/variant-nowcast-hub/refs/heads/main/auxiliary-data/scores/scores.tsv |
|50th and 90th interval coverage | The 50th and 90th interval coverage for each model, nowcast date, target date, location, and clade| https://github.com/reichlab/variant-nowcast-hub/raw/refs/heads/main/auxiliary-data/scores/coverage.parquet |
| Final variant data | The latest variant data using the latest reference tree | https://data.nextstrain.org/files/workflows/forecasts-ncov/open/nextstrain_clades/usa.tsv.gz |
| Data available as of the nowcast date | The data teams had available to them when nowcasts were solicited | https://github.com/reichlab/variant-nowcast-hub/tree/main/target-data/time-series |
| Evaluation data by nowcast date| The data used to evaluate nowcasts, containing the sequence counts 90 days after the nowcast date assigned the clade they would have been assigned on the nowcast date | https://github.com/reichlab/variant-nowcast-hub/tree/main/target-data/oracle-output |
| Model nowcasts | Teams' nowcasts, accessed via S3 bucket | Accessed via `hubData` R package `hubData::connect_hub("covid-variant-nowcast-hub", file_format = "parquet", skip_checks = TRUE)` |
| California data comparison | A comparison of the clade proportions and amount of sequencing between California COVID-Net and the GenBank data | https://github.com/epiforecasts/evalvariantnowcasthub/tree/main/output/data |

For more details on the data stored on the Hub and the outputs solicited from teams for submission to the Hub, please see the [Variant Nowcast Hub guidelines](https://github.com/reichlab/variant-nowcast-hub/blob/main/README.md).
