# pipeline

`pipeline` is a helper R package providing a generic, structured interface for organising and executing statistical analysis workflows.

## Role in the compendium

Used by [`PipelineAnalysisACS`](https://github.com/SATVILab/PipelineAnalysisACS) and both branches of [`AnalysisACSCyTOFTCells`](https://github.com/SATVILab/AnalysisACSCyTOFTCells) (`primary` and `flowsom`) as part of the [`CompACSCyTOFTCells`](https://github.com/SATVILab/CompACSCyTOFTCells) research compendium.

## Installation

```r
# install.packages("remotes")
remotes::install_github("SATVILab/pipeline")
```

Within the compendium, this package is installed automatically via `renv::restore()` (or pre-installed in the shared container).
