# diseasemapping

Source for the R packages in the diseasemapping project. History through SVN revision 3593 comes from [R-Forge](https://r-forge.r-project.org/projects/diseasemapping/).

## Packages

- `pkg/diseasemapping` — diseasemapping
- `pkg/geostatsp` — geostatsp
- `pkg/mapmiscTerra` — mapmisc

Other package trees under `pkg/` (`Pmisc`, `PmiscSpatial`, `gcensus`, `gmrf`, `gpuRandom`, `pandemic`, `clRNG`) stay in this repository.

## Install

From CRAN:

```r
install.packages(c("diseasemapping", "geostatsp", "mapmisc"))
```

Development versions:

```r
install.packages(
  c("diseasemapping", "geostatsp", "mapmisc"),
  repos = c("https://eborgnine.r-universe.dev", "https://cloud.r-project.org")
)
```

Vignette pages: <https://eborgnine.github.io/diseasemapping/>

Issues: <https://github.com/eborgnine/diseasemapping/issues>
