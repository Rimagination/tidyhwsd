<p align="center">
  <img src="man/figures/logo.png" alt="tidyhwsd" width="112">
</p>

<div align="center">

# tidyhwsd

[简体中文](./README.zh-CN.md) · **English**

**Extract soil properties from the Harmonized World Soil Database (HWSD) v2.0 in R.** Query a point or region and compare the dominant soil component with estimates weighted by component share.

[Documentation and tutorials](https://rimagination.github.io/tidyhwsd) · [Point example](#minimal-example)

</div>

## Installation

Use R 4.2 or later. Start by checking the property table without downloading the global grid.

```r
install.packages("remotes")
remotes::install_github("Rimagination/tidyhwsd")
library(tidyhwsd)

props <- hwsd_props()
props[props$property %in% c("SAND", "PH_WATER"), ]
```

Look for `SAND` (sand content by weight, in percent) and `PH_WATER` (pH in water). Check the descriptions, aggregation rules (`agg`) and rounding precision (`precision`).

## Minimal example

The first spatial query needs the HWSD index grid. This example downloads it to `HWSD2` in your home directory. An existing `WS_PATH` environment variable takes precedence.

```r
ws <- hwsd_download(ws_path = file.path(path.expand("~"), "HWSD2"),
                    verbose = TRUE)
pt <- hwsd_extract(
  coords = c(110, 40),
  param = c("SAND", "PH_WATER"),
  layer = "D1", ws_path = ws
)
pt
```

Coordinates are longitude first, then latitude. Here `hwsd_extract()` returns dominant-component values at 110° E, 40° N for layer `D1`.

### Compare share-weighted values

Keep the point, layer and variables fixed. Use `hwsd_compose()` to combine components according to the rules in `props`.

```r
pt_syn <- hwsd_compose(
  coords = c(110, 40),
  param = c("SAND", "PH_WATER"),
  layer = "D1", ws_path = ws, props = props
)
pt_syn
```

Report which method you used. Even if `pt` and `pt_syn` have identical values, they represent different sets of components. To customize aggregation, edit `props$agg` and record the changes for reproducibility.

## Inputs and outputs

- Point queries take a longitude–latitude vector, a two-column matrix or a data frame with `lon` and `lat` columns. Choose `output = "wide"` or `"long"`.
- Use `bbox = c(lon_min, lat_min, lon_max, lat_max)` for a raster. Select one layer (`D1` through `D7`) per bounding box. Use `internal = FALSE` and `path` to write the raster to disk.

<a id="notes"></a>

## Grid cache and downloads

Set `WS_PATH` in `~/.Renviron` to reuse a grid across sessions. For a slow connection, download the [FAO grid archive](https://s3.eu-west-1.amazonaws.com/data.gaezdev.aws.fao.org/HWSD/HWSD2_RASTER.zip) manually and extract `HWSD2.bil` and its companion files into the workspace directory.

[Report an issue](https://github.com/Rimagination/tidyhwsd/issues) · [AGPL-3 license](LICENSE)

## About the author

<p align="center">
  <a href="https://raw.githubusercontent.com/Rimagination/easygee/main/assets/readme/author-card.webp"><img src="https://raw.githubusercontent.com/Rimagination/easygee/main/assets/readme/author-card.webp" width="800" alt="Contact card for 川柏同学 with GitHub handle Rimagination and a WeChat QR code. Open the full-size image."></a>
</p>

## Star History

<p align="center">
  <a href="https://www.star-history.com/?repos=Rimagination%2Ftidyhwsd&amp;type=date&amp;legend=top-left">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="https://api.star-history.com/svg?repos=Rimagination%2Ftidyhwsd&amp;type=date&amp;legend=top-left&amp;theme=dark">
      <img src="https://api.star-history.com/svg?repos=Rimagination%2Ftidyhwsd&amp;type=date&amp;legend=top-left&amp;theme=light" width="720" alt="GitHub star history for Rimagination/tidyhwsd">
    </picture>
  </a>
</p>

[Open the interactive Star History chart](https://www.star-history.com/?repos=Rimagination%2Ftidyhwsd&type=date&legend=top-left)
