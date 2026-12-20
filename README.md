# tidyhwsd

<img src="man/figures/logo.png" align="right" width="140" alt="tidyhwsd logo" />

**用 R 按经纬度提取 HWSD 2.0 土壤属性。** 下方示例在同一位置查询砂粒含量和水浸提 pH。用 `hwsd_extract()` 获取主要土壤组分的属性，用 `hwsd_compose()` 按组分占比加权。两种结果的含义不同，报告时请注明方法。

**Extract soil properties from the Harmonized World Soil Database (HWSD) v2.0 in R.** Compare dominant-component values with share-weighted estimates at the same coordinates. The example uses `SAND` and `PH_WATER` for the D1 layer.

[文档与教程 / Documentation](https://rimagination.github.io/tidyhwsd)

## Installation

```r
install.packages("remotes")
remotes::install_github("Rimagination/tidyhwsd")
```

## Minimal example

```r
library(tidyhwsd)

# Download the HWSD index grid once
hwsd_download(ws_path = "D:/data/HWSD2", verbose = TRUE)

# Dominant-component values (default)
pt <- hwsd_extract(
  coords = c(110, 40),
  param = c("SAND", "PH_WATER"),
  layer = "D1",
  ws_path = "D:/data/HWSD2"
)

# Share-weighted synthesis (use hwsd_compose)
props <- hwsd_props()
pt_syn <- hwsd_compose(
  coords = c(110, 40),
  param = c("SAND", "PH_WATER"),
  layer = "D1",
  ws_path = "D:/data/HWSD2",
  props = props
)
```

## Notes

- More tutorials and documentation: https://rimagination.github.io/tidyhwsd
- Set `WS_PATH` in `~/.Renviron` to avoid passing `ws_path` every time.
- If downloads are slow, manually download and extract the grid zip so `HWSD2.bil` exists:
  https://s3.eu-west-1.amazonaws.com/data.gaezdev.aws.fao.org/HWSD/HWSD2_RASTER.zip
