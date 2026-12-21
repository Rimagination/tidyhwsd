<p align="center">
  <img src="man/figures/logo.png" alt="tidyhwsd" width="112">
</p>

<div align="center">

# tidyhwsd

**简体中文** · [English](./README.md)

**在 R 中按经纬度或范围提取 HWSD 2.0 土壤属性。** 用同一个采样点，对照主要土壤组分的属性和按各组分占比加权的结果。

[文档与教程](https://rimagination.github.io/tidyhwsd) · [提取示例](#提取一个点的土壤属性)

</div>

## 快速开始

需要 R 4.2 或更新版本。先查属性表，无需下载全球栅格。

```r
install.packages("remotes")
remotes::install_github("Rimagination/tidyhwsd")
library(tidyhwsd)

props <- hwsd_props()
props[props$property %in% c("SAND", "PH_WATER"), ]
```

结果中可核对 `SAND`（砂粒质量百分比）和 `PH_WATER`（水浸提 pH）的字段说明、聚合规则 `agg` 和舍入精度 `precision`。

## 提取一个点的土壤属性

第一次需要联网下载 HWSD 索引栅格。示例保存在用户主目录的 `HWSD2` 下，已有 `WS_PATH` 环境变量时优先使用该目录。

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

`coords` 按经度、纬度传入。这里查询东经 110°、北纬 40° 的 `D1` 层。`hwsd_extract()` 返回主要组分的属性。

### 比较加权结果

沿用同一位置、层次和变量，用 `hwsd_compose()` 按 `props` 中每个变量的规则综合不同组分。

```r
pt_syn <- hwsd_compose(
  coords = c(110, 40),
  param = c("SAND", "PH_WATER"),
  layer = "D1", ws_path = ws, props = props
)
pt_syn
```

比较 `pt` 和 `pt_syn` 时应记录提取方法。两者即使数值相同，代表的组分范围也不同。可修改 `props$agg` 调整聚合规则，保留修改记录以便复现。

## 输入与输出

- 点查询支持经纬度向量、两列矩阵或带 `lon` 和 `lat` 的数据框。`output` 可选 `"wide"` 或 `"long"`。
- 区域查询用 `bbox = c(lon_min, lat_min, lon_max, lat_max)`，返回栅格。每次只选一个土层（`D1` 到 `D7`）。用 `internal = FALSE` 和 `path` 指定落盘位置。

## 缓存与下载

在 `~/.Renviron` 中设置 `WS_PATH` 可跨会话复用索引。下载缓慢时，手动解压 [FAO 索引栅格](https://s3.eu-west-1.amazonaws.com/data.gaezdev.aws.fao.org/HWSD/HWSD2_RASTER.zip)，确保工作目录中有 `HWSD2.bil` 及配套文件。

[报告问题](https://github.com/Rimagination/tidyhwsd/issues) · [AGPL-3 许可证](LICENSE)

## 作者名片

<p align="center">
  <a href="https://raw.githubusercontent.com/Rimagination/easygee/main/assets/readme/author-card.webp"><img src="https://raw.githubusercontent.com/Rimagination/easygee/main/assets/readme/author-card.webp" width="800" alt="川柏同学的名片，含 GitHub 账号 Rimagination 和微信二维码。点击查看原图。"></a>
</p>

## Star History

<p align="center">
  <a href="https://www.star-history.com/?repos=Rimagination%2Ftidyhwsd&amp;type=date&amp;legend=top-left">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="https://api.star-history.com/svg?repos=Rimagination%2Ftidyhwsd&amp;type=date&amp;legend=top-left&amp;theme=dark">
      <img src="https://api.star-history.com/svg?repos=Rimagination%2Ftidyhwsd&amp;type=date&amp;legend=top-left&amp;theme=light" width="720" alt="GitHub Star 变化曲线 · Rimagination/tidyhwsd">
    </picture>
  </a>
</p>

[查看交互版 Star History](https://www.star-history.com/?repos=Rimagination%2Ftidyhwsd&type=date&legend=top-left)
