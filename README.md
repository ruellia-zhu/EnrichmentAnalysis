# EnrichmentAnalysis Shiny App

R Shiny application for GO/KEGG enrichment analysis and publication-style visualization, with support for custom OrgDb annotation packages commonly used in non-model species projects.

## Gallery

| Category bar | Enrichment circos |
| --- | --- |
| ![Category bar](docs/gallery/category_bar.png) | ![Enrichment circos](docs/gallery/enrichment_circos.png) |

| Difference bubble | Built-in palettes |
| --- | --- |
| ![Difference bubble](docs/gallery/difference_bubble.png) | ![Palettes](docs/gallery/palettes.png) |

## Features

- GO and KEGG enrichment analysis from uploaded or pasted gene IDs.
- Dataset configuration through a local `dataset.config` file.
- Basic visualization: classic dot plot and bar plot.
- Enhanced visualization: GO/KEGG category bar plots, enrichment circos plots, and differential enrichment bubble plots.
- Optional up/down group mapping for grouped plots.
- Combined threshold and Top N filtering.
- Term/pathway label modes: ID, name, or ID + name.
- Searchable term/pathway inclusion control for hiding unwanted results.
- Multiple Nature-style palettes plus a reference-style palette.
- PDF, PNG, and SVG export with progress feedback during rendering.

## Installation

1. Install R and the required R packages.
2. Copy `dataset.config.example` to `dataset.config`.
3. Edit `dataset.config` so it points to your installed OrgDb package.
4. Launch the app from R or RStudio.

```bash
cp dataset.config.example dataset.config
```

```r
install.packages(c(
  "shiny", "shinydashboard", "shinyWidgets", "DT", "plotly",
  "ggplot2", "dplyr", "readr", "readxl", "stringr", "jsonlite",
  "RColorBrewer", "colourpicker", "circlize", "gtable", "patchwork"
))

if (!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager")
}
BiocManager::install(c("GO.db", "AnnotationDbi", "clusterProfiler", "enrichplot"))
```

Run:

```r
shiny::runApp(".")
```

## Dataset Configuration

This repository includes `dataset.config.example` as a public template. Keep your real `dataset.config` local, especially when it contains unpublished species names, reference versions, package names, or project metadata.

Example:

```ini
[Example_species]
package_name=org.Example.eg.db
display_name=Example species, reference: ExampleRef; annotation: 1.0
```

The OrgDb package should provide gene-to-GO annotation. For KEGG enrichment, the app can use a custom `GID + KEGG_pathway` annotation when available, or fall back to standard OrgDb `PATH` annotation.

## User Manual

1. Open **Data Import** and upload a gene ID file, or paste gene IDs directly.
2. Select a configured annotation database.
3. Run GO enrichment, KEGG enrichment, or both.
4. Review and download enrichment result tables.
5. Open **Basic Visualization** for classic dot/bar plots, or **Enhanced Visualization** for advanced figures.
6. Choose plot type, filtering rules, label style, palette, font, and output size.
7. Click the plot button. The app shows progress while rendering.
8. Download the final figure as PDF, PNG, or SVG.

## Group File

Grouped category bars, grouped circos plots, and difference bubble plots require a group file. Supported formats: `.csv`, `.tsv`, `.xls`, `.xlsx`.

Required columns:

```csv
gene_id,group
Gene001,up
Gene002,down
Gene003,up
Gene004,down
```

Accepted group aliases include `up/down`, `Up/Down`, and `UP/DOWN`. Gene IDs must match the IDs shown in the enrichment result `geneID` field.

## Enhanced Plots

### Category Bar Plot

- GO uses level-2 GO term categories, with BP/MF/CC as upper-level sections.
- KEGG uses KEGG BRITE `br08901`; Class II is the plotted category and Class I is the upper-level section.
- Plain mode does not require a group file.
- Dodge and stacked modes require a group file.

### Enrichment Circos Plot

- GO and KEGG are both supported.
- Plain and up/down grouped modes are available.
- Sectors are grouped by GO ontology or KEGG Class I, then sorted by Rich Factor within each group.
- Outer labels follow the circle; lower-half labels are flipped for readability.
- Count bars use the same log-scaled axis as the outer 1/10/100/1000 tick marks.
- For publication-style output, ID-only labels and Top N <= 20 are recommended.

### Difference Bubble Plot

- Requires a group file.
- x-axis: `(Up genes - Down genes) / (Up genes + Down genes)`.
- y-axis: `-log10` of the selected significance metric.
- Point size: enrichment gene count.
- Color: GO ontology or KEGG Class I.
- A compact Top table is shown on the right.

## Filtering And Labels

Enhanced filtering options can be combined:

- Threshold filtering: `pvalue`, `p.adjust`, or `qvalue`.
- Top N filtering: sort by significance or gene count.
- Manual inclusion/exclusion: uncheck terms or pathways that should not appear.
- Label mode: ID, name, or ID + name.
- Font family and base font size can be adjusted in the UI.

Filtering order:

1. Manually excluded terms/pathways.
2. p/q threshold.
3. Top N.

If the filtered result has no more than N entries, all remaining entries are shown.

## KEGG Classification

Enhanced KEGG classification is based on KEGG BRITE `br08901`. The app loads BRITE data lazily through KEGG REST and caches it for the active Shiny session. Local pathway-name files are optional name supplements only; missing local name files should not prevent the app from starting.

## Changelog

See [update_log.md](update_log.md).

## License

Please add a license file before distributing this repository publicly.

---

# EnrichmentAnalysis Shiny App 中文说明

这是一个用于 GO/KEGG 富集分析和自动绘图的 R Shiny App，支持本地自定义 OrgDb 注释包，适合非模式物种转录组、基因组和功能注释项目。

## 图形示例

| 分类柱状图 | 富集 circos 图 |
| --- | --- |
| ![分类柱状图](docs/gallery/category_bar.png) | ![富集 circos 图](docs/gallery/enrichment_circos.png) |

| 富集差异气泡图 | 内置配色 |
| --- | --- |
| ![富集差异气泡图](docs/gallery/difference_bubble.png) | ![内置配色](docs/gallery/palettes.png) |

## 功能特点

- 支持从上传文件或粘贴列表中读取基因 ID，并进行 GO 和 KEGG 富集分析。
- 通过本地 `dataset.config` 配置物种数据库。
- 基础绘图：经典点图和柱状图。
- 增强绘图：GO/KEGG 分类柱状图、富集 circos 图和富集差异气泡图。
- 支持上调/下调分组文件，用于分组绘图。
- 支持阈值筛选和 Top N 筛选组合使用。
- 支持 ID、名称、ID + 名称三种标签显示方式。
- 支持在绘图前搜索并剔除不想展示的条目或通路。
- 提供多套 Nature 风格配色和一套参考图风格配色。
- 支持 PDF、PNG、SVG 导出，并在绘图和导出时显示进度。

## 安装与启动

1. 安装 R 和所需 R 包。
2. 将 `dataset.config.example` 复制为 `dataset.config`。
3. 在 `dataset.config` 中填写本地已经安装好的 OrgDb 注释包。
4. 在 R 或 RStudio 中启动 Shiny App。

```bash
cp dataset.config.example dataset.config
```

```r
install.packages(c(
  "shiny", "shinydashboard", "shinyWidgets", "DT", "plotly",
  "ggplot2", "dplyr", "readr", "readxl", "stringr", "jsonlite",
  "RColorBrewer", "colourpicker", "circlize", "gtable", "patchwork"
))

if (!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager")
}
BiocManager::install(c("GO.db", "AnnotationDbi", "clusterProfiler", "enrichplot"))
```

启动：

```r
shiny::runApp(".")
```

## 数据库配置

仓库提供公开模板 `dataset.config.example`。真实的 `dataset.config` 建议只保留在本地，尤其当其中包含未发表物种、参考版本、包名或项目元数据时。

示例：

```ini
[Example_species]
package_name=org.Example.eg.db
display_name=Example species, reference: ExampleRef; annotation: 1.0
```

OrgDb 包需要提供基因到 GO 的注释。KEGG 富集会优先使用自定义 `GID + KEGG_pathway` 注释；如果使用标准 OrgDb，也可回退到 `PATH` 注释列。

## 用户使用手册

1. 在「数据导入」中上传基因 ID 文件，或直接粘贴基因 ID。
2. 选择已经配置好的注释数据库。
3. 运行 GO 富集、KEGG 富集，或同时运行两者。
4. 查看并下载富集结果表格。
5. 进入「结果可视化（基础版）」生成经典点图/柱状图，或进入「结果可视化（增强版）」生成高级图。
6. 设置图形类型、筛选方式、标签显示方式、配色、字体和图片尺寸。
7. 点击绘图按钮。绘图过程中页面会显示进度提示。
8. 将最终图形下载为 PDF、PNG 或 SVG。

## 分组文件

分组分类柱状图、分组 circos 图和富集差异气泡图需要上传分组文件。支持 `.csv`、`.tsv`、`.xls`、`.xlsx`。

必需字段：

```csv
gene_id,group
Gene001,up
Gene002,down
Gene003,up
Gene004,down
```

`group` 支持 `up/down`、`Up/Down`、`UP/DOWN`、`上调/下调` 等写法。基因 ID 必须与富集结果 `geneID` 字段中的 ID 一致。

## 增强图说明

### 分类柱状图

- GO 使用 level-2 GO term 分类，并以 BP/MF/CC 作为上层分区。
- KEGG 使用 KEGG BRITE `br08901`；Class II 作为绘图分类，Class I 作为上层分区。
- 不分组模式不需要分组文件。
- 肩并肩式和堆叠式需要分组文件。

### 富集 circos 图

- 支持 GO 和 KEGG。
- 支持不分组和区分上调/下调两种形式。
- 扇区先按 GO ontology 或 KEGG Class I 分组，再在组内按 Rich Factor 降序排序。
- 外圈标签沿圆周排版，下半圈文字会自动反向以保证可读。
- 数量色块与外围 1/10/100/1000 标尺使用同一套对数坐标。
- 如需更接近论文版式，建议使用“只显示 ID”并将 Top N 控制在 20 以内。

### 富集差异气泡图

- 需要分组文件。
- x 轴为 `(上调基因数 - 下调基因数) / (上调基因数 + 下调基因数)`。
- y 轴为所选显著性指标的 `-log10` 值。
- 点大小表示富集基因数量。
- 颜色表示 GO ontology 或 KEGG Class I。
- 右侧会显示紧凑的 Top 条目表格。

## 筛选与标签

增强版筛选方式可以组合使用：

- 阈值筛选：`pvalue`、`p.adjust` 或 `qvalue`。
- Top N 筛选：按显著性或基因数量排序。
- 手动保留/剔除：取消勾选不想显示的 GO term 或 KEGG pathway。
- 标签模式：只显示 ID、只显示名称、ID + 名称。
- 可在界面中调整字体和基础字号。

筛选顺序：

1. 先剔除用户手动取消勾选的条目。
2. 再执行 p/q 阈值筛选。
3. 最后执行 Top N。

如果筛选后条目数不超过 N，则显示全部剩余条目。

## KEGG 分类

增强版 KEGG 分类基于 KEGG BRITE `br08901`。App 会在首次需要时通过 KEGG REST 加载 BRITE 数据，并缓存到当前 Shiny 会话。本地 pathway 名称文件只作为名称补充；缺失时不应阻止 App 启动。

## 更新日志

详见 [update_log.md](update_log.md)。

## 许可证

公开分发前请补充许可证文件。
