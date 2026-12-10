# EnrichmentAnalysis Shiny App

R Shiny application for GO/KEGG enrichment analysis and publication-style visualization, with support for custom OrgDb annotation packages commonly used in non-model species projects.

Current version: **v1.5.3** (2026-12-11).

This release upgrades the UI to a `bslib` (Bootstrap 5) modern research workbench matching `DESeq2ShinyApp v1.4.0` (warm parchment & sage-teal theme, top navbar with live status pills, collapsible sidebars and parameter accordions, full-screen cards, KPI cards, and slim footer) while preserving all enrichment logic, plotting pipelines, input/output IDs, and export formats. See [the changelog](update_log.md) for details.

## Gallery

| Category bar | Enrichment circos |
| --- | --- |
| ![Category bar](docs/gallery/category_bar.png) | ![Enrichment circos](docs/gallery/enrichment_circos.png) |

| Difference bubble | Built-in palettes |
| --- | --- |
| ![Difference bubble](docs/gallery/difference_bubble.png) | ![Palettes](docs/gallery/palettes.png) |

## Features

- One-click GO and KEGG enrichment analysis from uploaded or pasted gene IDs, with independent success/failure handling.
- Dataset configuration through a local `dataset.config` file.
- Basic visualization: classic dot plot and bar plot.
- Enhanced visualization: GO/KEGG category bar plots, enrichment circos plots, and differential enrichment bubble plots.
- Optional up/down group mapping for grouped plots.
- Combined threshold and Top N filtering.
- Plant-oriented KEGG filtering is synchronized across result and visualization pages; Top N is refilled after filtering.
- Current KEGG names take priority, with a versioned compatibility table for retired pathway IDs retained by older OrgDb packages.
- Term/pathway label modes: ID, name, or ID + name.
- Searchable term/pathway inclusion control for hiding unwanted results.
- Multiple Nature-style palettes plus three low-saturation palettes, Okabe–Ito, Lancet, JAMA, Morandi, and a reference-style palette.
- PDF, PNG, and SVG export with progress feedback during rendering.
- Modern `bslib` (Bootstrap 5) research workbench UI with responsive top navigation, live status pills, collapsible parameter sidebars/accordions, and full-screen cards.
- Full-width annotation database selector with responsive long-name display.
- Full-size plot previews with two-dimensional scrolling and mouse/touch drag panning.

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
  "shiny", "bslib", "shinyWidgets", "DT", "plotly",
  "ggplot2", "dplyr", "readr", "readxl", "stringr", "jsonlite",
  "RColorBrewer", "colourpicker", "circlize", "gtable", "patchwork", "systemfonts",
  "sysfonts", "showtext"
))

if (!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager")
}
BiocManager::install(c("GO.db", "AnnotationDbi", "clusterProfiler", "enrichplot"))
```

Run:

```r
shiny::runApp("富集分析ShinyApp.r")
```

Logic regression tests (no private database configuration required):

```bash
Rscript tests/regression_v151.R
Rscript tests/regression_v152.R
Rscript tests/regression_v153.R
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
3. Run GO and KEGG enrichment together with the combined analysis button.
4. Review and download enrichment result tables.
5. Open **Basic Visualization** for classic dot/bar plots, or **Enhanced Visualization** for advanced figures.
6. Choose plot type, filtering rules, label style, palette, font, and output size.
7. Click the plot button. The app shows progress while rendering.
8. Download the final figure as PDF, PNG, or SVG.

## Group File

Grouped category bars, grouped circos plots, and difference bubble plots require Up/Down grouping. When a standard differential-expression table contains `Gene_ID` and `Regulation`, the app automatically excludes NS rows and uses the Up/Down values as a locked group mapping; the manual group upload is then hidden. Otherwise, upload a group file in `.csv`, `.tsv`, `.xls`, or `.xlsx` format.

Numeric labels `1`, `+1`, and `+` mean Up; `-1` and `-` mean Down. Duplicate records with the same direction are merged; conflicting Up/Down assignments for one gene reject the entire group file. Switching annotation databases preserves imported genes and automatic grouping, but clears previous analysis results and plots.

Enhanced plots share the selected-term filtering pipeline. Disabling Top N does not impose a second limit on difference bubble plots. A new plotting attempt clears the previous plot, including when no data remain or generation fails. Download filenames describe the successfully generated plot, not subsequent control changes.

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
- The enlarged center legend follows the reference layout; the combined right-side legends are vertically centered beside the circle.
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
- Basic axes and legends default to English and use regular-weight axis text.
- Category-bar labels and preview containers adapt to the selected output dimensions.
- Circos plots provide separate controls for outer labels, track counts, axis ticks, and legends.

Filtering order:

1. Manually excluded terms/pathways.
2. p/q threshold.
3. Top N.

If the filtered result has no more than N entries, all remaining entries are shown.

## KEGG Classification

Enhanced KEGG classification is based on KEGG BRITE `br08901`. The app loads BRITE data lazily through KEGG REST and caches it for the active Shiny session. Local pathway-name files are optional name supplements only; missing local name files should not prevent the app from starting.

KEGG results default to a conservative plant-applicability filter. It excludes pathways assigned to BRITE Class I `Human Diseases` or `Drug Development`, plus pathway names that explicitly identify human, animal, fly, worm, mouse, rat, mammal, or vertebrate contexts. Plant-labelled and uncertain shared pathways are retained. The original enrichment table is never modified: raw and plant-filtered results have separate downloads, and the result, basic-plot, and enhanced-plot controls share one synchronized source state. If BRITE is unavailable and no cache exists, the app applies name-only rules and reports partial filtering.

The enhanced pathway picker is the single source for plotted pathways. Unchecking an item immediately refills the current Top N from the next eligible pathway; circos and difference-bubble plots use those exact IDs, while the category bar aggregates the same selected pathways into Class II categories.

KEGG pathway labels use normalized `KOxxxxx` IDs. In ID + name mode, labels are shown as `KO03010 [Ribosome]`; pathways without an available name fall back to the normalized ID only.

Two font presets are available: **Times New Roman + SimSun** and **Arial + SimSun**. English and numeric text uses the selected Latin font, while any complete text segment containing Chinese uses SimSun; other detected CJK fonts are fallback choices only. Preview and PDF/PNG/SVG export share the same `showtext` rendering path.

## Changelog

See [update_log.md](update_log.md).

## License

Please add a license file before distributing this repository publicly.

---

# EnrichmentAnalysis Shiny App 中文说明

这是一个用于 GO/KEGG 富集分析和自动绘图的 R Shiny App，支持本地自定义 OrgDb 注释包，适合非模式物种转录组、基因组和功能注释项目。

当前版本：**v1.5.3**（2026-12-11）。本版参照 `DESeq2ShinyApp v1.4.0` 将界面升级为 `bslib`（Bootstrap 5）现代科研宽屏工作台（暖米白与鼠尾草青配色、顶部导航与实时状态徽章、可折叠侧边栏与手风琴参数区、全屏卡片、KPI 指标卡及固定轻量底栏），完整保留所有分析逻辑、绘图管线与输入输出 ID。详细变更见[更新日志](update_log.md)。

## 图形示例

| 分类柱状图 | 富集 circos 图 |
| --- | --- |
| ![分类柱状图](docs/gallery/category_bar.png) | ![富集 circos 图](docs/gallery/enrichment_circos.png) |

| 富集差异气泡图 | 内置配色 |
| --- | --- |
| ![富集差异气泡图](docs/gallery/difference_bubble.png) | ![内置配色](docs/gallery/palettes.png) |

## 功能特点

- 支持直接上传差异分析CSV或粘贴基因ID，并通过一个按钮同时运行GO和KEGG富集分析。
- 一键分析进度会持续到学术式分析简报完成；简报统计数据库、输入及差异基因比例、显著GO本体构成和KEGG过滤前后Class I构成，不把注释映射率作为分析质量指标。
- 通过本地 `dataset.config` 配置物种数据库。
- 基础绘图：经典点图和柱状图。
- 增强绘图：GO/KEGG 分类柱状图、富集 circos 图和富集差异气泡图。
- 支持上调/下调分组文件，用于分组绘图。
- 支持阈值筛选和 Top N 筛选组合使用。
- GO 分类图、Circos 和差异气泡图支持 ID、名称、ID + 名称三种标签显示方式；KEGG 分类柱状图按 Class II 汇总，因此仅显示 Class II 分类名称。
- 支持在绘图前搜索并剔除不想展示的条目或通路。
- 提供多套Nature风格、3套低饱和度配色、Okabe–Ito、Lancet、JAMA、莫兰迪和参考图风格配色。
- 支持 PDF、PNG、SVG 导出，并在绘图和导出时显示进度。
- 使用 `bslib` (Bootstrap 5) 现代科研宽屏工作台界面，支持顶部导航、实时状态徽章、可收起侧边栏/手风琴参数区及卡片一键全屏。
- 注释数据库下拉框占满所在卡片宽度，长名称可读，并支持窄屏自适应。
- 大尺寸图片预览支持水平、垂直滚动以及鼠标或触控拖动。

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
  "shiny", "bslib", "shinyWidgets", "DT", "plotly",
  "ggplot2", "dplyr", "readr", "readxl", "stringr", "jsonlite",
  "RColorBrewer", "colourpicker", "circlize", "gtable", "patchwork", "systemfonts",
  "sysfonts", "showtext"
))

if (!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager")
}
BiocManager::install(c("GO.db", "AnnotationDbi", "clusterProfiler", "enrichplot"))
```

启动：

```r
shiny::runApp("富集分析ShinyApp.r")
```

逻辑回归测试（无需私有数据库配置）：

```bash
Rscript tests/regression_v151.R
Rscript tests/regression_v152.R
Rscript tests/regression_v153.R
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

分组分类柱状图、分组 circos 图和富集差异气泡图需要上调/下调分组。标准差异分析表包含 `Gene_ID` 和 `Regulation` 时，App 会自动排除 NS，并将 Up/Down 作为锁定的分组映射；此时隐藏手动上传控件且不允许覆盖。其他输入仍可上传 `.csv`、`.tsv`、`.xls`、`.xlsx` 分组文件。

数值标签 `1`、`+1`、`+` 表示上调，`-1`、`-` 表示下调。同一基因同方向的重复记录会合并；同时出现上调和下调时拒绝整个分组文件。切换注释数据库会保留导入的基因及自动分组，但清空旧分析结果和图形。

增强图共用条目筛选流程，关闭 Top N 后差异气泡图不再额外截断。每次重新生成会清空旧图，无数据或生成失败时不会继续显示、下载旧图。下载名称对应成功生成的图形，不受之后尚未生成的控件选择影响。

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
- KEGG 分类柱状图的每根柱汇总当前所选通路所属的一个 Class II 分类，不对应单一 KO ID，因此该图只提供 Class II 分类名称标签。
- 不分组模式不需要分组文件。
- 肩并肩式和堆叠式需要分组文件。

### 富集 circos 图

- 支持 GO 和 KEGG。
- 支持不分组和区分上调/下调两种形式。
- 扇区先按 GO ontology 或 KEGG Class I 分组，再在组内按 Rich Factor 降序排序。
- 外圈标签沿圆周排版，下半圈文字会自动反向以保证可读。
- 圆图区保持等比例；中心图例按完整边界居中，外侧图例使用独立区域并与圆图保留 10 mm 物理间距。
- 中心图例采用更大的色块和行距；右侧分类及显著性图例作为一个整体与圆图垂直居中。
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
- 标签模式：GO 分类图、Circos 和差异气泡图可选 ID、名称或 ID + 名称；KEGG 分类柱状图固定为 Class II 分类名称。
- 可在界面中调整字体和基础字号。
- 基础图坐标轴和图例默认使用英文，坐标刻度与条目标签使用普通字重。
- 分类柱状图标签和预览容器会随所选图片宽高重新排版。
- Circos 可分别调整外圈条目、轨道数字、坐标刻度和图例字号。
- 基础版和增强版在筛选后条目不足指定Top N时会提示实际绘图数量；KEGG分类柱状图会区分参与汇总的通路数与最终Class II柱数。
- Circos计数轴会自动调整每个扇区首尾标签位置，减少相邻扇区`1000`与`1`的重叠，同时保持计数映射不变。

筛选顺序：

1. 先剔除用户手动取消勾选的条目。
2. 再执行 p/q 阈值筛选。
3. 最后执行 Top N。

如果筛选后条目数不超过 N，则显示全部剩余条目。

## KEGG 分类

增强版 KEGG 分类基于 KEGG BRITE `br08901`。App 会在首次需要时通过 KEGG REST 加载 BRITE 数据，并缓存到当前 Shiny 会话。本地 pathway 名称文件只作为名称补充；缺失时不应阻止 App 启动。

KEGG 结果默认启用保守的植物适用性过滤：排除 BRITE Class I 为 `Human Diseases` 或 `Drug Development` 的通路，以及名称明确标注 human、animal、fly、worm、mouse、rat、mammal、vertebrate 等非植物语境的通路；明确标注 plant 和无法确定的共享通路予以保留。原始富集表始终保持不变，原始结果和植物适用结果分别下载；结果页、基础版和增强版共用并同步同一数据源状态。BRITE 联网及缓存均不可用时，仅执行名称规则并提示“部分过滤”。

增强版“显示条目/通路”选择器是绘图的唯一通路来源。取消条目后会立即从下一候选补足 Top N；circos 和差异气泡图逐条使用当前 ID，分类柱状图则将同一批已选通路汇总到 Class II。

KEGG 通路标签统一使用 `KOxxxxx` ID。ID+名称模式显示为 `KO03010 [Ribosome]`；无法获得名称时仅显示规范化 ID，不重复拼接数字。

提供“Times New Roman + 宋体”和“Arial + 宋体”两套字体方案：纯英文和数字使用所选英文字体；标题、标签或图例文字只要包含中文，整段优先使用宋体，宋体不可用时才回退到其他已检测中文字体。预览及 PNG/PDF/SVG 下载共用同一套 `showtext` 渲染入口。

## 更新日志

详见 [update_log.md](update_log.md)。

## 许可证

公开分发前请补充许可证文件。
