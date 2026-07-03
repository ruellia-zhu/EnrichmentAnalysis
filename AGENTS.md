# EnrichmentAnalysis Agent Notes

DO NOT send optional commentary.

## Project Scope

- Main Shiny entrypoint: `富集分析ShinyApp.r`.
- Public README: `README.md`.
- Changelog and implementation history: `update_log.md`.
- Keep runtime/private validation details out of `README.md`; record them in `update_log.md` or internal notes instead.

## Current App Structure

- `结果可视化（基础版）`: existing GO/KEGG dot plot and bar plot workflow.
- `结果可视化（增强版）`: category bar plots, enrichment circos plots, and difference bubble plots.
- Enhanced plotting is R-only:
  - `ggplot2`, `grid`, `gtable`, `patchwork` for category/bubble figures.
  - `circlize` for circos figures.

## Data And Annotation

- Species databases are configured through local `dataset.config`.
- Keep `dataset.config.example` public-safe.
- Do not commit private species metadata, unpublished project names, or local absolute annotation paths into public docs.
- Group file schema is fixed:

```csv
gene_id,group
Gene001,up
Gene002,down
```

- Accepted group aliases should normalize to `Up-regulated` / `Down-regulated`.
- GO classification uses GO ontology plus GO level-2 terms.
- KEGG classification uses KEGG BRITE `br08901`; Class II is the plotted category and Class I is the upper-level section.
- KEGG BRITE data should be loaded lazily through KEGG REST and cached for the active Shiny session.
- Local pathway-name files are optional supplements only; missing local name files must not block app startup.

## Enhanced Plotting Rules

- Use `enhanced_palette_registry()` / `get_enhanced_palette()` for enhanced plot colors.
- Keep built-in palettes readable by using `contrast_text_color()` for text on colored blocks.
- Enhanced filtering order:
  1. User-hidden terms/pathways.
  2. p/q threshold.
  3. Top N.
- Treat `input$enhanced_keep_terms == NULL` as “browser selection not ready”, not “user unchecked everything”.
- Hidden terms that entered through Top N refill should remain recoverable in the picker.
- Label modes should match the basic plotting workflow: ID, name, or ID + name.
- Plot generation and downloads should keep Shiny progress feedback.
- Plot downloads should go through `save_ggplot_file()` / `save_enhanced_plot()`.

## Category Bar Plot Notes

- Use the continuous x-axis layout and bottom `grid/gtable` annotation layer.
- Keep `scale_x_continuous(expand = expansion(add = c(0, 0)))` while `coord_cartesian(xlim = x_limits)` is active so bottom ticks align with bar centers.
- Bottom category labels and slanted frame lines use the same fixed physical angle.
- Term tick marks should be short and extend downward from the main panel border only.
- BP/MF/CC or KEGG Class I labels should stay outside and below the slanted frame, centered on each frame bottom edge.
- Category bars use a linear y-axis starting at 0.
- Keep inter-class spacing compact: enough room for the slanted separator, but no abrupt wide blank gap.

## Circos Plot Notes

- Circos plots have plain and grouped modes.
- Sectors are ordered by upper-level class first, then descending Rich Factor within each class.
- Do not add an extra gray total-count ring unless the reference style changes.
- Count scales use `circos_count_axis()` with `log10(count)` mapping.
- Axis tick positions and count-bar widths must share the exact same mapping.
- In grouped mode, map `UpCount + DownCount` to axis width first, then split that width by linear up/down proportions.
- Do not enlarge count bars to fit text labels.
- Outer labels and count labels should follow the circular direction and use readable lower-half flipping.
- The center encoding legend is fixed-size and should not scale with `enhanced_font_size`.
- Recommend ID-only labels and Top N <= 20 for publication-style circos output.

## Difference Bubble Plot Notes

- Difference bubble plots require a group file.
- x-axis: `(UpCount - DownCount) / (UpCount + DownCount)`.
- y-axis: `-log10` of the selected significance metric.
- Point size: enrichment Count.
- Color: GO ontology or KEGG Class I.
- The right-side Top table should remain compact and readable.
- The Top table title is optional.

## Validation

Minimum validation after R edits:

```bash
Rscript -e 'invisible(parse("富集分析ShinyApp.r")); cat("parse_ok\n")'
```

Recommended checks for visual changes:

- Generate representative GO and KEGG PNGs.
- Check outputs are nonblank.
- Inspect readability, axis/legend correctness, label direction, and biological/annotation semantics.
- Run `git diff --check`.

Do not rely only on nonblank image checks for visual changes.
