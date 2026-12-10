# Run from the repository root: Rscript tests/regression_v153.R
# No private dataset.config or OrgDb is needed for these isolated regressions.
suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(shinyWidgets)
  library(colourpicker)
})

if (requireNamespace("shinyjs", quietly = TRUE)) {
  suppressPackageStartupMessages(library(shinyjs))
}

checks <- 0L
check <- function(ok, label) {
  stopifnot(isTRUE(ok))
  checks <<- checks + 1L
  cat("PASS:", label, "\n")
}

expressions <- parse("富集分析ShinyApp.r", encoding = "UTF-8")
is_assignment <- function(x, name = NULL) {
  is.call(x) && identical(x[[1]], as.name("<-")) &&
    (is.null(name) || identical(x[[2]], as.name(name)))
}

# 1. Build bslib theme and page_navbar UI cleanly without dataset.config.
ui_env <- new.env(parent = globalenv())
ui_env$species_choices <- c("Example species" = "org.Example.eg.db")
ui_env$default_species <- "org.Example.eg.db"
for (sym in c(
  "APP_VERSION", "CLUSTERPROFILER_VERSION",
  "%||%", "nature_palette", "enhanced_palette_registry", "enhanced_palette_choices",
  "app_theme", "ui"
)) {
  matches <- Filter(function(x) is_assignment(x, sym), as.list(expressions))
  stopifnot(length(matches) == 1L)
  eval(matches[[1]], ui_env)
}

check(bslib::is_bs_theme(ui_env$app_theme), "app_theme is a valid bslib Bootstrap 5 theme")
rendered_page <- htmltools::renderTags(ui_env$ui)
ui_html <- paste(rendered_page$html, collapse = "\n")
check(nzchar(ui_html), "bslib page_navbar UI renders non-empty HTML")

# 2. Verify DESeq2-style bslib workbench structure + all preserved input/output IDs.
required_tokens <- c(
  'id="main_tabs"',
  "brand-title-main",
  "slim-footer",
  "navbar_status",
  "bslib-full-screen",
  'id="basic_param_accordion"',
  'id="enhanced_param_accordion"',
  'id="gene_file"',
  'id="gene_text"',
  'id="species"',
  'id="confirm_input"',
  'id="run_enrichment"',
  'id="go_table"',
  'id="kegg_table"',
  'id="kegg_excluded_table"',
  'id="low_color"',
  'id="high_color"',
  'id="generate_plot"',
  'id="download_pdf"',
  'id="download_png"',
  'id="download_svg"',
  'id="enhanced_keep_terms"',
  'id="generate_enhanced_plot"',
  'id="download_enhanced_pdf"',
  'id="download_enhanced_png"',
  'id="download_enhanced_svg"',
  'id="basic_plot_ui"',
  'id="enhanced_plot_ui"'
)
missing_tokens <- required_tokens[!vapply(required_tokens, function(tok) grepl(tok, ui_html, fixed = TRUE), logical(1))]
check(length(missing_tokens) == 0L, paste("rendered UI preserves workbench markers and all IDs (missing:", paste(missing_tokens, collapse = ", "), ")"))

# 3. Verify new server status pills and plot header badges in shiny::testServer.
server_expr <- Filter(function(x) is_assignment(x, "server"), as.list(expressions))[[1]]
statements <- as.list(server_expr[[3]][[3]])[-1]
values_expr <- Filter(function(x) is_assignment(x, "values"), statements)[[1]]
find_output_assign <- function(out_id) {
  Filter(function(x) {
    is.call(x) && identical(x[[1]], as.name("<-")) &&
      identical(paste(deparse(x[[2]]), collapse = ""), paste0("output$", out_id))
  }, statements)[[1]]
}

badge_server <- function(input, output, session) {}
body(badge_server) <- as.call(c(
  list(as.name("{")),
  list(values_expr),
  list(
    find_output_assign("navbar_status"),
    find_output_assign("basic_plot_header_badge"),
    find_output_assign("enhanced_plot_header_badge")
  )
))
badge_env <- new.env(parent = globalenv())
for (sym in c("%||%")) {
  eval(Filter(function(x) is_assignment(x, sym), as.list(expressions))[[1]], badge_env)
}
environment(badge_server) <- badge_env

testServer(badge_server, {
  empty_nav <- paste(as.character(output$navbar_status$html), collapse = "")
  check(grepl("未导入基因", empty_nav, fixed = TRUE), "navbar_status renders empty state pill")
  values$gene_ids <- c("G1", "G2", "G3")
  values$auto_group_mapping <- data.frame(
    gene_id = c("G1", "G2", "G3"),
    group = c("Up-regulated", "Up-regulated", "Down-regulated"),
    stringsAsFactors = FALSE
  )
  values$go_result <- data.frame(ID = c("GO:1", "GO:2"))
  values$kegg_result <- data.frame(ID = c("ko00010"))
  values$current_plot <- TRUE
  values$current_plot_meta <- list(analysis_type = "go", chart_type = "dotplot")
  values$current_enhanced_plot <- list(data_type = "kegg", plot_type = "circos")
  session$flushReact()

  filled_nav <- paste(as.character(output$navbar_status$html), collapse = "")
  check(grepl("3 个基因", filled_nav, fixed = TRUE) &&
        grepl("↑ 2", filled_nav, fixed = TRUE) &&
        grepl("↓ 1", filled_nav, fixed = TRUE) &&
        grepl("GO 2", filled_nav, fixed = TRUE) &&
        grepl("KEGG 1", filled_nav, fixed = TRUE),
        "navbar_status renders gene, up/down, and GO/KEGG count pills")

  basic_badge <- paste(as.character(output$basic_plot_header_badge$html), collapse = "")
  enhanced_badge <- paste(as.character(output$enhanced_plot_header_badge$html), collapse = "")
  check(grepl("GO · dotplot", basic_badge, fixed = TRUE), "basic_plot_header_badge renders metadata pill")
  check(grepl("KEGG · Circos图", enhanced_badge, fixed = TRUE), "enhanced_plot_header_badge renders metadata pill")
})

# 4. Version consistency and removal of shiny.fluent dependency.
app_text <- paste(readLines("富集分析ShinyApp.r", encoding = "UTF-8", warn = FALSE), collapse = "\n")
log_text <- paste(readLines("update_log.md", encoding = "UTF-8", warn = FALSE), collapse = "\n")
readme_text <- paste(readLines("README.md", encoding = "UTF-8", warn = FALSE), collapse = "\n")

check(!grepl("library(shiny.fluent)", app_text, fixed = TRUE), "library(shiny.fluent) removed from app")
check(!grepl("bslib::navbar_options(", app_text, fixed = TRUE), "no unguarded bslib::navbar_options() call")

# 5. Legacy bslib (< 0.9.0) fallback compatibility check.
ui_env_legacy <- new.env(parent = globalenv())
ui_env_legacy$getNamespaceExports <- function(ns) setdiff(base::getNamespaceExports(ns), "navbar_options")
ui_env_legacy$species_choices <- c("Example species" = "org.Example.eg.db")
ui_env_legacy$default_species <- "org.Example.eg.db"
suppressWarnings({
  for (sym in c(
    "APP_VERSION", "CLUSTERPROFILER_VERSION",
    "%||%", "nature_palette", "enhanced_palette_registry", "enhanced_palette_choices",
    "app_theme", "ui"
  )) {
    matches <- Filter(function(x) is_assignment(x, sym), as.list(expressions))
    stopifnot(length(matches) == 1L)
    eval(matches[[1]], ui_env_legacy)
  }
})
legacy_html <- paste(htmltools::renderTags(ui_env_legacy$ui)$html, collapse = "\n")
check(grepl('id="main_tabs"', legacy_html, fixed = TRUE) &&
      grepl("brand-title-main", legacy_html, fixed = TRUE),
      "UI builds cleanly via legacy bslib (< 0.9.0) fallback without navbar_options")
check(grepl("# version 1.5.3", app_text, fixed = TRUE) &&
      grepl('APP_VERSION <- "1.5.3"', app_text, fixed = TRUE) &&
      grepl('h3("v1.5.3"', app_text, fixed = TRUE),
      "app header, APP_VERSION, and changelog show v1.5.3")
check(grepl("## v1.5.3", log_text, fixed = TRUE) &&
      grepl("v1.5.3", readme_text, fixed = TRUE) &&
      grepl("regression_v153.R", readme_text, fixed = TRUE),
      "update_log.md and README.md reference v1.5.3")

cat("All", checks, "v1.5.3 regression checks passed.\n")
