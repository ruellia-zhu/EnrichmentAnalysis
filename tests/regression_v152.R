# Run from the repository root: Rscript tests/regression_v152.R
# No private dataset.config or OrgDb is needed for these isolated regressions.
suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(colourpicker)
  library(shinyWidgets)
  library(shiny.fluent)
  library(DT)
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

# 1. Static AST audit: ensure no bare calls to masked/high-conflict functions.
target_bare_fns <- c(
  "colourInput", "updateColourInput",
  "pickerInput", "updatePickerInput",
  "filter",
  "IconButton", "DefaultButton", "PrimaryButton", "Text", "Stack", "Nav",
  "read_csv", "read_tsv", "write_csv", "read_excel",
  "enrichGO", "enricher", "keytypes"
)

bare_hits <- character()
walk_calls <- function(e) {
  if (is.call(e)) {
    hd <- e[[1]]
    if (is.call(hd) && length(hd) >= 3 &&
        (identical(hd[[1]], as.name("::")) || identical(hd[[1]], as.name(":::")))) {
      # Qualified call (pkg::fn); inspect only arguments.
      if (length(e) > 1) {
        for (i in seq.int(2L, length(e))) walk_calls(e[[i]])
      }
      return(invisible(NULL))
    }
    if (is.symbol(hd)) {
      nm <- as.character(hd)
      if (nm %in% target_bare_fns) {
        bare_hits <<- c(bare_hits, nm)
      }
    }
    for (i in seq_along(e)) walk_calls(e[[i]])
  } else if (is.expression(e) || is.pairlist(e)) {
    for (i in seq_along(e)) walk_calls(e[[i]])
  }
}
walk_calls(expressions)
check(length(bare_hits) == 0L, paste("no bare calls to guarded functions (found:", length(bare_hits), ")"))

# 2. Runtime shinyjs / UI namespace-masking regression.
is_assignment <- function(x, name = NULL) {
  is.call(x) && identical(x[[1]], as.name("<-")) &&
    (is.null(name) || identical(x[[2]], as.name(name)))
}

ui_env <- new.env(parent = globalenv())
ui_env$colourInput <- function(...) stop("colourInput() has been moved to the 'colourpicker' package.")
ui_env$updateColourInput <- function(...) stop("masked updateColourInput")
ui_env$pickerInput <- function(...) stop("masked pickerInput")
ui_env$updatePickerInput <- function(...) stop("masked updatePickerInput")
ui_env$Text <- function(...) stop("masked Text")
ui_env$Stack <- function(...) stop("masked Stack")
ui_env$Nav <- function(...) stop("masked Nav")
ui_env$IconButton <- function(...) stop("masked IconButton")
ui_env$DefaultButton <- function(...) stop("masked DefaultButton")
ui_env$PrimaryButton <- function(...) stop("masked PrimaryButton")
ui_env$species_choices <- c("Example species" = "org.Example.eg.db")
ui_env$default_species <- "org.Example.eg.db"

needed_ui_syms <- c(
  "%||%", "nature_palette", "enhanced_palette_registry", "enhanced_palette_choices",
  "fluent_card", "fluent_nav", "fluent_theme", "ui"
)
for (sym in needed_ui_syms) {
  matches <- Filter(function(x) is_assignment(x, sym), as.list(expressions))
  stopifnot(length(matches) == 1L)
  eval(matches[[1]], ui_env)
}

ui_html <- paste(as.character(ui_env$ui), collapse = "\n")
check(grepl('id="low_color"', ui_html, fixed = TRUE) &&
      grepl('id="high_color"', ui_html, fixed = TRUE),
      "UI builds colourpicker colourInput controls under shinyjs/poison masking")
check(grepl('id="enhanced_keep_terms"', ui_html, fixed = TRUE),
      "UI builds shinyWidgets pickerInput under poison masking")

# 3. Runtime filter-masking regression for GO and KEGG result tables.
server_expr <- Filter(function(x) is_assignment(x, "server"), as.list(expressions))[[1]]
statements <- as.list(server_expr[[3]][[3]])[-1]

extract_table_body <- function(output_id) {
  expr <- Filter(function(x) {
    is.call(x) && identical(x[[1]], as.name("<-")) &&
      identical(paste(deparse(x[[2]]), collapse = ""), paste0("output$", output_id))
  }, statements)[[1]]
  render_call <- expr[[3]]
  render_call[[2]]
}

tbl_env <- new.env(parent = globalenv())
tbl_env$filter <- function(...) stop("masked filter")
tbl_env$req <- shiny::req
tbl_env$`%>%` <- dplyr::`%>%`
tbl_env$values <- list(
  go_result = data.frame(
    ID = c("GO:0001", "GO:0002", "GO:0003"),
    Description = c("t1", "t2", "t3"),
    pvalue = c(0.001, 0.02, 0.2),
    p.adjust = c(0.01, 0.04, 0.3),
    qvalue = c(0.01, 0.04, 0.3),
    stringsAsFactors = FALSE
  ),
  kegg_result = data.frame(
    ID = c("ko00010", "ko00020", "ko00030"),
    Description = c("k1", "k2", "k3"),
    pvalue = c(0.002, 0.03, 0.4),
    p.adjust = c(0.01, 0.04, 0.5),
    qvalue = c(0.01, 0.04, 0.5),
    stringsAsFactors = FALSE
  )
)
tbl_env$kegg_plant_filter_enabled <- function() FALSE
tbl_env$kegg_plant_state <- function() list(raw = tbl_env$values$kegg_result, filtered = tbl_env$values$kegg_result[1:2, ])
tbl_env$input <- list(
  go_filter = TRUE, go_pval_filter = 0.05, go_qval_filter = 0.05,
  kegg_filter = TRUE, kegg_pval_filter = 0.05, kegg_qval_filter = 0.05
)

go_widget <- eval(extract_table_body("go_table"), tbl_env)
kegg_widget <- eval(extract_table_body("kegg_table"), tbl_env)
check(inherits(go_widget, "datatables") && nrow(go_widget$x$data) == 2L,
      "go_table uses dplyr::filter cleanly under stats/poison filter masking")
check(inherits(kegg_widget, "datatables") && nrow(kegg_widget$x$data) == 2L,
      "kegg_table uses dplyr::filter cleanly under stats/poison filter masking")

# 4. Version consistency across app, changelog, and README.
app_text <- paste(readLines("富集分析ShinyApp.r", encoding = "UTF-8", warn = FALSE), collapse = "\n")
log_text <- paste(readLines("update_log.md", encoding = "UTF-8", warn = FALSE), collapse = "\n")
readme_text <- paste(readLines("README.md", encoding = "UTF-8", warn = FALSE), collapse = "\n")

check(grepl("# version 1.5.2", app_text, fixed = TRUE) &&
      grepl("富集分析平台 v1.5.2", app_text, fixed = TRUE) &&
      grepl('class = "fluent-version", "v1.5.2"', app_text, fixed = TRUE) &&
      grepl('h3("v1.5.2"', app_text, fixed = TRUE) &&
      grepl("版本：1.5.2", app_text, fixed = TRUE),
      "app metadata and changelog show v1.5.2")
check(grepl("## v1.5.2", log_text, fixed = TRUE) &&
      grepl("v1.5.2", readme_text, fixed = TRUE),
      "update_log.md and README.md reference v1.5.2")

cat("All", checks, "v1.5.2 regression checks passed.\n")
