# Run from the repository root: Rscript tests/regression_v151.R
# No private dataset.config or OrgDb is needed for these isolated regressions.
suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(ggplot2)
})

expressions <- parse("富集分析ShinyApp.r", encoding = "UTF-8")
env <- new.env(parent = globalenv())
is_assignment <- function(x, name = NULL) {
  is.call(x) && identical(x[[1]], as.name("<-")) &&
    (is.null(name) || identical(x[[2]], as.name(name)))
}
for (expr in expressions) {
  if (!is_assignment(expr)) next
  rhs <- expr[[3]]
  if ((is.call(rhs) && identical(rhs[[1]], as.name("function")) &&
       !identical(expr[[2]], as.name("server"))) ||
      identical(expr[[2]], as.name("nature_palette"))) eval(expr, env)
}
checks <- 0L
check <- function(ok, label) {
  stopifnot(isTRUE(ok))
  checks <<- checks + 1L
  cat("PASS:", label, "\n")
}

labels <- c("1", "+1", "+", "-1", "-", "UP", "Down", "up-regulated",
            "down_regulated", "上调", "下调", "NS", NA)
expected <- c(rep("Up-regulated", 3), rep("Down-regulated", 2),
              "Up-regulated", "Down-regulated", "Up-regulated", "Down-regulated",
              "Up-regulated", "Down-regulated", NA, NA)
check(identical(env$normalize_group_label(labels), expected), "signed numeric and text aliases")
imported <- env$extract_uploaded_gene_ids(data.frame(
  Gene_ID = c("A", "B", "C"), Regulation = c("1", "-1", "NS")))
check(imported$up_count == 1L && imported$down_count == 1L &&
      imported$excluded_count == 1L, "numeric DEG direction and NS exclusion")
read_groups <- function(text) env$read_group_mapping(list(name = "groups.csv", datapath = I(text)))
groups <- read_groups("gene_id,group\n A ,up\nA,Up\nB,-1\n")
check(nrow(groups) == 2L && identical(groups$gene_id, c("A", "B")), "trim IDs and merge duplicate directions")
for (text in c("gene_id,group\nA,up\nA,down\n", "gene_id,group\nA,down\nA,up\n")) {
  failure <- tryCatch(read_groups(text), error = identity)
  check(inherits(failure, "error") && grepl("A", conditionMessage(failure)), "reject conflicts independently of row order")
}

df <- data.frame(ID = paste0("GO:", seq_len(25)), Description = paste("Term", seq_len(25)),
                 DirectionScore = rep(0.5, 25), GroupedCount = rep(10, 25),
                 Count = seq_len(25), pvalue = seq_len(25) / 1000,
                 p.adjust = seq_len(25) / 1000, Category = "BP", ClassI = "BP")
for (options in list(character(), "top_n", c("threshold", "top_n"))) {
  filtered <- env$filter_enhanced_terms(df, filter_options = options, metric = "pvalue",
                                       threshold = 0.012, top_n = 20, top_by = "count")
  plotted <- env$make_difference_bubble_plot(filtered, top_n = 20, font_family = "sans")
  ids <- plotted[[1]]$data$ID
  expected_n <- if ("threshold" %in% options) 11L else if ("top_n" %in% options) 20L else 25L
  check(length(ids) == expected_n && identical(ids, filtered$ID), "bubble preserves shared filter selection and Count order")
}
filtered <- env$filter_enhanced_terms(df, filter_options = "top_n", metric = "pvalue",
                                     top_n = 20, hidden_terms = "GO:1")
p <- env$make_difference_bubble_plot(filtered, font_family = "sans")
check(nrow(p[[1]]$data) == 20L && !"GO:1" %in% p[[1]]$data$ID, "hidden term refills Top N without returning to bubble")
plot_obj <- list(kind = "difference", data = filtered, analysis_type = "go", metric = "pvalue",
                 top_n = 20, palette_id = "nature_classic", font_family = "sans",
                 base_size = 12, show_table_title = TRUE)
rebuilt <- env$materialize_enhanced_plot(plot_obj, 15, 9)
check(identical(rebuilt[[1]]$data$ID, p[[1]]$data$ID), "download rebuild preserves preview IDs")
unmapped <- filtered
unmapped$GroupedCount[[1]] <- 0
check(nrow(env$make_difference_bubble_plot(unmapped, font_family = "sans")[[1]]$data) == 19L,
      "exclude terms with no valid grouped intersection")

# Exercise the original server event expressions with synthetic state and mocked
# annotation/font services. The full Windows/browser integration is separate.
server_expr <- Filter(function(x) is_assignment(x, "server"), as.list(expressions))[[1]]
statements <- as.list(server_expr[[3]][[3]])[-1]
values_expr <- Filter(function(x) is_assignment(x, "values"), statements)[[1]]
observer <- function(event) Filter(function(x) {
  is.call(x) && identical(x[[1]], as.name("observeEvent")) &&
    identical(paste(deparse(x[[2]]), collapse = ""), paste0("input$", event))
}, statements)[[1]]
mini_server <- function(events) {
  fn <- function(input, output, session) {}
  body(fn) <- as.call(c(list(as.name("{")), list(values_expr), lapply(events, observer)))
  environment(fn) <- env
  fn
}
testServer(mini_server("species"), {
  session$setInputs(species = "first")
  values$gene_ids <- c("A", "B")
  values$auto_group_mapping <- groups
  values$import_info <- imported
  values$go_result <- df
  values$kegg_result <- df
  values$current_plot <- "old"
  values$current_plot_meta <- list(analysis_type = "go", chart_type = "dotplot")
  values$current_enhanced_plot <- "old"
  values$analysis_report <- "old"
  values$enhanced_visible_ids <- df$ID
  session$setInputs(species = "second")
  check(identical(values$gene_ids, c("A", "B")) &&
        identical(values$auto_group_mapping, groups) && identical(values$import_info, imported),
        "species switch preserves imported genes and grouping")
  check(is.null(values$go_result) && is.null(values$kegg_result) &&
        is.null(values$current_plot) && is.null(values$current_plot_meta) &&
        is.null(values$current_enhanced_plot) && is.null(values$analysis_report) &&
        length(values$enhanced_visible_ids) == 0L, "species switch invalidates derived state")
})
env$resolve_plot_font <- function(...) list(family = "sans", fallback = FALSE)
env$format_bar_axis_label <- function(x, ...) x
testServer(mini_server("generate_plot"), {
  session$setInputs(plot_type = "go", go_ontology = "BP", plot_pval = 0.0001,
                    plot_qval = 0.0001, top_n = 20, chart_type = "dotplot",
                    y_label_mode = "name", show_axis_titles = FALSE,
                    low_color = "#000000", high_color = "#FFFFFF", gg_theme = "bw")
  values$go_result <- transform(df, Ontology = "BP", qvalue = p.adjust)
  seed <- function() {
    values$current_plot <- "old"
    values$current_plot_fonts <- "old"
    values$current_plot_meta <- "old"
  }
  seed()
  session$setInputs(generate_plot = 1)
  check(is.null(values$current_plot) && is.null(values$current_plot_meta), "basic empty attempt clears old plot")
  seed()
  values$go_result <- NULL
  session$setInputs(generate_plot = 2)
  check(is.null(values$current_plot), "basic missing input clears old plot")
  seed()
  values$go_result <- data.frame(Count = "invalid")
  session$setInputs(generate_plot = 3)
  check(is.null(values$current_plot), "basic exception clears old plot")
  values$go_result <- transform(df, Ontology = "BP", qvalue = p.adjust)
  session$setInputs(plot_pval = 1, plot_qval = 1, generate_plot = 4)
  check(!is.null(values$current_plot) && identical(values$current_plot_meta,
        list(analysis_type = "go", chart_type = "dotplot")), "basic success captures type snapshot")
  session$setInputs(plot_type = "kegg", chart_type = "barplot")
  check(identical(values$current_plot_meta$analysis_type, "go"), "parameter changes do not alter generated metadata")
})
env$get_enhanced_group <- function(...) NULL
env$get_enhanced_source_data <- function(...) df
env$add_group_stats <- function(df, ...) df
testServer(mini_server("generate_enhanced_plot"), {
  session$setInputs(enhanced_data_type = "go", enhanced_plot_type = "difference_bubble",
                    enhanced_metric = "pvalue")
  values$current_enhanced_plot <- "old"
  values$enhanced_visible_ids <- character()
  session$setInputs(generate_enhanced_plot = 1)
  check(is.null(values$current_enhanced_plot), "enhanced empty attempt clears old plot")
  values$current_enhanced_plot <- "old"
  env$get_enhanced_source_data <- function(...) stop("synthetic annotation error")
  session$setInputs(generate_enhanced_plot = 2)
  check(is.null(values$current_enhanced_plot), "enhanced exception clears old plot")
  values$current_enhanced_plot <- "old"
  env$get_enhanced_source_data <- function(...) shiny::req(NULL)
  session$setInputs(generate_enhanced_plot = 3)
  check(is.null(values$current_enhanced_plot), "enhanced missing input clears old plot")
  env$get_enhanced_source_data <- function(...) df
  values$enhanced_visible_ids <- df$ID
  session$setInputs(generate_enhanced_plot = 4)
  check(!is.null(values$current_enhanced_plot) &&
        identical(values$current_enhanced_plot$plot_type, "difference_bubble"), "enhanced success captures type snapshot")
  session$setInputs(enhanced_plot_type = "circos")
  check(identical(values$current_enhanced_plot$plot_type, "difference_bubble"), "enhanced snapshot is independent of controls")
})

# Evaluate the actual filename closures, not Shiny's file-serving side effects.
for (ext in c("pdf", "png", "svg")) {
  for (enhanced in c(FALSE, TRUE)) {
    output_id <- paste0("download_", if (enhanced) "enhanced_" else "", ext)
    expr <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("<-")) &&
      identical(paste(deparse(x[[2]]), collapse = ""), paste0("output$", output_id)), statements)[[1]]
    args <- as.list(expr[[3]])
    filename_env <- new.env(parent = env)
    filename_env$values <- list(current_plot = TRUE,
      current_plot_meta = list(analysis_type = "go", chart_type = "dotplot"),
      current_enhanced_plot = list(plot_type = "difference_bubble"))
    filename_env$input <- list(plot_type = "kegg", chart_type = "barplot", enhanced_plot_type = "circos")
    filename_fn <- eval(args$filename, filename_env)
    filename <- filename_fn()
    expected_prefix <- if (enhanced) "enhanced_enrichment_difference_bubble_" else "GO_dotplot_"
    check(startsWith(filename, expected_prefix) && endsWith(filename, paste0(".", ext)), "download filename uses generated type")
    # Retain NULL keys like reactiveValues; deleting a list key would permit
    # R's partial matching of current_plot to current_plot_meta in this mock.
    filename_env$values["current_plot"] <- list(NULL)
    filename_env$values["current_enhanced_plot"] <- list(NULL)
    rejected <- tryCatch(filename_fn(), error = identity)
    check(inherits(rejected, "shiny.silent.error"), "download without a generated plot is rejected")
  }
}
cat("All", checks, "v1.5.1 regression checks passed.\n")
