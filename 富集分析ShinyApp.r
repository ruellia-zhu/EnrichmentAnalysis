# 富集分析自助分析平台
# version 1.5.3
# last update: 2026/12/11
# Author: Yuntao Zhu
# 作者：朱云涛
# 物种包设置文件：~/Rscripts/EnrichmentAnalysis/dataset.config

library(shiny)
library(bslib)
library(shinyWidgets)
library(DT)
library(plotly)
library(ggplot2)
library(dplyr)
library(readr)
library(readxl)
library(jsonlite)
library(stringr)
library(systemfonts)
library(sysfonts)
library(showtext)
library(GO.db)
if (requireNamespace("KEGG.db", quietly = TRUE)) {
  library(KEGG.db)
}
library(clusterProfiler)
library(AnnotationDbi)
library(enrichplot)
library(RColorBrewer)
library(colourpicker)

APP_VERSION <- "1.5.3"
CLUSTERPROFILER_VERSION <- as.character(utils::packageVersion("clusterProfiler"))
options(shiny.maxRequestSize = 100 * 1024^2)

load_dataset_config <- function(config_path = "dataset.config") {
  if (!file.exists(config_path)) {
    stop(paste0(
      "未找到", config_path,
      "。请复制 dataset.config.example 为 dataset.config，并填写本地 OrgDb 包配置。"
    ))
  }

  lines <- readLines(config_path, encoding = "UTF-8", warn = FALSE)
  lines <- trimws(lines)
  lines <- lines[lines != "" & !startsWith(lines, "#")]

  current_section <- NULL
  sections <- list()

  for (line in lines) {
    if (grepl("^\\[.+\\]$", line)) {
      current_section <- sub("^\\[(.+)\\]$", "\\1", line)
      sections[[current_section]] <- list(section = current_section)
      next
    }

    if (!is.null(current_section) && grepl("=", line, fixed = TRUE)) {
      key <- sub("=.*$", "", line)
      value <- sub("^[^=]*=", "", line)
      sections[[current_section]][[trimws(key)]] <- trimws(value)
    }
  }

  dataset_meta <- dplyr::bind_rows(lapply(sections, function(x) as.data.frame(x, stringsAsFactors = FALSE)))

  if (nrow(dataset_meta) == 0) {
    stop("dataset.config中未读取到任何物种配置，请检查文件内容")
  }

  required_cols <- c("package_name", "display_name")
  missing_cols <- setdiff(required_cols, names(dataset_meta))
  if (length(missing_cols) > 0) {
    stop(paste0("dataset.config缺少必要字段：", paste(missing_cols, collapse = ", ")))
  }

  dataset_meta <- dataset_meta %>%
    dplyr::distinct(package_name, .keep_all = TRUE)

  dataset_meta
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

.plot_font_cache <- new.env(parent = emptyenv())

font_has_cjk <- function(path = NULL, family = NULL) {
  glyphs <- tryCatch(
    systemfonts::glyph_info(
      c("富", "集", "分", "析", "通", "路"),
      family = family %||% "",
      path = path
    ),
    error = function(e) NULL
  )
  !is.null(glyphs) && nrow(glyphs) == 6 && all(glyphs$index > 0)
}

find_cjk_font_files <- function() {
  windows_dir <- Sys.getenv("WINDIR", unset = "C:/Windows")
  explicit_candidates <- list(
    list(
      family = "SimSun",
      plain = c(file.path(windows_dir, "Fonts", "simsun.ttc"), "/mnt/c/Windows/Fonts/simsun.ttc"),
      bold = character()
    ),
    list(
      family = "Microsoft YaHei",
      plain = c(file.path(windows_dir, "Fonts", "msyh.ttc"), "/mnt/c/Windows/Fonts/msyh.ttc"),
      bold = c(file.path(windows_dir, "Fonts", "msyhbd.ttc"), "/mnt/c/Windows/Fonts/msyhbd.ttc")
    ),
    list(
      family = "SimHei",
      plain = c(file.path(windows_dir, "Fonts", "simhei.ttf"), "/mnt/c/Windows/Fonts/simhei.ttf"),
      bold = character()
    )
  )

  for (candidate in explicit_candidates) {
    plain <- candidate$plain[file.exists(candidate$plain)][1]
    if (!is.na(plain) && nzchar(plain) && font_has_cjk(path = plain)) {
      bold <- candidate$bold[file.exists(candidate$bold)][1]
      if (is.na(bold) || !nzchar(bold)) bold <- plain
      return(list(family = candidate$family, plain = plain, bold = bold))
    }
  }

  system_font_table <- tryCatch(systemfonts::system_fonts(), error = function(e) data.frame())
  if (!all(c("family", "style", "path") %in% names(system_font_table))) {
    return(NULL)
  }
  family_priority <- c(
    "SimSun", "Noto Sans CJK SC", "Source Han Sans SC", "WenQuanYi Micro Hei",
    "Microsoft YaHei", "SimHei", "PingFang SC", "Heiti SC"
  )
  for (family_name in family_priority) {
    rows <- system_font_table[
      tolower(system_font_table$family) == tolower(family_name),
      ,
      drop = FALSE
    ]
    if (nrow(rows) == 0) next
    plain_rows <- rows[!grepl("bold", rows$style, ignore.case = TRUE), , drop = FALSE]
    plain <- if (nrow(plain_rows) > 0) plain_rows$path[[1]] else rows$path[[1]]
    if (!file.exists(plain) || !font_has_cjk(path = plain)) next
    bold_rows <- rows[grepl("bold", rows$style, ignore.case = TRUE), , drop = FALSE]
    bold <- if (nrow(bold_rows) > 0) bold_rows$path[[1]] else plain
    return(list(family = family_name, plain = plain, bold = bold))
  }
  NULL
}

find_latin_font_files <- function(preferred = c("times", "arial")) {
  preferred <- match.arg(preferred)
  windows_dir <- Sys.getenv("WINDIR", unset = "C:/Windows")
  explicit <- if (identical(preferred, "arial")) {
    list(
      family = "Arial",
      plain = c(file.path(windows_dir, "Fonts", "arial.ttf"), "/mnt/c/Windows/Fonts/arial.ttf"),
      bold = c(file.path(windows_dir, "Fonts", "arialbd.ttf"), "/mnt/c/Windows/Fonts/arialbd.ttf"),
      italic = c(file.path(windows_dir, "Fonts", "ariali.ttf"), "/mnt/c/Windows/Fonts/ariali.ttf"),
      bolditalic = c(file.path(windows_dir, "Fonts", "arialbi.ttf"), "/mnt/c/Windows/Fonts/arialbi.ttf")
    )
  } else {
    list(
      family = "Times New Roman",
      plain = c(file.path(windows_dir, "Fonts", "times.ttf"), "/mnt/c/Windows/Fonts/times.ttf"),
      bold = c(file.path(windows_dir, "Fonts", "timesbd.ttf"), "/mnt/c/Windows/Fonts/timesbd.ttf"),
      italic = c(file.path(windows_dir, "Fonts", "timesi.ttf"), "/mnt/c/Windows/Fonts/timesi.ttf"),
      bolditalic = c(file.path(windows_dir, "Fonts", "timesbi.ttf"), "/mnt/c/Windows/Fonts/timesbi.ttf")
    )
  }
  plain <- explicit$plain[file.exists(explicit$plain)][1]
  if (!is.na(plain) && nzchar(plain)) {
    pick <- function(x, fallback) {
      hit <- x[file.exists(x)][1]
      if (is.na(hit) || !nzchar(hit)) fallback else hit
    }
    return(list(
      family = explicit$family,
      plain = plain,
      bold = pick(explicit$bold, plain),
      italic = pick(explicit$italic, plain),
      bolditalic = pick(explicit$bolditalic, plain)
    ))
  }

  table <- tryCatch(systemfonts::system_fonts(), error = function(e) data.frame())
  if (!all(c("family", "style", "path") %in% names(table))) return(NULL)
  family_priority <- if (identical(preferred, "arial")) {
    c("Arial", "Liberation Sans", "Nimbus Sans")
  } else {
    c("Times New Roman", "Liberation Serif", "Nimbus Roman")
  }
  for (family_name in family_priority) {
    rows <- table[tolower(table$family) == tolower(family_name), , drop = FALSE]
    if (nrow(rows) == 0) next
    pick_style <- function(pattern, fallback) {
      hit <- rows$path[grepl(pattern, rows$style, ignore.case = TRUE)][1]
      if (is.na(hit) || !file.exists(hit)) fallback else hit
    }
    plain_rows <- rows[!grepl("bold|italic|oblique", rows$style, ignore.case = TRUE), , drop = FALSE]
    plain <- if (nrow(plain_rows) > 0) plain_rows$path[[1]] else rows$path[[1]]
    return(list(
      family = family_name,
      plain = plain,
      bold = pick_style("bold", plain),
      italic = pick_style("italic|oblique", plain),
      bolditalic = pick_style("bold.*(italic|oblique)|(italic|oblique).*bold", plain)
    ))
  }
  NULL
}

register_plot_fonts <- function(preset = "times_simsun") {
  preset <- as.character(preset %||% "times_simsun")[[1]]
  if (identical(preset, "auto")) preset <- "times_simsun"
  if (!preset %in% c("times_simsun", "arial_simsun")) preset <- "times_simsun"
  cache_key <- paste0("preset_", preset)
  if (exists(cache_key, envir = .plot_font_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .plot_font_cache, inherits = FALSE))
  }
  preferred <- if (identical(preset, "arial_simsun")) "arial" else "times"
  expected_latin <- if (identical(preferred, "arial")) "Arial" else "Times New Roman"
  latin <- find_latin_font_files(preferred)
  cjk <- find_cjk_font_files()
  if (is.null(latin)) stop("未检测到 ", expected_latin, " 或兼容字体")
  if (is.null(cjk)) stop("未检测到可用中文字体。请安装宋体、Noto Sans CJK SC、思源黑体或微软雅黑")

  latin_alias <- if (identical(preferred, "arial")) "EnrichmentArial" else "EnrichmentTimes"
  cjk_alias <- paste0("EnrichmentCJK_", if (identical(preferred, "arial")) "Arial" else "Times")
  sysfonts::font_add(
    family = latin_alias,
    regular = latin$plain,
    bold = latin$bold,
    italic = latin$italic,
    bolditalic = latin$bolditalic
  )
  sysfonts::font_add(
    family = cjk_alias,
    regular = cjk$plain,
    bold = cjk$bold,
    italic = cjk$plain,
    bolditalic = cjk$bold
  )
  systemfonts::register_font(latin_alias, plain = latin$plain, bold = latin$bold, italic = latin$italic, bolditalic = latin$bolditalic)
  systemfonts::register_font(cjk_alias, plain = cjk$plain, bold = cjk$bold, italic = cjk$plain, bolditalic = cjk$bold)

  result <- list(
    family = latin_alias,
    latin_family = latin_alias,
    cjk_family = cjk_alias,
    latin_source = latin$family,
    source_family = cjk$family,
    expected_latin = expected_latin,
    fallback = !identical(latin$family, expected_latin),
    cjk_fallback = !identical(cjk$family, "SimSun"),
    preset = preset
  )
  assign(cache_key, result, envir = .plot_font_cache)
  result
}

resolve_plot_font <- function(requested = "times_simsun", require_cjk = TRUE) {
  requested <- as.character(requested %||% "times_simsun")[[1]]
  if (identical(requested, "auto")) requested <- "times_simsun"
  fonts <- register_plot_fonts(requested)
  fonts$requested <- requested
  fonts
}

contains_cjk <- function(x) {
  x <- as.character(x %||% "")
  grepl("[\u3400-\u4DBF\u4E00-\u9FFF\uF900-\uFAFF]", x, perl = TRUE)
}

font_family_for_text <- function(x, fonts = register_plot_fonts()) {
  ifelse(contains_cjk(x), fonts$cjk_family, fonts$latin_family)
}

apply_mixed_fonts_grob <- function(grob, fonts = register_plot_fonts()) {
  if (is.null(grob)) return(grob)
  if (inherits(grob, "text") && !is.null(grob$label)) {
    labels <- if (is.expression(grob$label)) {
      vapply(grob$label, function(x) paste(deparse(x), collapse = ""), character(1))
    } else {
      as.character(grob$label)
    }
    grob$gp$fontfamily <- font_family_for_text(labels, fonts)
  }
  if (!is.null(grob$children) && length(grob$children) > 0) {
    for (i in seq_along(grob$children)) {
      grob$children[[i]] <- apply_mixed_fonts_grob(grob$children[[i]], fonts)
    }
  }
  if (!is.null(grob$grobs) && length(grob$grobs) > 0) {
    for (i in seq_along(grob$grobs)) {
      grob$grobs[[i]] <- apply_mixed_fonts_grob(grob$grobs[[i]], fonts)
    }
  }
  grob
}

prepare_plot_grob <- function(plot, fonts = register_plot_fonts()) {
  grob <- if (inherits(plot, "patchwork")) {
    if (!requireNamespace("patchwork", quietly = TRUE)) {
      stop("组合图渲染需要 R 包 patchwork")
    }
    patchwork::patchworkGrob(plot)
  } else if (inherits(plot, "ggplot")) {
    ggplot2::ggplotGrob(plot)
  } else plot
  apply_mixed_fonts_grob(grob, fonts)
}

begin_plot_text_rendering <- function(dpi = 96) {
  showtext::showtext_opts(dpi = dpi)
  showtext::showtext_begin()
}

draw_plot_with_fonts <- function(plot, fonts = register_plot_fonts(), dpi = 96) {
  begin_plot_text_rendering(dpi)
  on.exit(showtext::showtext_end(), add = TRUE)
  grob <- prepare_plot_grob(plot, fonts)
  grid::grid.newpage()
  grid::grid.draw(grob)
  invisible(grob)
}

nature_palette <- c(
  blue_main = "#0F4D92",
  blue_secondary = "#3775BA",
  teal = "#42949E",
  green = "#8BCF8B",
  green_soft = "#DDF3DE",
  red = "#B64342",
  red_soft = "#E9A6A1",
  gold = "#E2B13C",
  violet = "#9A4D8E",
  neutral_light = "#CFCECE",
  neutral_mid = "#767676",
  neutral_dark = "#272727"
)

enhanced_group_levels <- c("Up-regulated", "Down-regulated")

enhanced_palette_registry <- function() {
  list(
    nature_classic = list(
      label = "Nature经典蓝红",
      group = c("Up-regulated" = nature_palette[["red"]], "Down-regulated" = nature_palette[["blue_main"]]),
      category = c(
        nature_palette[["blue_main"]], nature_palette[["teal"]], nature_palette[["green"]],
        nature_palette[["gold"]], nature_palette[["violet"]], nature_palette[["red_soft"]],
        nature_palette[["blue_secondary"]], nature_palette[["neutral_mid"]]
      ),
      category_named = c(
        BP = nature_palette[["blue_main"]],
        CC = nature_palette[["teal"]],
        MF = nature_palette[["green"]]
      ),
      significance = c("#FCE5D8", "#F9C4A9", "#F79673", "#E8644A", "#D43B35", "#B7192E", "#8B1026"),
      selected = nature_palette[["violet"]],
      total = "#A7A7A7",
      rich = "#D9D9D9",
      rich_bg = "#F1F1F1",
      track_bg = "#EFEFEF",
      grid = "#D7D7D7",
      threshold = nature_palette[["gold"]],
      table_header = "#D9DDE1"
    ),
    nature_teal = list(
      label = "Nature冷调蓝绿",
      group = c("Up-regulated" = "#76A761", "Down-regulated" = "#6C6295"),
      category = c("#155C7A", "#288C88", "#76A761", "#B3A14B", "#6C6295", "#B96B5F", "#4D7EA8", "#6F7476"),
      category_named = c(BP = "#155C7A", CC = "#288C88", MF = "#76A761"),
      significance = c("#F5E6DC", "#EFC9B2", "#E9A286", "#D5745E", "#B94B48", "#963142", "#6F2036"),
      selected = "#6C6295",
      total = "#9DA3A4",
      rich = "#D5DAD8",
      rich_bg = "#F1F4F3",
      track_bg = "#E8EEEE",
      grid = "#D0D9D8",
      threshold = "#B89A35",
      table_header = "#D7E2E0"
    ),
    nature_pastel = list(
      label = "Nature柔和粉蓝",
      group = c("Up-regulated" = "#D4A85B", "Down-regulated" = "#6FA0B3"),
      category = c("#4A5E91", "#6FA0B3", "#96C38D", "#D4A85B", "#A678A4", "#C9827B", "#8B9BC3", "#828282"),
      category_named = c(BP = "#4A5E91", CC = "#6FA0B3", MF = "#96C38D"),
      significance = c("#F7E9E4", "#EFCFC8", "#E2ACA5", "#C98280", "#AE5B65", "#8D3C52", "#682B43"),
      selected = "#A678A4",
      total = "#A5A5A5",
      rich = "#DBDCE6",
      rich_bg = "#F4F4F8",
      track_bg = "#EEEFF5",
      grid = "#D7D9E5",
      threshold = "#BE9B3B",
      table_header = "#DEE2EC"
    ),
    nature_contrast = list(
      label = "Nature高对比出版",
      group = c("Up-regulated" = "#8A629D", "Down-regulated" = "#B7832E"),
      category = c("#123E68", "#3E8A93", "#6E9441", "#8A629D", "#B7832E", "#A65064", "#3F6EA3", "#5E5E5E"),
      category_named = c(BP = "#123E68", CC = "#3E8A93", MF = "#6E9441"),
      significance = c("#F8E0D2", "#EEB797", "#E18A68", "#C95E4C", "#AD363C", "#881F34", "#62162A"),
      selected = "#8A629D",
      total = "#949494",
      rich = "#D0D0D0",
      rich_bg = "#F0F0F0",
      track_bg = "#E7E7E7",
      grid = "#CDCDCD",
      threshold = "#B7832E",
      table_header = "#D5DADF"
    ),
    low_saturation_1 = list(
      label = "低饱和度配色1",
      group = c("Up-regulated" = "#4F587D", "Down-regulated" = "#FFB07A"),
      category = c(
        "#4F587D", "#C68DC0", "#C2E0EE", "#A89CC9", "#D8C6EA",
        "#4A6FD3", "#6EA8E6", "#FFE5A3", "#FFB07A", "#FF7F7A",
        "#B7D8F7", "#A7E1F7", "#FFE0EC", "#FF9BC5"
      ),
      category_named = c(BP = "#4F587D", CC = "#6EA8E6", MF = "#FFB07A"),
      significance = grDevices::colorRampPalette(c("#FFE5A3", "#FFB07A", "#4F587D"))(7),
      selected = "#C68DC0", total = "#A89CC9", rich = "#D8C6EA",
      rich_bg = "#F7F3FA", track_bg = "#EEF3F8", grid = "#D8D7E3",
      threshold = "#FF7F7A", table_header = "#E2E5F0"
    ),
    low_saturation_2 = list(
      label = "低饱和度配色2",
      group = c("Up-regulated" = "#4D90FE", "Down-regulated" = "#FFB6D5"),
      category = c(
        "#FFD6E7", "#FFB6D5", "#F7A1C4", "#E6F3FF", "#CDEBFA",
        "#B3E5FC", "#9EDBF5", "#81D4FA", "#90CAF9", "#B0BEC5",
        "#A7C7E7", "#7FB3F0", "#4D90FE", "#E8F0FB", "#FCE4EC"
      ),
      category_named = c(BP = "#4D90FE", CC = "#81D4FA", MF = "#F7A1C4"),
      significance = grDevices::colorRampPalette(c("#E8F0FB", "#A7C7E7", "#4D90FE"))(7),
      selected = "#F7A1C4", total = "#B0BEC5", rich = "#CDEBFA",
      rich_bg = "#F5F9FD", track_bg = "#EEF5FA", grid = "#D6E2ED",
      threshold = "#FFB6D5", table_header = "#E1EDF7"
    ),
    low_saturation_3 = list(
      label = "低饱和度配色3",
      group = c("Up-regulated" = "#90A4AE", "Down-regulated" = "#F8BBD0"),
      category = c(
        "#D9F0FA", "#EDE7F6", "#C7D6E6", "#8FB7E3", "#FFD1E1",
        "#BDBDBD", "#D0D0D0", "#E5E5E5", "#F8BBD0", "#90A4AE",
        "#B3E5FC"
      ),
      category_named = c(BP = "#8FB7E3", CC = "#90A4AE", MF = "#F8BBD0"),
      significance = grDevices::colorRampPalette(c("#EDE7F6", "#F8BBD0", "#90A4AE"))(7),
      selected = "#8FB7E3", total = "#BDBDBD", rich = "#D0D0D0",
      rich_bg = "#F7F7F8", track_bg = "#F0F2F4", grid = "#D8DCE0",
      threshold = "#F8BBD0", table_header = "#E3E9EF"
    ),
    gidio = list(
      label = "基迪奥风格",
      group = c("Up-regulated" = "#76106F", "Down-regulated" = "#8088C5"),
      category = c("#F4C615", "#5EB6E8", "#B9E33F", "#8BC5EC", "#F0A23A", "#99D37E", "#C68AAE", "#9A9A9A"),
      category_named = c(BP = "#F4C615", CC = "#B9E33F", MF = "#5EB6E8"),
      significance = c("#F9DFD2", "#F6B79C", "#F38463", "#EF5E43", "#E9362C", "#C80F1D", "#9F0012"),
      selected = "#76106F",
      total = "#A3A3A3",
      rich = "#D8D8D8",
      rich_bg = "#EFEFEF",
      track_bg = "#ECECEC",
      grid = "#D0D0D0",
      threshold = "#F4C615",
      table_header = "#D8D8D8"
    ),
    okabe_ito = list(
      label = "Okabe–Ito色盲友好型",
      group = c("Up-regulated" = "#E69F00", "Down-regulated" = "#56B4E9"),
      category = c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7", "#56B4E9", "#F0E442", "#000000"),
      category_named = c(BP = "#0072B2", CC = "#009E73", MF = "#E69F00"),
      significance = grDevices::colorRampPalette(c("#FDEBDD", "#D55E00", "#7F2500"))(7),
      selected = "#CC79A7", total = "#777777", rich = "#D9D9D9",
      rich_bg = "#F3F3F3", track_bg = "#EEEEEE", grid = "#D5D5D5",
      threshold = "#E69F00", table_header = "#DCEAF3"
    ),
    lancet = list(
      label = "Lancet风格",
      group = c("Up-regulated" = "#42B540", "Down-regulated" = "#925E9F"),
      category = c("#00468B", "#ED0000", "#42B540", "#0099B4", "#925E9F", "#FDAF91", "#AD002A", "#ADB6B6", "#1B1919"),
      category_named = c(BP = "#00468B", CC = "#42B540", MF = "#ED0000"),
      significance = grDevices::colorRampPalette(c("#FDE8E8", "#ED0000", "#7A0015"))(7),
      selected = "#925E9F", total = "#ADB6B6", rich = "#D7DCDC",
      rich_bg = "#F1F3F3", track_bg = "#E9EDED", grid = "#CDD3D3",
      threshold = "#FDAF91", table_header = "#D9E3EC"
    ),
    jama = list(
      label = "JAMA风格",
      group = c("Up-regulated" = "#374E55", "Down-regulated" = "#DF8F44"),
      category = c("#374E55", "#DF8F44", "#00A1D5", "#B24745", "#79AF97", "#6A6599", "#80796B"),
      category_named = c(BP = "#374E55", CC = "#79AF97", MF = "#00A1D5"),
      significance = grDevices::colorRampPalette(c("#F7E9E4", "#B24745", "#612426"))(7),
      selected = "#6A6599", total = "#80796B", rich = "#D8D6D2",
      rich_bg = "#F2F1EF", track_bg = "#ECEAE7", grid = "#D2CFCA",
      threshold = "#DF8F44", table_header = "#DCE3E5"
    ),
    morandi = list(
      label = "莫兰迪风格",
      group = c("Up-regulated" = "#9C89B8", "Down-regulated" = "#43AA8B"),
      category = c("#577590", "#43AA8B", "#90BE6D", "#F9C74F", "#F9844A", "#F94144", "#9C89B8"),
      category_named = c(BP = "#577590", CC = "#90BE6D", MF = "#43AA8B"),
      significance = grDevices::colorRampPalette(c("#FCE8E4", "#F94144", "#8A2935"))(7),
      selected = "#9C89B8", total = "#8C8C8C", rich = "#D9D6DC",
      rich_bg = "#F3F1F4", track_bg = "#ECE9EE", grid = "#D4CFD7",
      threshold = "#F9C74F", table_header = "#DDE3E8"
    )
  )
}

get_enhanced_palette <- function(palette_id = "nature_classic") {
  registry <- enhanced_palette_registry()
  if (is.list(palette_id) && !is.null(palette_id$category)) {
    return(palette_id)
  }
  palette_id <- as.character(palette_id %||% "nature_classic")
  registry[[palette_id]] %||% registry[["nature_classic"]]
}

enhanced_palette_choices <- function() {
  registry <- enhanced_palette_registry()
  labels <- vapply(registry, function(x) x$label, character(1))
  stats::setNames(names(registry), labels)
}

hex_luminance <- function(color) {
  if (is.na(color) || color == "") {
    return(1)
  }
  rgb <- tryCatch(grDevices::col2rgb(color) / 255, error = function(e) matrix(c(1, 1, 1), ncol = 1))
  channel <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055) ^ 2.4)
  as.numeric(0.2126 * channel[1, ] + 0.7152 * channel[2, ] + 0.0722 * channel[3, ])
}

contrast_ratio <- function(color_a, color_b) {
  lum_a <- hex_luminance(color_a)
  lum_b <- hex_luminance(color_b)
  (max(lum_a, lum_b) + 0.05) / (min(lum_a, lum_b) + 0.05)
}

contrast_text_color <- function(fill, dark = "#000000", light = "#FFFFFF") {
  vapply(fill, function(color) {
    dark_ratio <- contrast_ratio(dark, color)
    light_ratio <- contrast_ratio(light, color)
    if (dark_ratio >= light_ratio) dark else light
  }, character(1), USE.NAMES = FALSE)
}

enhanced_group_palette <- get_enhanced_palette("nature_classic")$group
enhanced_category_palette <- get_enhanced_palette("nature_classic")$category

theme_nature_enrichment <- function(base_family = "Arial", base_size = 10) {
  theme_classic(base_family = base_family, base_size = base_size) +
    theme(
      axis.line = element_line(linewidth = 0.35, colour = "black"),
      axis.ticks = element_line(linewidth = 0.35, colour = "black"),
      legend.title = element_text(size = base_size - 0.2),
      legend.text = element_text(size = base_size - 0.8),
      strip.text = element_text(size = base_size - 0.2, face = "bold"),
      plot.title = element_text(size = base_size + 1, face = "bold", hjust = 0.5),
      panel.grid.major.y = element_line(linewidth = 0.2, colour = "#E6E6E6"),
      panel.grid.minor = element_blank()
    )
}

basic_plot_theme <- function(theme_name, base_family = "Arial", base_size = 12) {
  switch(
    theme_name,
    "nature" = theme_nature_enrichment(base_family = base_family, base_size = base_size),
    "bw" = theme_bw(base_family = base_family, base_size = base_size),
    "classic" = theme_classic(base_family = base_family, base_size = base_size),
    "minimal" = theme_minimal(base_family = base_family, base_size = base_size),
    "gray" = theme_gray(base_family = base_family, base_size = base_size),
    "light" = theme_light(base_family = base_family, base_size = base_size),
    "void" = theme_void(base_family = base_family, base_size = base_size),
    theme_nature_enrichment(base_family = base_family, base_size = base_size)
  )
}

get_category_colors <- function(categories, palette = get_enhanced_palette()) {
  palette <- get_enhanced_palette(palette)
  categories <- unique(as.character(categories[!is.na(categories) & categories != ""]))
  if (length(categories) == 0) {
    return(character())
  }
  colors <- rep(NA_character_, length(categories))
  named_colors <- palette$category_named %||% character()
  matched <- categories %in% names(named_colors)
  colors[matched] <- unname(named_colors[categories[matched]])
  colors[!matched] <- rep(palette$category, length.out = sum(!matched))
  stats::setNames(colors, categories)
}

format_class_label <- function(x) {
  label <- as.character(x)
  dplyr::recode(
    label,
    BP = "Biological Process",
    CC = "Cellular Component",
    MF = "Molecular Function",
    .default = label
  )
}

format_percent_axis <- function(x, denominator) {
  pct <- safe_numeric(x) / denominator * 100
  ifelse(
    is.na(pct),
    "",
    formatC(pct, format = "fg", digits = 3, drop0trailing = TRUE)
  )
}

format_percent_label <- function(x) {
  x <- safe_numeric(x)
  ifelse(
    is.na(x),
    "",
    formatC(x, format = "fg", digits = 3, drop0trailing = TRUE)
  )
}

nice_percent_breaks <- function(denominator, y_min, y_max, log_axis = FALSE) {
  if (!is.finite(denominator) || denominator <= 0 || !is.finite(y_max) || y_max <= 0) {
    return(waiver())
  }
  min_pct <- max(0, y_min / denominator * 100)
  max_pct <- y_max / denominator * 100
  if (!is.finite(max_pct) || max_pct <= 0) {
    return(waiver())
  }
  if (isTRUE(log_axis)) {
    lower_power <- floor(log10(max(min_pct, max_pct / 1e4, 1e-4)))
    upper_power <- ceiling(log10(max_pct))
    breaks <- 10^(lower_power:upper_power)
    breaks <- breaks[breaks >= min_pct * 0.999 & breaks <= max_pct * 1.001]
    if (length(breaks) == 0) {
      breaks <- pretty(c(min_pct, max_pct), n = 4)
      breaks <- breaks[breaks > 0 & breaks <= max_pct * 1.001]
    }
    return(breaks)
  }
  breaks <- pretty(c(0, max_pct), n = 5)
  breaks[breaks >= 0 & breaks <= max_pct * 1.001]
}

format_metric_label <- function(metric) {
  metric <- as.character(metric %||% "pvalue")
  dplyr::case_when(
    metric %in% c("pvalue", "p.value", "Pvalue", "PValue") ~ "Pvalue",
    metric %in% c("qvalue", "q.value", "Qvalue", "QValue") ~ "qvalue",
    metric %in% c("p.adjust", "padj", "FDR") ~ "FDR",
    TRUE ~ metric
  )
}

nice_axis_upper <- function(x) {
  x <- safe_numeric(x)[[1]]
  if (is.na(x) || !is.finite(x) || x <= 0) {
    return(1)
  }
  magnitude <- 10^floor(log10(x))
  multiplier <- x / magnitude
  nice_multiplier <- dplyr::case_when(
    multiplier <= 2 ~ 2,
    multiplier <= 5 ~ 5,
    TRUE ~ 10
  )
  nice_multiplier * magnitude
}

infer_gene_denominator <- function(df, fallback = NA_real_) {
  genes <- if ("GeneList" %in% names(df)) {
    unique(unlist(df$GeneList, use.names = FALSE))
  } else {
    character()
  }
  genes <- genes[!is.na(genes) & genes != ""]
  denom <- length(genes)
  if (denom > 0) {
    denom
  } else {
    fallback
  }
}

load_pathway2name <- function(path = "~/Rscripts/enrichment/pathway2name.csv") {
  expanded_path <- path.expand(path)
  if (!file.exists(expanded_path)) {
    return(data.frame(Pathway = character(), Name = character(), stringsAsFactors = FALSE))
  }
  tryCatch({
    readr::read_csv(expanded_path, show_col_types = FALSE)
  }, error = function(e) {
    data.frame(Pathway = character(), Name = character(), stringsAsFactors = FALSE)
  })
}

load_legacy_kegg_names <- function(path = "kegg_legacy_pathway_names.csv") {
  fallback <- data.frame(
    Pathway = "01058",
    Name = "Acridone alkaloid biosynthesis",
    Status = "retired",
    stringsAsFactors = FALSE
  )
  if (!file.exists(path)) {
    return(fallback)
  }
  out <- tryCatch(
    readr::read_csv(path, show_col_types = FALSE),
    error = function(e) fallback
  )
  if (!all(c("Pathway", "Name") %in% names(out))) {
    return(fallback)
  }
  out <- as.data.frame(out, stringsAsFactors = FALSE)
  if (!"Status" %in% names(out)) out$Status <- "legacy"
  out
}

safe_numeric <- function(x) {
  suppressWarnings(as.numeric(x))
}

safe_neg_log10 <- function(x) {
  x <- safe_numeric(x)
  positive_min <- suppressWarnings(min(x[x > 0], na.rm = TRUE))
  if (!is.finite(positive_min)) {
    positive_min <- 1
  }
  x[is.na(x) | x <= 0] <- positive_min / 10
  out <- -log10(x)
  out[!is.finite(out)] <- 0
  out
}

split_gene_ids <- function(x) {
  x <- paste(x %||% "", collapse = "/")
  genes <- unlist(strsplit(x, "[/;,|[:space:]]+", perl = TRUE), use.names = FALSE)
  unique(genes[!is.na(genes) & genes != ""])
}

parse_ratio_first <- function(x) {
  x <- as.character(x)
  first <- sub("/.*$", "", x)
  safe_numeric(first)
}

normalize_kegg_pathway_id <- function(x) {
  x <- as.character(x)
  digits <- stringr::str_extract(x, "\\d{5}")
  short_digits <- stringr::str_extract(x, "\\d{1,5}")
  short_digits <- ifelse(
    !is.na(short_digits),
    sprintf("%05d", suppressWarnings(as.integer(short_digits))),
    NA_character_
  )
  ifelse(is.na(digits), short_digits, digits)
}

format_kegg_display_id <- function(x) {
  code <- normalize_kegg_pathway_id(x)
  ifelse(is.na(code) | code == "", as.character(x), paste0("KO", code))
}

normalize_group_label <- function(x) {
  label <- tolower(trimws(as.character(x)))
  numeric_up <- label %in% c("1", "+1", "+")
  numeric_down <- label %in% c("-1", "-")
  label <- gsub("[_ -]", "", label)
  dplyr::case_when(
    numeric_up ~ "Up-regulated",
    numeric_down ~ "Down-regulated",
    label %in% c("up", "upregulated", "upreg", "u", "1", "+", "increase", "increased", "high", "上调") ~ "Up-regulated",
    label %in% c("down", "downregulated", "downreg", "d", "-1", "-", "decrease", "decreased", "low", "下调") ~ "Down-regulated",
    TRUE ~ NA_character_
  )
}


extract_uploaded_gene_ids <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  if (ncol(df) == 0) stop("上传文件没有可读取的列")

  normalized_names <- gsub("[^a-z0-9]+", "", tolower(names(df)))
  gene_candidates <- c("geneid", "gene", "id")
  gene_col <- match(gene_candidates, normalized_names, nomatch = 0)
  gene_col <- gene_col[gene_col > 0][1]
  if (is.na(gene_col)) gene_col <- 1L

  direction_candidates <- c("regulation", "direction", "degstatus", "significance", "group")
  direction_col <- match(direction_candidates, normalized_names, nomatch = 0)
  direction_col <- direction_col[direction_col > 0][1]
  raw_gene_ids <- trimws(as.character(df[[gene_col]]))
  valid_raw_gene_ids <- raw_gene_ids[!is.na(raw_gene_ids) & raw_gene_ids != ""]
  keep <- rep(TRUE, nrow(df))
  direction_filtered <- FALSE
  direction_name <- NULL
  excluded_count <- 0L
  up_count <- NA_integer_
  down_count <- NA_integer_
  group_mapping <- NULL

  if (!is.na(direction_col)) {
    raw_direction <- trimws(as.character(df[[direction_col]]))
    normalized_direction <- normalize_group_label(raw_direction)
    ns_marker <- tolower(gsub("[_ -]", "", raw_direction)) %in%
      c("ns", "nonsignificant", "notsignificant", "nochange", "unchanged")
    if (any(!is.na(normalized_direction)) || any(ns_marker, na.rm = TRUE)) {
      keep <- !is.na(normalized_direction)
      direction_filtered <- TRUE
      direction_name <- names(df)[[direction_col]]
      excluded_count <- sum(!keep)
      up_count <- sum(normalized_direction == "Up-regulated", na.rm = TRUE)
      group_mapping <- data.frame(
        gene_id = trimws(as.character(df[[gene_col]][keep])),
        group = normalized_direction[keep],
        stringsAsFactors = FALSE
      )
      group_mapping <- group_mapping[
        !is.na(group_mapping$gene_id) & group_mapping$gene_id != "",
        , drop = FALSE
      ]
      conflicts <- group_mapping %>%
        dplyr::distinct(gene_id, group) %>%
        dplyr::count(gene_id, name = "n_groups") %>%
        dplyr::filter(n_groups > 1)
      if (nrow(conflicts) > 0) {
        stop(paste0(
          "以下基因同时被标记为Up和Down：",
          paste(head(conflicts$gene_id, 8), collapse = ", "),
          ifelse(nrow(conflicts) > 8, "...", "")
        ))
      }
      group_mapping <- dplyr::distinct(group_mapping, gene_id, .keep_all = TRUE)
      down_count <- sum(normalized_direction == "Down-regulated", na.rm = TRUE)
    }
  }

  list(
    gene_ids = as.character(df[[gene_col]][keep]),
    input_row_count = nrow(df),
    input_unique_count = length(unique(valid_raw_gene_ids)),
    gene_column = names(df)[[gene_col]],
    direction_column = direction_name,
    direction_filtered = direction_filtered,
    excluded_count = excluded_count,
    up_count = up_count,
    down_count = down_count,
    group_mapping = group_mapping
  )
}
read_group_mapping <- function(upload) {
  if (is.null(upload)) {
    return(NULL)
  }

  ext <- tolower(tools::file_ext(upload$name))
  df <- switch(
    ext,
    "csv" = readr::read_csv(upload$datapath, show_col_types = FALSE),
    "tsv" = readr::read_tsv(upload$datapath, show_col_types = FALSE),
    "txt" = readr::read_tsv(upload$datapath, show_col_types = FALSE),
    "xls" = readxl::read_excel(upload$datapath),
    "xlsx" = readxl::read_excel(upload$datapath),
    stop("分组文件仅支持 csv、tsv、xls、xlsx")
  )

  names_lower <- tolower(names(df))
  gene_col <- which(names_lower %in% c("gene_id", "geneid", "gene", "id"))[1]
  group_col <- which(names_lower %in% c("group", "direction", "regulation", "type"))[1]

  if (is.na(gene_col) || is.na(group_col)) {
    stop("分组文件必须包含 gene_id 和 group 两列")
  }

  out <- data.frame(
    gene_id = trimws(as.character(df[[gene_col]])),
    group = normalize_group_label(df[[group_col]]),
    stringsAsFactors = FALSE
  )
  out <- out[!is.na(out$gene_id) & out$gene_id != "" & !is.na(out$group), ]
  conflicts <- out %>%
    dplyr::distinct(gene_id, group) %>%
    dplyr::count(gene_id, name = "n_groups") %>%
    dplyr::filter(n_groups > 1)
  if (nrow(conflicts) > 0) {
    stop(paste0(
      "分组文件中以下基因同时被标记为Up和Down：",
      paste(head(conflicts$gene_id, 8), collapse = ", "),
      ifelse(nrow(conflicts) > 8, "...", "")
    ))
  }
  out <- dplyr::distinct(out, gene_id, .keep_all = TRUE)

  if (nrow(out) == 0) {
    stop("分组文件中未读取到有效的上调/下调记录")
  }

  out
}

add_enrichment_basics <- function(df, analysis_type) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  if (!"ID" %in% names(df)) {
    stop("富集结果缺少 ID 列")
  }

  if (!"Description" %in% names(df)) {
    df$Description <- df$ID
  }

  if (analysis_type == "go") {
    if ("ONTOLOGY" %in% names(df) && !"Ontology" %in% names(df)) {
      df$Ontology <- df$ONTOLOGY
    }
    if (!"Ontology" %in% names(df)) {
      df$Ontology <- "GO"
    }
    df$ClassI <- df$Ontology
    df$Category <- df$Ontology
    df$CategoryID <- df$Ontology
    df$DisplayName <- df$Description
    df$DisplayID <- df$ID
  } else {
    df$PathwayCode <- normalize_kegg_pathway_id(df$ID)
    df$DisplayID <- format_kegg_display_id(df$ID)
    if ("PathwayName" %in% names(df)) {
      df$DisplayName <- ifelse(is.na(df$PathwayName) | df$PathwayName == "", df$Description, df$PathwayName)
    } else {
      df$DisplayName <- df$Description
    }
    df$ClassI <- "KEGG"
    df$Category <- "Unclassified"
    df$CategoryID <- "Unclassified"
  }

  if (!"geneID" %in% names(df)) {
    df$geneID <- ""
  }

  df$GeneList <- I(lapply(df$geneID, split_gene_ids))

  if (!"Count" %in% names(df)) {
    df$Count <- lengths(df$GeneList)
  }
  df$Count <- safe_numeric(df$Count)
  df$Count[is.na(df$Count)] <- lengths(df$GeneList)[is.na(df$Count)]

  bg_first <- if ("BgRatio" %in% names(df)) parse_ratio_first(df$BgRatio) else NA_real_
  df$BgCount <- bg_first
  df$BgCount[is.na(df$BgCount) | !is.finite(df$BgCount) | df$BgCount <= 0] <- df$Count[is.na(df$BgCount) | !is.finite(df$BgCount) | df$BgCount <= 0]
  df$RichFactor <- ifelse(!is.na(bg_first) & bg_first > 0, df$Count / bg_first, NA_real_)
  df$RichFactor[is.na(df$RichFactor) | !is.finite(df$RichFactor)] <- df$Count[is.na(df$RichFactor) | !is.finite(df$RichFactor)] / max(df$Count, na.rm = TRUE)
  df$RichFactor <- pmin(pmax(df$RichFactor, 0), 1)

  df
}

go_parent_ids <- function(x) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) {
    return(character())
  }
  ids <- if (!is.null(names(x)) && any(names(x) != "")) names(x) else as.character(x)
  ids[grepl("^GO:", ids)]
}

.go_level2_lookup_cache <- new.env(parent = emptyenv())

go_level2_lookup <- function(go_ids, ontologies, descriptions) {
  cache_key <- NULL
  if (requireNamespace("digest", quietly = TRUE)) {
    cache_payload <- paste(go_ids, ontologies, descriptions, sep = "\r", collapse = "\n")
    cache_key <- digest::digest(cache_payload, algo = "xxhash64")
  }
  if (!is.null(cache_key) && exists(cache_key, envir = .go_level2_lookup_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .go_level2_lookup_cache, inherits = FALSE))
  }

  result <- data.frame(
    ID = go_ids,
    Level2ID = go_ids,
    Level2Name = descriptions,
    stringsAsFactors = FALSE
  )

  if (!requireNamespace("GO.db", quietly = TRUE) || !requireNamespace("AnnotationDbi", quietly = TRUE)) {
    return(result)
  }

  parent_maps <- list(
    BP = tryCatch(as.list(GO.db::GOBPPARENTS), error = function(e) list()),
    MF = tryCatch(as.list(GO.db::GOMFPARENTS), error = function(e) list()),
    CC = tryCatch(as.list(GO.db::GOCCPARENTS), error = function(e) list())
  )
  ancestor_maps <- list(
    BP = tryCatch(as.list(GO.db::GOBPANCESTOR), error = function(e) list()),
    MF = tryCatch(as.list(GO.db::GOMFANCESTOR), error = function(e) list()),
    CC = tryCatch(as.list(GO.db::GOCCANCESTOR), error = function(e) list())
  )
  roots <- c(BP = "GO:0008150", MF = "GO:0003674", CC = "GO:0005575")

  for (i in seq_along(go_ids)) {
    ont <- as.character(ontologies[[i]])
    if (!ont %in% names(roots)) {
      next
    }

    parents <- parent_maps[[ont]]
    ancestors <- ancestor_maps[[ont]]
    go_id <- go_ids[[i]]
    candidate_ids <- unique(c(go_id, go_parent_ids(ancestors[[go_id]])))
    level2_candidates <- candidate_ids[vapply(
      candidate_ids,
      function(candidate_id) roots[[ont]] %in% go_parent_ids(parents[[candidate_id]]),
      logical(1)
    )]

    if (length(level2_candidates) > 0) {
      result$Level2ID[[i]] <- level2_candidates[[1]]
    }
  }

  term_table <- tryCatch({
    AnnotationDbi::select(
      GO.db::GO.db,
      keys = unique(result$Level2ID),
      columns = c("TERM"),
      keytype = "GOID"
    )
  }, error = function(e) NULL)

  if (!is.null(term_table) && nrow(term_table) > 0) {
    result$Level2Name <- term_table$TERM[match(result$Level2ID, term_table$GOID)]
    result$Level2Name[is.na(result$Level2Name)] <- descriptions[is.na(result$Level2Name)]
  }

  if (!is.null(cache_key)) {
    assign(cache_key, result, envir = .go_level2_lookup_cache)
  }
  result
}

apply_go_level2 <- function(df) {
  lookup <- go_level2_lookup(df$ID, df$Ontology, df$Description)
  df$CategoryID <- lookup$Level2ID
  df$Category <- lookup$Level2Name
  df$DisplayName <- df$Description
  df
}

parse_kegg_brite_children <- function(node, class1 = NA_character_, class2 = NA_character_) {
  if (is.null(node$children)) {
    name <- node$name %||% ""
    pathway_code <- stringr::str_extract(name, "^\\d{5}")
    pathway_name <- trimws(sub("^\\d{5}\\s+", "", name))
    if (!is.na(pathway_code)) {
      return(data.frame(
        PathwayCode = pathway_code,
        PathwayName = pathway_name,
        ClassI = class1,
        ClassII = class2,
        stringsAsFactors = FALSE
      ))
    }
    return(data.frame())
  }

  rows <- lapply(node$children, function(child) {
    if (is.na(class1)) {
      parse_kegg_brite_children(child, child$name, NA_character_)
    } else if (is.na(class2)) {
      parse_kegg_brite_children(child, class1, child$name)
    } else {
      parse_kegg_brite_children(child, class1, class2)
    }
  })
  dplyr::bind_rows(rows)
}

load_kegg_brite_class <- function() {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("缺少 jsonlite 包，无法加载 KEGG BRITE 分类")
  }

  cache_dir <- file.path(tools::R_user_dir("EnrichmentAnalysis", "cache"), "kegg")
  cache_file <- file.path(cache_dir, "br08901.rds")

  read_cached_brite <- function() {
    if (!file.exists(cache_file)) {
      return(NULL)
    }
    cached <- tryCatch(readRDS(cache_file), error = function(e) NULL)
    if (is.data.frame(cached) && nrow(cached) > 0) cached else NULL
  }

  cached <- read_cached_brite()
  brite_json <- tryCatch(
    jsonlite::fromJSON("https://rest.kegg.jp/get/br:br08901/json", simplifyVector = FALSE),
    error = function(e) {
      if (!is.null(cached)) {
        return(NULL)
      }
      stop("未能从 KEGG REST 读取 BRITE br08901，且本地没有可用缓存：", e$message)
    }
  )

  if (is.null(brite_json)) {
    return(cached)
  }

  out <- parse_kegg_brite_children(brite_json)
  out <- dplyr::distinct(out, PathwayCode, .keep_all = TRUE)
  if (nrow(out) == 0) {
    if (!is.null(cached)) {
      return(cached)
    }
    stop("未能从 KEGG BRITE br08901 读取到 pathway 分类")
  }
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  tryCatch(saveRDS(out, cache_file), error = function(e) NULL)
  out
}

apply_kegg_class <- function(df, kegg_class) {
  df$PathwayCode <- normalize_kegg_pathway_id(df$ID)
  df$DisplayID <- format_kegg_display_id(df$ID)
  matched <- kegg_class[match(df$PathwayCode, kegg_class$PathwayCode), ]
  df$ClassI <- matched$ClassI
  df$Category <- matched$ClassII
  df$CategoryID <- matched$ClassII
  df$DisplayName <- ifelse(
    !is.na(matched$PathwayName) & matched$PathwayName != "",
    matched$PathwayName,
    df$DisplayName
  )
  df$ClassI[is.na(df$ClassI) | df$ClassI == ""] <- "Unclassified"
  df$Category[is.na(df$Category) | df$Category == ""] <- "Unclassified"
  df$CategoryID[is.na(df$CategoryID) | df$CategoryID == ""] <- "Unclassified"
  df
}

prepare_kegg_metadata <- function(df, kegg_class = NULL, local_names = NULL,
                                  legacy_names = NULL) {
  df <- add_enrichment_basics(df, "kegg")
  df$PathwayNameStatus <- NA_character_
  if (!is.null(kegg_class) && is.data.frame(kegg_class) && nrow(kegg_class) > 0) {
    df <- apply_kegg_class(df, kegg_class)
  }

  if (!is.null(local_names) && is.data.frame(local_names) &&
      nrow(local_names) > 0 && all(c("Pathway", "Name") %in% names(local_names))) {
    local_codes <- normalize_kegg_pathway_id(local_names$Pathway)
    local_match <- as.character(local_names$Name[match(df$PathwayCode, local_codes)])
    raw_id <- as.character(df$ID)
    unresolved <- is.na(df$DisplayName) | df$DisplayName == "" |
      df$DisplayName == raw_id | df$DisplayName == df$PathwayCode |
      df$DisplayName == df$DisplayID
    can_fill <- unresolved & !is.na(local_match) & local_match != ""
    df$DisplayName[can_fill] <- local_match[can_fill]
  }

  if (!is.null(legacy_names) && is.data.frame(legacy_names) &&
      nrow(legacy_names) > 0 && all(c("Pathway", "Name") %in% names(legacy_names))) {
    legacy_codes <- normalize_kegg_pathway_id(legacy_names$Pathway)
    legacy_match <- as.character(legacy_names$Name[match(df$PathwayCode, legacy_codes)])
    raw_id <- as.character(df$ID)
    unresolved <- is.na(df$DisplayName) | df$DisplayName == "" |
      df$DisplayName == raw_id | df$DisplayName == df$PathwayCode |
      df$DisplayName == df$DisplayID
    can_fill <- unresolved & !is.na(legacy_match) & legacy_match != ""
    df$DisplayName[can_fill] <- legacy_match[can_fill]
    legacy_status <- if ("Status" %in% names(legacy_names)) {
      as.character(legacy_names$Status[match(df$PathwayCode, legacy_codes)])
    } else {
      rep("legacy", nrow(df))
    }
    df$PathwayNameStatus[can_fill] <- ifelse(
      is.na(legacy_status[can_fill]) | legacy_status[can_fill] == "",
      "legacy",
      legacy_status[can_fill]
    )
  }

  raw_id <- as.character(df$ID)
  unresolved <- is.na(df$DisplayName) | df$DisplayName == "" |
    df$DisplayName == raw_id | df$DisplayName == df$PathwayCode |
    df$DisplayName == df$DisplayID
  df$DisplayName[unresolved] <- df$DisplayID[unresolved]
  df
}

classify_plant_kegg_pathways <- function(df, kegg_class = NULL, local_names = NULL,
                                         legacy_names = NULL) {
  metadata_complete <- !is.null(kegg_class) && is.data.frame(kegg_class) && nrow(kegg_class) > 0
  out <- prepare_kegg_metadata(
    df,
    kegg_class = kegg_class,
    local_names = local_names,
    legacy_names = legacy_names
  )
  pathway_name <- as.character(out$DisplayName %||% out$Description %||% out$ID)
  pathway_name[is.na(pathway_name)] <- ""
  class_i <- as.character(out$ClassI %||% rep("Unclassified", nrow(out)))
  class_i[is.na(class_i) | class_i == ""] <- "Unclassified"

  plant_override <- grepl("\\bplant\\b", pathway_name, ignore.case = TRUE, perl = TRUE)
  excluded_class <- class_i %in% c("Human Diseases", "Drug Development")
  organism_pattern <- paste0(
    "\\b(human|animal|fly|drosophila|worm|caenorhabditis|mouse|rat|mammal|vertebrate)\\b"
  )
  excluded_organism <- grepl(organism_pattern, pathway_name, ignore.case = TRUE, perl = TRUE)
  excluded <- !plant_override & (excluded_class | excluded_organism)

  reason <- rep("", nrow(out))
  reason[excluded_class & class_i == "Human Diseases"] <- "KEGG BRITE Class I: Human Diseases"
  reason[excluded_class & class_i == "Drug Development"] <- "KEGG BRITE Class I: Drug Development"
  organism_only <- excluded_organism & !excluded_class
  reason[organism_only] <- "通路名称明确标注非植物物种"
  both <- excluded_organism & excluded_class
  reason[both] <- paste0(reason[both], "；名称明确标注非植物物种")

  out$PlantFilterStatus <- ifelse(excluded, "Excluded", "Kept")
  out$PlantFilterReason <- reason
  attr(out, "plant_filter_metadata_complete") <- metadata_complete
  out
}

plant_kegg_filter_state <- function(df, kegg_class = NULL, local_names = NULL,
                                    legacy_names = NULL) {
  classified <- classify_plant_kegg_pathways(df, kegg_class, local_names, legacy_names)
  excluded <- classified[classified$PlantFilterStatus == "Excluded", , drop = FALSE]
  kept_ids <- classified$ID[classified$PlantFilterStatus == "Kept"]
  raw_df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  filtered <- raw_df[raw_df$ID %in% kept_ids, , drop = FALSE]
  list(
    raw = raw_df,
    filtered = filtered,
    classified = classified,
    excluded = excluded,
    metadata_complete = isTRUE(attr(classified, "plant_filter_metadata_complete"))
  )
}

layout_density_warning <- function(plot_type, n_terms, width, height,
                                   base_size = 12, outer_size = 12) {
  n_terms <- max(0, safe_numeric(n_terms %||% 0))
  width <- max(1, safe_numeric(width %||% 13))
  height <- max(1, safe_numeric(height %||% 10))
  base_size <- max(1, safe_numeric(base_size %||% 12))
  outer_size <- max(1, safe_numeric(outer_size %||% 12))
  risk <- switch(
    plot_type,
    "circos" = n_terms > 28 || n_terms * outer_size / (min(width, height) * 72) > 0.38,
    "difference_bubble" = n_terms > 24 || n_terms * base_size / (height * 72) > 0.56,
    "category_bar" = n_terms > 36 || n_terms * base_size / (width * 72) > 0.56,
    "basic" = n_terms > 30 || n_terms * base_size / (height * 72) > 0.62,
    FALSE
  )
  if (!isTRUE(risk)) return(NULL)
  "当前画布、条目数和字号组合较密集；图表仍会生成，建议增大图片尺寸、减少Top N或降低字号以获得最佳可读性。"
}

get_kegg_term2gene <- function(orgdb, preferred_keytype = NULL) {
  available_keytypes <- AnnotationDbi::keytypes(orgdb)
  available_columns <- AnnotationDbi::columns(orgdb)

  if ("GID" %in% available_keytypes && "KEGG_pathway" %in% available_columns) {
    gene_keytype <- "GID"
    gene_column <- "GID"
    pathway_column <- "KEGG_pathway"
  } else if ("PATH" %in% available_columns) {
    keytype_candidates <- unique(c(
      preferred_keytype,
      "SYMBOL",
      "ENTREZID",
      "GENEID",
      "GID",
      available_keytypes
    ))
    gene_keytype <- keytype_candidates[keytype_candidates %in% available_keytypes][[1]]
    gene_column <- gene_keytype
    pathway_column <- "PATH"
  } else {
    stop("该注释数据库中未发现 KEGG_pathway 或 PATH 通路注释列")
  }

  all_keys <- AnnotationDbi::keys(orgdb, keytype = gene_keytype)
  all_keys <- unique(all_keys[!is.na(all_keys) & all_keys != ""])
  if (length(all_keys) == 0) {
    stop(paste0("该注释数据库中未读取到 ", gene_keytype, " 类型的基因ID"))
  }

  kegg_anno <- AnnotationDbi::select(
    orgdb,
    keys = all_keys,
    columns = unique(c(gene_column, pathway_column)),
    keytype = gene_keytype
  )

  kegg_anno <- as.data.frame(kegg_anno, stringsAsFactors = FALSE)
  term2gene <- data.frame(
    KEGG_pathway = normalize_kegg_pathway_id(kegg_anno[[pathway_column]]),
    gene_id = as.character(kegg_anno[[gene_column]]),
    stringsAsFactors = FALSE
  )
  term2gene <- term2gene[
    !is.na(term2gene$KEGG_pathway) & term2gene$KEGG_pathway != "" &
      !is.na(term2gene$gene_id) & term2gene$gene_id != "",
  ]
  term2gene <- dplyr::distinct(term2gene)

  if (nrow(term2gene) == 0) {
    stop("该注释数据库中未读取到有效的 KEGG 通路注释")
  }

  list(
    term2gene = term2gene,
    gene_keytype = gene_keytype,
    gene_column = gene_column,
    pathway_column = pathway_column
  )
}

add_group_stats <- function(df, group_df = NULL) {
  df$UpCount <- NA_integer_
  df$DownCount <- NA_integer_
  df$GroupedCount <- NA_integer_
  df$DirectionScore <- NA_real_

  if (is.null(group_df)) {
    return(df)
  }

  groups <- stats::setNames(group_df$group, group_df$gene_id)
  counts <- lapply(df$GeneList, function(genes) {
    matched <- groups[genes]
    matched <- matched[!is.na(matched)]
    up <- sum(matched == "Up-regulated")
    down <- sum(matched == "Down-regulated")
    total <- up + down
    score <- if (total > 0) (up - down) / total else NA_real_
    c(up = up, down = down, total = total, score = score)
  })

  count_mat <- do.call(rbind, counts)
  df$UpCount <- as.integer(count_mat[, "up"])
  df$DownCount <- as.integer(count_mat[, "down"])
  df$GroupedCount <- as.integer(count_mat[, "total"])
  df$DirectionScore <- as.numeric(count_mat[, "score"])
  df
}

make_enhanced_term_label <- function(df, mode = "name") {
  ids <- as.character(df$DisplayID %||% df$ID %||% "")
  names <- as.character(df$DisplayName %||% df$Description %||% ids)
  names[is.na(names) | names == ""] <- ids[is.na(names) | names == ""]
  out <- switch(
    mode,
    "id" = ids,
    "id_name" = ifelse(names == ids, ids, paste0(ids, " [", names, "]")),
    names
  )
  out[is.na(out) | out == ""] <- ids[is.na(out) | out == ""]
  out
}

make_category_label <- function(df, mode = "name") {
  ids <- as.character(df$CategoryID %||% df$Category)
  names <- as.character(df$Category %||% ids)
  ids[is.na(ids) | ids == ""] <- names[is.na(ids) | ids == ""]
  names[is.na(names) | names == ""] <- ids[is.na(names) | names == ""]
  out <- switch(
    mode,
    "id" = ids,
    "id_name" = ifelse(ids == names, names, paste0(ids, " [", names, "]")),
    names
  )
  out[is.na(out) | out == ""] <- names[is.na(out) | out == ""]
  out
}

measure_text_width_pt <- function(text, size, fonts = register_plot_fonts()) {
  text <- as.character(text %||% "")
  family <- font_family_for_text(text, fonts)[[1]]
  widths <- tryCatch(
    systemfonts::string_width(text, family = family, size = size, res = 72),
    error = function(e) nchar(text, type = "width") * size * 0.55
  )
  as.numeric(widths)
}

wrap_label_to_width <- function(label, max_width_pt, size, fonts = register_plot_fonts()) {
  label <- as.character(label %||% "")
  if (!nzchar(label) || measure_text_width_pt(label, size, fonts) <= max_width_pt) {
    return(label)
  }
  words <- strsplit(label, "\\s+", perl = TRUE)[[1]]
  if (length(words) <= 1) {
    measured <- max(measure_text_width_pt(label, size, fonts), 1)
    chars <- max(4, floor(nchar(label, type = "width") * max_width_pt / measured))
    return(stringr::str_wrap(label, width = chars))
  }
  lines <- character()
  current <- ""
  for (word in words) {
    candidate <- if (nzchar(current)) paste(current, word) else word
    if (nzchar(current) && measure_text_width_pt(candidate, size, fonts) > max_width_pt) {
      lines <- c(lines, current)
      current <- word
    } else {
      current <- candidate
    }
  }
  paste(c(lines, current), collapse = "\n")
}

format_bar_axis_label <- function(x, max_width_pt, label_size, fonts = register_plot_fonts()) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  vapply(
    x,
    wrap_label_to_width,
    character(1),
    max_width_pt = max_width_pt,
    size = label_size,
    fonts = fonts
  )
}

format_bubble_table_description <- function(x, width = 72) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  vapply(
    x,
    function(label) {
      if (nchar(label, type = "width") <= width) {
        label
      } else {
        stringr::str_wrap(label, width = width)
      }
    },
    character(1)
  )
}

filter_enhanced_terms <- function(df, filter_options = c("threshold", "top_n"), metric = "qvalue",
                                  threshold = 0.05, top_n = 20, top_by = "metric",
                                  keep_terms = NULL, hidden_terms = NULL) {
  filter_options <- filter_options %||% character()
  if (!is.null(hidden_terms) && length(hidden_terms) > 0) {
    df <- df[!df$ID %in% hidden_terms, ]
  }
  if (!is.null(keep_terms)) {
    df <- df[df$ID %in% keep_terms, ]
  }

  metric_values <- if (metric %in% names(df)) {
    safe_numeric(df[[metric]])
  } else if (metric == "qvalue" && "p.adjust" %in% names(df)) {
    safe_numeric(df$p.adjust)
  } else if ("pvalue" %in% names(df)) {
    safe_numeric(df$pvalue)
  } else {
    safe_numeric(df$p.adjust)
  }
  if (all(is.na(metric_values)) && "p.adjust" %in% names(df)) {
    metric_values <- safe_numeric(df$p.adjust)
  }
  df$.metric_value <- metric_values

  if ("threshold" %in% filter_options) {
    df <- df[!is.na(df$.metric_value) & df$.metric_value < threshold, ]
  }

  if (top_by == "count") {
    df <- dplyr::arrange(df, dplyr::desc(Count), .metric_value)
  } else {
    df <- dplyr::arrange(df, .metric_value)
  }

  filter_note <- NULL
  if ("top_n" %in% filter_options) {
    top_n <- max(1, as.integer(top_n %||% 20))
    before_top_n <- nrow(df)
    if (before_top_n > top_n) {
      df <- dplyr::slice_head(df, n = top_n)
    } else {
      filter_note <- paste0(
        "当前筛选后剩余 ", before_top_n,
        " 个条目，不超过 Top ", top_n, "，已显示全部条目。"
      )
    }
  }

  df$Significance <- safe_neg_log10(df$.metric_value)
  df <- dplyr::select(df, -dplyr::any_of(".metric_value"))
  attr(df, "filter_note") <- filter_note
  df
}

enhanced_term_picker_state <- function(source_df, filter_options = c("threshold", "top_n"),
                                       metric = "qvalue", threshold = 0.05,
                                       top_n = 20, top_by = "metric",
                                       previous_hidden = character(),
                                       previous_choices = character(),
                                       current_selection = NULL,
                                       reset = FALSE) {
  if (!"TermLabel" %in% names(source_df)) {
    source_df$TermLabel <- make_enhanced_term_label(source_df, "name")
  }

  base_candidates <- filter_enhanced_terms(
    source_df,
    filter_options = filter_options,
    metric = metric,
    threshold = threshold,
    top_n = top_n,
    top_by = top_by,
    keep_terms = NULL,
    hidden_terms = NULL
  )

  hidden_terms <- previous_hidden %||% character()
  previous_choices <- previous_choices %||% character()
  if (isTRUE(reset)) {
    hidden_terms <- character()
    previous_choices <- character()
  } else if (!is.null(current_selection) && length(previous_choices) > 0) {
    newly_hidden <- setdiff(previous_choices, current_selection)
    hidden_terms <- setdiff(union(hidden_terms, newly_hidden), current_selection)
  }
  hidden_terms <- intersect(hidden_terms, source_df$ID)

  visible_candidates <- filter_enhanced_terms(
    source_df,
    filter_options = filter_options,
    metric = metric,
    threshold = threshold,
    top_n = top_n,
    top_by = top_by,
    keep_terms = NULL,
    hidden_terms = hidden_terms
  )
  hidden_choices <- hidden_terms
  choice_ids <- unique(c(visible_candidates$ID, hidden_choices))
  labels <- source_df$TermLabel[match(choice_ids, source_df$ID)]
  labels[is.na(labels) | labels == ""] <- choice_ids[is.na(labels) | labels == ""]

  list(
    choices = stats::setNames(choice_ids, labels),
    selected = visible_candidates$ID,
    hidden = hidden_terms,
    choice_ids = choice_ids,
    base_candidates = base_candidates,
    visible_candidates = visible_candidates
  )
}

filter_enhanced_terms_legacy <- function(df, mode, metric, threshold, top_n, top_by, hidden_terms) {
  if (mode == "threshold") {
    options <- "threshold"
  } else if (mode == "top_n") {
    options <- "top_n"
  } else {
    options <- character()
  }
  keep_terms <- NULL
  if (identical(mode, "all") && length(hidden_terms) > 0) {
    keep_terms <- setdiff(df$ID, hidden_terms)
  }
  filter_enhanced_terms(
    df,
    filter_options = options,
    metric = metric,
    threshold = threshold,
    top_n = top_n,
    top_by = top_by,
    keep_terms = keep_terms,
    hidden_terms = if (identical(mode, "all")) hidden_terms else NULL
  )
}

layout_category_bars <- function(bar_df, label_mode = "name") {
  order_df <- bar_df %>%
    dplyr::mutate(CategoryAxisLabel = make_category_label(., label_mode)) %>%
    dplyr::group_by(ClassI, Category, CategoryID, CategoryAxisLabel) %>%
    dplyr::summarise(MaxCount = max(Count, na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(ClassI, dplyr::desc(MaxCount), CategoryAxisLabel)

  gap_width <- 0.45
  group_pad <- 0.55
  x_positions <- numeric(nrow(order_df))
  group_rows <- list()
  cursor <- 1
  for (class_name in unique(order_df$ClassI)) {
    idx <- which(order_df$ClassI == class_name)
    x_positions[idx] <- seq(cursor, length.out = length(idx))
    group_rows[[length(group_rows) + 1]] <- data.frame(
      ClassI = class_name,
      xmin = min(x_positions[idx]) - group_pad,
      xmax = max(x_positions[idx]) + group_pad,
      xmid = mean(range(x_positions[idx])),
      stringsAsFactors = FALSE
    )
    cursor <- max(x_positions[idx]) + gap_width + 1
  }
  order_df$X <- x_positions
  group_df <- dplyr::bind_rows(group_rows)
  separators <- if (nrow(group_df) > 1) {
    data.frame(x = head(group_df$xmax, -1))
  } else {
    data.frame(x = numeric())
  }

  bar_df <- bar_df %>%
    dplyr::left_join(
      dplyr::select(order_df, ClassI, Category, CategoryID, X, CategoryAxisLabel),
      by = c("ClassI", "Category", "CategoryID")
    )
  n_axis_labels <- nrow(order_df)
  class_raw_label <- format_class_label(group_df$ClassI)
  class_span <- group_df$xmax - group_df$xmin
  is_go_layout <- all(group_df$ClassI %in% c("BP", "MF", "CC"))
  class_wrap_width <- if (is_go_layout) {
    dplyr::case_when(
      class_span <= 2.2 ~ 24,
      class_span <= 3.5 ~ 26,
      TRUE ~ 30
    )
  } else {
    dplyr::case_when(
      class_span <= 2.2 ~ 16,
      class_span <= 3.5 ~ 22,
      TRUE ~ 28
    )
  }
  group_df$ClassLabel <- mapply(
    function(label, width) stringr::str_wrap(label, width = width),
    class_raw_label,
    class_wrap_width,
    USE.NAMES = FALSE
  )
  group_df$ClassSizeScale <- if (is_go_layout) {
    1
  } else {
    dplyr::case_when(
      class_span <= 2.2 ~ 0.82,
      class_span <= 3.5 ~ 0.9,
      TRUE ~ 1
    )
  }

  list(bar_df = bar_df, order_df = order_df, group_df = group_df, separators = separators)
}

category_bar_bottom_grob <- function(order_df, group_layout, x_limits,
                                     label_angle = 60, label_size = 7.5,
                                     class_size = 10.8, bottom_height_in = 2.25,
                                     legend_items = NULL, font_family = "Arial") {
  x_range <- diff(x_limits)
  if (!is.finite(x_range) || x_range <= 0) {
    x_range <- max(order_df$X, na.rm = TRUE) - min(order_df$X, na.rm = TRUE)
  }
  if (!is.finite(x_range) || x_range <= 0) {
    x_range <- 1
  }
  x_to_npc <- function(x) {
    pmin(1, pmax(0, (x - x_limits[[1]]) / x_range))
  }

  frame_drop_mm <- min(44, max(32, bottom_height_in * 25.4 - 14))
  frame_shift_mm <- frame_drop_mm / tan(label_angle * pi / 180)
  top_y <- grid::unit(1, "npc")
  bottom_y <- top_y - grid::unit(frame_drop_mm, "mm")
  class_y <- bottom_y - grid::unit(5.0, "mm")

  x_left <- x_to_npc(min(group_layout$xmin, na.rm = TRUE))
  x_right <- x_to_npc(max(group_layout$xmax, na.rm = TRUE))
  boundary_x <- x_to_npc(c(group_layout$xmin[[1]], group_layout$xmax))
  label_x <- x_to_npc(order_df$X)
  class_x <- x_to_npc(group_layout$xmid)
  class_x_unit <- grid::unit(class_x, "npc") - grid::unit(frame_shift_mm, "mm")
  class_font_size <- class_size * (group_layout$ClassSizeScale %||% 1)
  tick_length_mm <- 2.2

  grobs <- list(
    grid::segmentsGrob(
      x0 = grid::unit(x_left, "npc") - grid::unit(frame_shift_mm, "mm"),
      x1 = grid::unit(x_right, "npc") - grid::unit(frame_shift_mm, "mm"),
      y0 = bottom_y,
      y1 = bottom_y,
      gp = grid::gpar(col = "black", lwd = 0.7)
    ),
    grid::segmentsGrob(
      x0 = grid::unit(boundary_x, "npc"),
      x1 = grid::unit(boundary_x, "npc") - grid::unit(frame_shift_mm, "mm"),
      y0 = top_y,
      y1 = bottom_y,
      gp = grid::gpar(col = "black", lwd = 0.7)
    ),
    grid::segmentsGrob(
      x0 = grid::unit(label_x, "npc"),
      x1 = grid::unit(label_x, "npc"),
      y0 = top_y,
      y1 = top_y - grid::unit(tick_length_mm, "mm"),
      gp = grid::gpar(col = "black", lwd = 0.35)
    ),
    grid::textGrob(
      label = order_df$CategoryAxisLabel,
      x = grid::unit(label_x, "npc"),
      y = top_y - grid::unit(3.2, "mm"),
      rot = label_angle,
      hjust = 1,
      vjust = 0.5,
      gp = grid::gpar(col = "black", fontsize = label_size, fontfamily = font_family, lineheight = 0.78)
    ),
    grid::textGrob(
      label = group_layout$ClassLabel,
      x = class_x_unit,
      y = class_y,
      hjust = 0.5,
      vjust = 0.5,
      gp = grid::gpar(col = "black", fontsize = class_font_size, fontfamily = font_family, lineheight = 0.88)
    )
  )

  if (!is.null(legend_items) && length(legend_items$labels) > 0) {
    legend_x <- grid::unit(0.86, "npc")
    legend_y <- bottom_y + grid::unit(12, "mm")
    swatch_w <- grid::unit(5.2, "mm")
    swatch_h <- grid::unit(4.2, "mm")
    row_gap <- grid::unit(6.5, "mm")
    legend_grobs <- list(
      grid::textGrob(
        label = legend_items$title %||% "",
        x = legend_x,
        y = legend_y + row_gap,
        hjust = 0,
        vjust = 0.5,
        gp = grid::gpar(col = "black", fontsize = 8.6, fontfamily = font_family)
      )
    )
    for (idx in seq_along(legend_items$labels)) {
      row_y <- legend_y - row_gap * (idx - 1)
      legend_grobs[[length(legend_grobs) + 1]] <- grid::rectGrob(
        x = legend_x,
        y = row_y,
        width = swatch_w,
        height = swatch_h,
        hjust = 0,
        vjust = 0.5,
        gp = grid::gpar(fill = legend_items$colors[[idx]], col = NA)
      )
      legend_grobs[[length(legend_grobs) + 1]] <- grid::textGrob(
        label = legend_items$labels[[idx]],
        x = legend_x + swatch_w + grid::unit(2.2, "mm"),
        y = row_y,
        hjust = 0,
        vjust = 0.5,
        gp = grid::gpar(col = "black", fontsize = 8.2, fontfamily = font_family)
      )
    }
    grobs <- c(grobs, legend_grobs)
  }

  grid::gTree(children = do.call(grid::gList, grobs))
}

category_bar_with_fixed_bottom <- function(main_plot, order_df, group_layout, x_limits,
                                           label_angle = 60, label_size = 7.5,
                                           class_size = 10.8,
                                           bottom_height_in = 2.25,
                                           legend_items = NULL,
                                           font_family = "Arial") {
  if (!requireNamespace("gtable", quietly = TRUE)) {
    stop("增强分类柱状图需要 R 包 gtable，请先安装：install.packages('gtable')")
  }
  plot_grob <- ggplot2::ggplotGrob(main_plot)
  panel_idx <- which(grepl("^panel", plot_grob$layout$name))[1]
  if (is.na(panel_idx)) {
    stop("未能定位分类柱状图主图区")
  }
  panel_row <- plot_grob$layout$b[[panel_idx]]
  panel_left <- plot_grob$layout$l[[panel_idx]]
  panel_right <- plot_grob$layout$r[[panel_idx]]
  bottom_grob <- category_bar_bottom_grob(
    order_df = order_df,
    group_layout = group_layout,
    x_limits = x_limits,
    label_angle = label_angle,
    label_size = label_size,
    class_size = class_size,
    bottom_height_in = bottom_height_in,
    legend_items = legend_items,
    font_family = font_family
  )
  plot_grob <- gtable::gtable_add_rows(
    plot_grob,
    heights = grid::unit(bottom_height_in, "in"),
    pos = panel_row
  )
  gtable::gtable_add_grob(
    plot_grob,
    grobs = bottom_grob,
    t = panel_row + 1,
    b = panel_row + 1,
    l = panel_left,
    r = panel_right,
    clip = "off",
    name = "fixed-category-bottom"
  )
}

make_category_bar_plot <- function(df, group_df = NULL, mode = "plain", analysis_type = "go",
                                   total_genes = NULL, label_mode = "name",
                                   palette_id = "nature_classic",
                                   plot_width = 13, plot_height = 10,
                                   font_family = "Arial", base_size = 12,
                                   fonts = register_plot_fonts()) {
  palette <- get_enhanced_palette(palette_id)
  grouped <- mode %in% c("dodge", "stack")
  bar_df <- collapse_category_counts(df, group_df = group_df, grouped = grouped, total_genes = total_genes)
  if (nrow(bar_df) == 0) {
    stop("当前筛选条件下没有可绘制的分类柱状图数据")
  }

  layout <- layout_category_bars(bar_df, label_mode = label_mode)
  bar_df <- layout$bar_df
  order_df <- layout$order_df
  group_layout <- layout$group_df
  separators <- layout$separators

  title_prefix <- if (analysis_type == "go") "Level2 GO terms of all" else "KEGG pathway classification"
  y_label <- "Number of genes"
  percent_denominator <- total_genes %||% infer_gene_denominator(df, fallback = sum(bar_df$Count, na.rm = TRUE))
  if (!is.finite(percent_denominator) || percent_denominator <= 0) {
    percent_denominator <- max(bar_df$Count, na.rm = TRUE)
  }
  if (!is.finite(percent_denominator) || percent_denominator <= 0) {
    percent_denominator <- 1
  }
	  use_log_axis <- FALSE
  max_count_value <- if (identical(mode, "stack")) {
    max(
      bar_df %>%
        dplyr::group_by(X) %>%
        dplyr::summarise(StackCount = sum(Count, na.rm = TRUE), .groups = "drop") %>%
        dplyr::pull(StackCount),
      na.rm = TRUE
    )
  } else {
    max(bar_df$Count, na.rm = TRUE)
  }
  if (!is.finite(max_count_value) || max_count_value <= 0) {
    max_count_value <- 1
  }
  if (use_log_axis) {
    y_min <- 1
    y_max <- nice_axis_upper(max_count_value * 1.18)
    y_max <- max(y_max, 10)
    y_breaks <- 10^(0:floor(log10(y_max)))
    y_breaks <- y_breaks[y_breaks >= y_min & y_breaks <= y_max]
  } else {
    y_min <- 0
    y_max <- max_count_value * 1.08
    if (!is.finite(y_max) || y_max <= 0) {
      y_max <- 1
    }
    y_breaks <- waiver()
  }
  n_axis_labels <- nrow(order_df)
  font_scale <- max(0.75, min(1.45, safe_numeric(base_size %||% 10) / 10))
  axis_text_size <- if (n_axis_labels > 28) {
    6.5
  } else if (n_axis_labels > 22) {
    7.0
  } else if (n_axis_labels > 18) {
    7.5
  } else if (n_axis_labels > 12) {
    8.0
  } else if (identical(label_mode, "id_name")) {
    8.0
  } else {
    8.5
  }
  axis_text_size <- axis_text_size * font_scale
  class_text_size <- if (nrow(group_layout) > 3) 8.4 * font_scale else 10.8 * font_scale
  panel_width_in <- max(3, safe_numeric(plot_width %||% 13) - ifelse(grouped, 2.2, 3.1))
  label_budget_in <- max(1.3, min(2.65, safe_numeric(plot_height %||% 10) * 0.25))
  label_angle <- 60
  height_budget_pt <- label_budget_in * 72 / sin(label_angle * pi / 180)
  slot_width_in <- panel_width_in / max(n_axis_labels, 1)
  slot_budget_pt <- slot_width_in * 72 / cos(label_angle * pi / 180) * 0.95
  max_label_width_pt <- max(105, min(220, height_budget_pt, max(105, slot_budget_pt)))
  order_df$CategoryAxisLabel <- format_bar_axis_label(
    order_df$CategoryAxisLabel,
    max_width_pt = max_label_width_pt,
    label_size = axis_text_size,
    fonts = fonts
  )
  bottom_margin <- 8

  if (grouped) {
    position <- if (mode == "stack") position_stack(reverse = TRUE) else position_dodge(width = 0.76)
    p <- ggplot(bar_df, aes(x = X, y = Count, fill = Group)) +
      geom_col(position = position, width = 0.68, colour = "white", linewidth = 0.15) +
      scale_fill_manual(values = palette$group, name = NULL) +
      labs(title = title_prefix, x = NULL, y = y_label)
  } else {
    category_colors <- get_category_colors(bar_df$ClassI, palette)
    p <- ggplot(bar_df, aes(x = X, y = Count, fill = ClassI)) +
      geom_col(width = 0.68, colour = "white", linewidth = 0.15) +
      scale_fill_manual(values = category_colors, name = if (analysis_type == "go") "Ontology" else "Class I") +
      labs(title = title_prefix, x = NULL, y = y_label)
  }

  x_limits <- c(min(group_layout$xmin), max(group_layout$xmax))
  total_span <- max(diff(x_limits), 1)
  class_width_in <- panel_width_in * (group_layout$xmax - group_layout$xmin) / total_span
  group_layout$ClassLabel <- mapply(
    wrap_label_to_width,
    group_layout$ClassLabel,
    max_width_pt = class_width_in * 72 * 0.82,
    MoreArgs = list(size = class_text_size, fonts = fonts),
    USE.NAMES = FALSE
  )
  class_line_width_pt <- vapply(
    strsplit(group_layout$ClassLabel, "\n", fixed = TRUE),
    function(lines) max(vapply(
      lines,
      measure_text_width_pt,
      numeric(1),
      size = class_text_size,
      fonts = fonts
    )),
    numeric(1)
  )
  class_fit_scale <- pmin(1, pmax(0.55, class_width_in * 72 * 0.82 / pmax(class_line_width_pt, 1)))
  group_layout$ClassSizeScale <- pmin(group_layout$ClassSizeScale %||% 1, class_fit_scale)
  label_lines <- strsplit(order_df$CategoryAxisLabel, "\n", fixed = TRUE)
  max_label_lines <- max(lengths(label_lines), na.rm = TRUE)
  longest_line_pt <- max(vapply(
    unlist(label_lines, use.names = FALSE),
    measure_text_width_pt,
    numeric(1),
    size = axis_text_size,
    fonts = fonts
  ), na.rm = TRUE)
  projected_text_in <- (
    longest_line_pt * sin(label_angle * pi / 180) +
      max(0, max_label_lines - 1) * axis_text_size * 1.05 * cos(label_angle * pi / 180)
  ) / 72
  bottom_height_in <- projected_text_in + 0.58
  bottom_height_in <- max(1.15, min(min(3.1, safe_numeric(plot_height %||% 10) * 0.34), bottom_height_in))

	  p <- p +
	    scale_x_continuous(
	      breaks = order_df$X,
	      labels = NULL,
	      expand = expansion(add = c(0, 0))
	    )

  percent_breaks <- nice_percent_breaks(percent_denominator, y_min, y_max, log_axis = use_log_axis)

  if (use_log_axis) {
    p <- p +
      scale_y_log10(
        breaks = y_breaks,
        labels = format(y_breaks, scientific = FALSE, trim = TRUE),
        expand = expansion(mult = c(0, 0.02)),
        sec.axis = sec_axis(
          transform = ~ . / percent_denominator * 100,
          name = "Percent of genes (%)",
          breaks = percent_breaks,
          labels = format_percent_label
        )
      ) +
      coord_cartesian(xlim = x_limits, ylim = c(y_min, y_max), clip = "off")
  } else {
    p <- p +
      scale_y_continuous(
        breaks = y_breaks,
        expand = expansion(mult = c(0, 0.02)),
        sec.axis = sec_axis(
          transform = ~ . / percent_denominator * 100,
          name = "Percent of genes (%)",
          breaks = percent_breaks,
          labels = format_percent_label
        )
      ) +
      coord_cartesian(xlim = x_limits, ylim = c(y_min, y_max), clip = "off")
  }

  main_plot <- p +
    theme_nature_enrichment(base_family = font_family, base_size = base_size) +
    theme(
      plot.title = element_text(size = base_size * 1.02, face = "plain", hjust = 0.5),
      axis.title = element_text(size = base_size * 0.92),
      axis.text = element_text(size = base_size * 0.78),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      panel.border = element_rect(fill = NA, colour = "black", linewidth = 0.35),
      axis.line = element_blank(),
      legend.position = "right",
      legend.justification = c(0, 0.5),
      legend.key.height = grid::unit(5.5, "mm"),
      legend.key.width = grid::unit(5.5, "mm"),
      plot.margin = margin(10, 20, bottom_margin, 76)
    )

  category_bar_with_fixed_bottom(
    main_plot = main_plot,
    order_df = order_df,
    group_layout = group_layout,
    x_limits = x_limits,
    label_angle = label_angle,
    label_size = axis_text_size,
    class_size = class_text_size,
    bottom_height_in = bottom_height_in,
    legend_items = NULL,
    font_family = font_family
  )
}

make_difference_bubble_plot <- function(df, analysis_type = "go", metric = "pvalue", top_n = 20,
                                        palette_id = "nature_classic",
                                        font_family = "Arial", base_size = 12,
                                        show_table_title = TRUE,
                                        plot_width = 13, plot_height = 7.2) {
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    stop("富集差异气泡图需要 R 包 patchwork，请先安装：install.packages('patchwork')")
  }
  palette <- get_enhanced_palette(palette_id)
  font_scale <- max(0.75, min(1.45, safe_numeric(base_size %||% 10) / 10))
  df <- df[!is.na(df$DirectionScore) & df$GroupedCount > 0, ]
  if (nrow(df) == 0) {
    stop("分组文件与富集基因没有交集，无法绘制差异气泡图")
  }

  # The shared picker/filter pipeline already selects and orders the terms.
  # Keep top_n in the signature for compatibility, without truncating again.
  if (!"TermLabel" %in% names(df)) {
    df$TermLabel <- make_enhanced_term_label(df, "name")
  }
  df$BubbleCategory <- as.character(df$ClassI %||% df$Category)
  df$BubbleCategory[is.na(df$BubbleCategory) | df$BubbleCategory == ""] <- as.character(df$Category[is.na(df$BubbleCategory) | df$BubbleCategory == ""])
  df$BubbleCategoryLabel <- format_class_label(df$BubbleCategory)
  category_colors <- get_category_colors(df$BubbleCategory, palette)
  names(category_colors) <- format_class_label(names(category_colors))
  df$BubbleCategoryLabel <- factor(df$BubbleCategoryLabel, levels = names(category_colors))
  y_lower <- 0
  y_upper <- max(df$Significance, na.rm = TRUE)
  if (!is.finite(y_upper) || y_upper <= 0) {
    y_upper <- 1
  }
  y_upper <- y_upper * 1.12
  row_height <- y_upper / (nrow(df) + 2.4)
  tile_height <- row_height * 0.92
  header_y <- y_upper - row_height * 1.15
  df$TableY <- header_y - row_height * seq_len(nrow(df))
  df$TableID <- as.character(df$DisplayID %||% df$ID)
  df$TableID[is.na(df$TableID) | df$TableID == ""] <- as.character(df$ID[is.na(df$TableID) | df$TableID == ""])
  df$TableDescription <- as.character(df$DisplayName %||% df$Description %||% df$TermLabel)
  df$TableDescription[is.na(df$TableDescription) | df$TableDescription == ""] <- as.character(df$TermLabel[is.na(df$TableDescription) | df$TableDescription == ""])
  description_wrap_width <- max(
    34,
    min(96, floor(84 * safe_numeric(plot_width %||% 13) / 13 * 10 / safe_numeric(base_size %||% 12)))
  )
  df$TableDescriptionLabel <- format_bubble_table_description(
    df$TableDescription,
    width = if (identical(analysis_type, "go")) description_wrap_width + 8 else description_wrap_width
  )
  df$TableFill <- unname(category_colors[as.character(df$BubbleCategoryLabel)])
  df$TableTextColor <- contrast_text_color(df$TableFill)
  grid_lines <- pretty(df$Significance, n = 5)
  grid_lines <- grid_lines[grid_lines >= y_lower & grid_lines <= y_upper]
  table_title <- paste0("Top ", nrow(df), if (analysis_type == "go") " GO terms" else " KEGG pathways")
  x_breaks <- c(-1, -0.5, 0, 0.5, 1)
  x_min <- min(-1.1, min(df$DirectionScore, na.rm = TRUE) - 0.08)
  x_max <- max(0.62, max(df$DirectionScore, na.rm = TRUE) + 0.08)
  x_breaks <- x_breaks[x_breaks >= x_min & x_breaks <= x_max]
  legend_rows <- if (identical(analysis_type, "kegg") && length(category_colors) > 3) 2 else 1
  legend_text_size <- base_size * if (identical(analysis_type, "kegg")) 0.72 else 0.9
  scatter_bottom_margin <- if (legend_rows > 1) 24 else 10

  scatter_plot <- ggplot(df, aes(x = DirectionScore, y = Significance)) +
    geom_hline(yintercept = safe_neg_log10(0.05), linewidth = 0.35, colour = palette$threshold) +
    geom_point(aes(size = Count, fill = BubbleCategoryLabel), shape = 21, colour = "white", alpha = 0.9) +
    scale_fill_manual(values = category_colors, name = if (analysis_type == "go") "Category" else "Class I") +
    scale_size_continuous(range = c(2.5, 11), name = "Gene count") +
    scale_x_continuous(
      limits = c(x_min, x_max),
      breaks = x_breaks,
      labels = format(x_breaks, scientific = FALSE, trim = TRUE)
    ) +
    scale_y_continuous(limits = c(y_lower, y_upper), expand = expansion(mult = c(0.02, 0.02))) +
    labs(
      title = NULL,
      x = "Up-down normalization",
      y = paste0("-log10(", format_metric_label(metric), ")")
    ) +
    coord_cartesian(clip = "off") +
    theme_nature_enrichment(base_family = font_family, base_size = base_size) +
    guides(
      fill = guide_legend(
        override.aes = list(shape = 21, size = 4, colour = "white"),
        order = 1,
        nrow = legend_rows,
        byrow = TRUE
      ),
      size = "none"
    ) +
    theme(
      plot.margin = margin(12, 2, scatter_bottom_margin, 18),
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.justification = "left",
      legend.box.just = "left",
      legend.text = element_text(size = legend_text_size),
      legend.title = element_text(size = legend_text_size),
      legend.spacing.x = grid::unit(2.5, "mm"),
      legend.margin = margin(0, 0, 0, 0),
      legend.box.margin = margin(0, 0, 0, 0),
      panel.border = element_blank(),
      axis.line = element_line(linewidth = 0.35, colour = "black"),
      panel.grid.major = element_line(linewidth = 0.25, colour = "#D2D2D2", linetype = "dashed"),
      panel.grid.minor = element_blank()
    )

  n_rows <- nrow(df)
  table_row_step <- if (n_rows >= 20) 0.76 else 0.84
  table_height <- n_rows * table_row_step
  df$TableRowY <- rev(seq_len(n_rows)) * table_row_step
  id_xmax <- if (identical(analysis_type, "go")) 0.18 else 0.19
  row_half_height <- table_row_step * 0.492
  header_gap <- 0.006
  header_y_table <- table_height + 2 * row_half_height + header_gap
  title_y <- header_y_table + 0.92
  table_ymax <- if (isTRUE(show_table_title)) {
    title_y + 0.55
  } else {
    header_y_table + row_half_height + 0.34
  }
  row_text_size <- (if (n_rows >= 20) 2.9 else 3.0) * font_scale
  desc_text_size <- (if (n_rows >= 20) 2.86 else 3.0) * font_scale
  header_text_size <- 3.35 * font_scale
  title_text_size <- 4.05 * font_scale

  table_plot <- ggplot()
  if (isTRUE(show_table_title)) {
    table_plot <- table_plot +
      annotate("text", x = 0.5, y = title_y, label = table_title,
               size = title_text_size, fontface = "bold", family = font_family)
  }
  table_plot <- table_plot +
    annotate("rect", xmin = 0, xmax = id_xmax, ymin = header_y_table - row_half_height,
             ymax = header_y_table + row_half_height, fill = palette$table_header,
             colour = "#F8F8F8", linewidth = 0.08) +
    annotate("rect", xmin = id_xmax, xmax = 1, ymin = header_y_table - row_half_height,
             ymax = header_y_table + row_half_height, fill = palette$table_header,
             colour = "#F8F8F8", linewidth = 0.08) +
    annotate("text", x = id_xmax / 2, y = header_y_table, label = "ID",
             size = header_text_size, fontface = "bold", family = font_family) +
    annotate("text", x = id_xmax + (1 - id_xmax) / 2, y = header_y_table, label = "Description",
             size = header_text_size, family = font_family) +
    geom_rect(
      data = df,
      aes(xmin = 0, xmax = id_xmax, ymin = TableRowY - row_half_height,
          ymax = TableRowY + row_half_height, fill = TableFill),
      alpha = 0.92, colour = "#F8F8F8", linewidth = 0.06, inherit.aes = FALSE
    ) +
    geom_rect(
      data = df,
      aes(xmin = id_xmax, xmax = 1, ymin = TableRowY - row_half_height,
          ymax = TableRowY + row_half_height, fill = TableFill),
      alpha = 0.92, colour = "#F8F8F8", linewidth = 0.06, inherit.aes = FALSE
    ) +
    geom_text(
      data = df,
      aes(x = id_xmax / 2, y = TableRowY, label = TableID, colour = TableTextColor),
      size = row_text_size, family = font_family, inherit.aes = FALSE
    ) +
    geom_text(
      data = df,
      aes(x = id_xmax + (1 - id_xmax) / 2, y = TableRowY,
          label = TableDescriptionLabel, colour = TableTextColor),
      hjust = 0.5, size = desc_text_size, lineheight = 0.72, family = font_family, inherit.aes = FALSE
    ) +
    scale_fill_identity() +
    scale_colour_identity() +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0.45, table_ymax), clip = "off") +
    theme_void(base_family = font_family) +
    theme(plot.margin = margin(12, 8, 8, 0))

  table_width_ratio <- max(1.02, min(1.32, 1.08 + (13 - safe_numeric(plot_width %||% 13)) * 0.025))
  patchwork::wrap_plots(scatter_plot, table_plot, nrow = 1, widths = c(1, table_width_ratio))
}

collapse_category_counts <- function(df, group_df = NULL, grouped = FALSE, total_genes = NULL) {
  keys <- dplyr::distinct(df, ClassI, Category, CategoryID)
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    idx <- df$ClassI == keys$ClassI[[i]] & df$Category == keys$Category[[i]]
    genes <- unique(unlist(df$GeneList[idx], use.names = FALSE))
    genes <- genes[!is.na(genes) & genes != ""]

    if (!grouped) {
      count <- if (length(genes) > 0) length(genes) else sum(df$Count[idx], na.rm = TRUE)
      return(data.frame(
        ClassI = keys$ClassI[[i]],
        Category = keys$Category[[i]],
        CategoryID = keys$CategoryID[[i]],
        Group = "All genes",
        Count = count,
        stringsAsFactors = FALSE
      ))
    }

    groups <- stats::setNames(group_df$group, group_df$gene_id)
    matched <- groups[genes]
    matched <- matched[!is.na(matched)]
    data.frame(
      ClassI = keys$ClassI[[i]],
      Category = keys$Category[[i]],
      CategoryID = keys$CategoryID[[i]],
      Group = c("Up-regulated", "Down-regulated"),
      Count = c(sum(matched == "Up-regulated"), sum(matched == "Down-regulated")),
      stringsAsFactors = FALSE
    )
  })

  out <- dplyr::bind_rows(rows)
  if (grouped) {
    out <- out %>%
      dplyr::group_by(ClassI, Category, CategoryID) %>%
      dplyr::filter(sum(Count, na.rm = TRUE) > 0) %>%
      dplyr::ungroup()
  } else {
    out <- out[out$Count > 0, ]
  }
  out$Group <- factor(out$Group, levels = c("All genes", enhanced_group_levels))
  denom <- total_genes %||% infer_gene_denominator(df, fallback = sum(out$Count, na.rm = TRUE))
  out$Percent <- ifelse(denom > 0, 100 * out$Count / denom, NA_real_)
  out
}

shorten_circos_label <- function(x, width = 18) {
  x <- as.character(x)
  x[is.na(x) | x == ""] <- ""
  vapply(
    x,
    function(label) {
      if (nchar(label, type = "width") <= width) {
        return(label)
      }
      stringr::str_wrap(label, width = width)
    },
    character(1)
  )
}

circos_count_axis <- function(max_count) {
  max_count <- max(1, max_count, na.rm = TRUE)
  max_power <- max(1, ceiling(log10(max_count)))
  breaks <- 10^(0:max_power)
  max_x <- log10(max(breaks))
  list(
    max_power = max_power,
    max_x = max_x,
    breaks = breaks,
    at = log10(breaks),
    labels = format(breaks, scientific = FALSE, trim = TRUE),
    map = function(x) {
      pmin(max_x, log10(pmax(1, safe_numeric(x))))
    }
  )
}

make_significance_bins <- function(x, palette = get_enhanced_palette()) {
  palette <- get_enhanced_palette(palette)
  x <- safe_numeric(x)
  bins <- c(0, 1.3, 2, 5, 10, 15, 20, Inf)
  labels <- c("(0,1.3]", "(1.3,2]", "(2,5]", "(5,10]", "(10,15]", "(15,20]", ">=20")
  sig_palette <- palette$significance %||% get_enhanced_palette("nature_classic")$significance
  idx <- findInterval(x, bins, rightmost.closed = TRUE)
  idx <- pmin(pmax(idx, 1), length(labels))
  list(
    color = sig_palette[idx],
    legend_colors = sig_palette,
    legend_labels = labels
  )
}

draw_enrichment_circos <- function(plot_obj) {
  if (!requireNamespace("circlize", quietly = TRUE)) {
    stop("缺少 circlize 包，无法绘制富集分析 circos 图")
  }
  palette <- get_enhanced_palette(plot_obj$palette_id %||% "nature_classic")
  fonts <- plot_obj$fonts %||% register_plot_fonts()
  font_family <- fonts$latin_family
  clamp_pt <- function(x, default) {
    value <- safe_numeric(x %||% default)
    if (!is.finite(value)) value <- default
    max(5, min(18, value))
  }
  outer_font_pt <- clamp_pt(plot_obj$outer_font_size, 12)
  track_font_pt <- clamp_pt(plot_obj$track_font_size, 9)
  axis_font_pt <- clamp_pt(plot_obj$axis_font_size, 9)
  legend_font_pt <- clamp_pt(plot_obj$legend_font_size, 13)
  outer_label_cex_base <- outer_font_pt / 12
  track_label_cex <- track_font_pt / 12
  axis_label_cex <- axis_font_pt / 12
  legend_cex <- legend_font_pt / 12
  device_size <- grDevices::dev.size("in")

  count_width <- function(value, axis_max, count_x) {
    width <- count_x(value)
    width[is.na(width) | !is.finite(width)] <- 0
    pmin(axis_max, pmax(0, width))
  }

  count_label_x <- function(width, axis_max) {
    pmin(axis_max - 0.02, pmax(0.08, width / 2))
  }

  sector_mid_degree <- function() {
    degrees <- c(circlize::CELL_META$cell.start.degree, circlize::CELL_META$cell.end.degree)
    mid <- atan2(mean(sin(degrees * pi / 180)), mean(cos(degrees * pi / 180))) * 180 / pi
    if (mid < 0) {
      mid <- mid + 360
    }
    mid
  }

  sector_is_lower_half <- function() {
    mid <- sector_mid_degree()
    mid > 180 && mid < 360
  }

  sector_bending_facing <- function() {
    if (sector_is_lower_half()) "bending.outside" else "bending.inside"
  }

  draw_center_legend <- function(grouped, palette) {
    labels <- if (grouped) {
      c("Number of Genes", "Up-regulated", "Down-regulated", "Rich Factor(0~1)")
    } else {
      c("Number of Genes", "Number of Select", "Rich Factor(0~1)")
    }
    fills <- if (grouped) {
      c(
        palette$total,
        palette$group[["Up-regulated"]],
        palette$group[["Down-regulated"]],
        palette$rich
      )
    } else {
      c(palette$total, palette$selected, palette$rich)
    }
    inset_labels <- if (grouped) {
      c("100", "", "", "")
    } else {
      c("100", "10", "")
    }
    n_items <- length(labels)
    text_height <- max(graphics::strheight("Ag", cex = legend_cex, family = font_family), na.rm = TRUE)
    text_width <- max(graphics::strwidth(labels, cex = legend_cex, family = font_family), na.rm = TRUE)
    box_h <- text_height * 1.04
    box_w <- box_h * 2.75
    item_gap <- text_height * 0.52
    row_gap <- max(text_height, box_h) * 1.92
    total_width <- box_w + item_gap + text_width
    x0 <- -total_width / 2
    y_top <- (n_items - 1) * row_gap / 2

    for (idx in seq_along(labels)) {
      y_mid <- y_top - (idx - 1) * row_gap
      if (grepl("^Rich Factor", labels[[idx]])) {
        graphics::polygon(
          x = c(x0, x0 + box_w, x0 + box_w, x0),
          y = c(y_mid - box_h / 2, y_mid - box_h * 0.35, y_mid + box_h * 0.35, y_mid + box_h / 2),
          col = fills[[idx]], border = NA
        )
      } else {
        graphics::rect(
          x0, y_mid - box_h / 2,
          x0 + box_w, y_mid + box_h / 2,
          col = fills[[idx]], border = NA
        )
      }
      if (inset_labels[[idx]] != "") {
        graphics::text(
          x0 + box_w / 2, y_mid, inset_labels[[idx]],
          cex = 0.86 * legend_cex,
          col = contrast_text_color(fills[[idx]]), family = font_family
        )
      }
      graphics::text(
        x0 + box_w + item_gap, y_mid, labels[[idx]],
        adj = c(0, 0.5), cex = legend_cex, col = "black", family = font_family
      )
    }
  }

  df <- plot_obj$data
  grouped <- isTRUE(plot_obj$grouped %||% TRUE)
  if (grouped) {
    df <- df[!is.na(df$GroupedCount) & df$GroupedCount > 0, ]
  } else {
    df <- df[!is.na(df$Count) & df$Count > 0, ]
  }
  if (nrow(df) == 0) {
    stop("当前筛选条件下没有可绘制的 circos 图数据")
  }

  df$ClassI[is.na(df$ClassI) | df$ClassI == ""] <- ifelse(
    "Ontology" %in% names(df),
    as.character(df$Ontology[is.na(df$ClassI) | df$ClassI == ""]),
    "Unclassified"
  )
  df$ClassI[is.na(df$ClassI) | df$ClassI == ""] <- "Unclassified"

  df$BgCount <- safe_numeric(df$BgCount %||% df$Count)
  df$BgCount[is.na(df$BgCount) | !is.finite(df$BgCount) | df$BgCount <= 0] <- df$Count[is.na(df$BgCount) | !is.finite(df$BgCount) | df$BgCount <= 0]
  df$SelectCount <- if (grouped) df$GroupedCount else df$Count
  df$SelectCount[is.na(df$SelectCount) | !is.finite(df$SelectCount)] <- df$Count[is.na(df$SelectCount) | !is.finite(df$SelectCount)]
  df$RichFactor <- safe_numeric(df$RichFactor %||% NA_real_)
  bad_rich <- is.na(df$RichFactor) | !is.finite(df$RichFactor)
  df$RichFactor[bad_rich] <- ifelse(df$BgCount[bad_rich] > 0, df$Count[bad_rich] / df$BgCount[bad_rich], 0)
  df$RichFactor <- pmin(pmax(df$RichFactor, 0), 1)

  go_order <- c("BP", "MF", "CC")
  kegg_order <- c(
    "Metabolism",
    "Genetic Information Processing",
    "Environmental Information Processing",
    "Cellular Processes",
    "Organismal Systems",
    "Human Diseases",
    "Drug Development",
    "Unclassified"
  )
  if (any(df$ClassI %in% go_order)) {
    class_order <- c(go_order[go_order %in% df$ClassI], setdiff(unique(df$ClassI), go_order))
  } else {
    class_order <- c(kegg_order[kegg_order %in% df$ClassI], setdiff(unique(df$ClassI), kegg_order))
  }
  df$.class_order <- match(df$ClassI, class_order)
  df$.class_order[is.na(df$.class_order)] <- length(class_order) + seq_len(sum(is.na(df$.class_order)))
  df <- dplyr::arrange(df, .class_order, dplyr::desc(RichFactor), dplyr::desc(Significance), dplyr::desc(Count))
  df$.sector <- make.unique(as.character(df$ID))
  if (!"TermLabel" %in% names(df)) {
    df$TermLabel <- make_enhanced_term_label(df, "name")
  }
  label_wrap_width <- if (nrow(df) >= 18) {
    max(8, floor(144 / outer_font_pt))
  } else {
    max(10, floor(180 / outer_font_pt))
  }
  df$TermLabel <- shorten_circos_label(df$TermLabel, width = label_wrap_width)
  outer_label_cex <- outer_label_cex_base
  class_colors <- get_category_colors(df$ClassI, palette)
  sig_info <- make_significance_bins(df$Significance, palette)
  max_count <- max(c(df$BgCount, df$SelectCount, df$UpCount, df$DownCount, df$Count), na.rm = TRUE)
  if (!is.finite(max_count) || max_count <= 0) {
    max_count <- 1
  }
  axis_info <- circos_count_axis(max_count)
  count_x <- axis_info$map
  axis_max <- axis_info$max_x
  sector_mid <- axis_max / 2
  tile_half_width <- max(0.18, min(0.36, axis_max * 0.17))
  base_gap <- ifelse(nrow(df) >= 18, 1.05, 1.45)
  gap_after <- rep(base_gap, nrow(df))
  class_boundary <- c(df$ClassI[-1] != df$ClassI[-nrow(df)], TRUE)
  gap_after[class_boundary] <- ifelse(nrow(df) >= 18, 3.2, 4.2)

  class_legend_names <- names(class_colors)
  if (any(class_legend_names %in% c("BP", "MF", "CC"))) {
    preferred_order <- c("BP", "MF", "CC")
    class_legend_names <- c(
      preferred_order[preferred_order %in% class_legend_names],
      setdiff(class_legend_names, preferred_order)
    )
  }
  class_legend_labels <- format_class_label(class_legend_names)
  class_legend_title <- ifelse(any(df$ClassI %in% c("BP", "CC", "MF")), "", "Class I")
  significance_title <- paste0("-log10(", plot_obj$metric %||% "Pvalue", ")")

  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)
  circlize::circos.clear()
  on.exit(circlize::circos.clear(), add = TRUE)

  outer_space_scale <- max(1, outer_font_pt / 10)
  canvas_extent <- 1.08 * outer_space_scale
  canvas_xlim <- c(-canvas_extent, canvas_extent)
  canvas_ylim <- c(-canvas_extent, canvas_extent)
  device_width <- max(1, device_size[[1]])
  device_height <- max(1, device_size[[2]])
  margin_in <- 0.12
  legend_gap_in <- 10 / 25.4
  legend_line_in <- max(
    graphics::strheight("Ag", units = "inches", cex = legend_cex, family = font_family),
    legend_font_pt / 72
  ) * 1.38
  legend_text_in <- max(
    graphics::strwidth(c(class_legend_labels, sig_info$legend_labels, class_legend_title, significance_title),
      units = "inches", cex = legend_cex, family = font_family
    ),
    na.rm = TRUE
  )
  side_legend_width_in <- max(1.95, legend_text_in + 0.95)
  wide_layout <- device_width / device_height >= 1.05 &&
    device_width - side_legend_width_in - legend_gap_in - 2 * margin_in >= min(4, 0.62 * device_height)

  if (wide_layout) {
    circle_size_in <- min(
      device_height - 2 * margin_in,
      device_width - side_legend_width_in - legend_gap_in - 2 * margin_in
    )
    used_width_in <- circle_size_in + legend_gap_in + side_legend_width_in
    circle_left_in <- max(margin_in, (device_width - used_width_in) / 2)
    circle_bottom_in <- (device_height - circle_size_in) / 2
    legend_left_in <- circle_left_in + circle_size_in + legend_gap_in
    legend_bottom_in <- margin_in
    legend_width_in <- side_legend_width_in
    legend_height_in <- device_height - 2 * margin_in
  } else {
    bottom_legend_height_in <- max(
      (length(class_legend_labels) + as.integer(nzchar(class_legend_title)) + 1) * legend_line_in,
      (length(sig_info$legend_labels) + 2) * legend_line_in
    ) + 0.18
    bottom_legend_height_in <- min(bottom_legend_height_in, device_height * 0.38)
    circle_size_in <- min(
      device_width - 2 * margin_in,
      device_height - bottom_legend_height_in - legend_gap_in - 2 * margin_in
    )
    circle_size_in <- max(1, circle_size_in)
    circle_left_in <- (device_width - circle_size_in) / 2
    circle_bottom_in <- margin_in + bottom_legend_height_in + legend_gap_in
    legend_left_in <- margin_in
    legend_bottom_in <- margin_in
    legend_width_in <- device_width - 2 * margin_in
    legend_height_in <- bottom_legend_height_in
  }
  circle_fig <- c(
    circle_left_in / device_width,
    (circle_left_in + circle_size_in) / device_width,
    circle_bottom_in / device_height,
    (circle_bottom_in + circle_size_in) / device_height
  )
  par(
    fig = circle_fig,
    mar = c(0, 0, 0, 0),
    xpd = NA,
    family = font_family
  )

  circlize::circos.par(
    start.degree = 90,
    gap.after = gap_after,
    track.margin = c(0.004, 0.004),
    cell.padding = c(0, 0, 0, 0),
    canvas.xlim = canvas_xlim,
    canvas.ylim = canvas_ylim,
    points.overflow.warning = FALSE
  )
  circlize::circos.initialize(
    factors = df$.sector,
    xlim = cbind(rep(0, nrow(df)), rep(axis_max, nrow(df)))
  )

  circlize::circos.trackPlotRegion(
    ylim = c(0, 1), track.height = 0.11, bg.border = NA,
    panel.fun = function(x, y) {
      i <- match(circlize::CELL_META$sector.index, df$.sector)
      circlize::circos.rect(0, 0.08, axis_max, 0.86, col = class_colors[[df$ClassI[[i]]]], border = "white", lwd = 0.45)
      circlize::circos.text(
        sector_mid, 0.48, df$TermLabel[[i]],
        facing = sector_bending_facing(),
        niceFacing = TRUE,
        cex = outer_label_cex, font = 1,
        col = contrast_text_color(class_colors[[df$ClassI[[i]]]]),
        family = font_family_for_text(df$TermLabel[[i]], fonts)
      )
      circlize::circos.axis(
        h = 1,
        major.at = axis_info$at,
        labels = axis_info$labels,
        labels.cex = axis_label_cex,
        labels.font = 1,
        direction = "outside",
        major.tick.length = circlize::mm_y(2.35),
        minor.ticks = 0,
        labels.facing = "clockwise",
        labels.niceFacing = TRUE,
        labels.pos.adjust = TRUE,
        lwd = 0.85
      )
    }
  )

  circlize::circos.trackPlotRegion(
    ylim = c(0, 1), track.height = 0.065, bg.border = NA,
    panel.fun = function(x, y) {
      i <- match(circlize::CELL_META$sector.index, df$.sector)
      label <- format(round(df$BgCount[[i]]), scientific = FALSE, trim = TRUE)
      rect_width <- count_width(df$BgCount[[i]], axis_max, count_x)
      circlize::circos.rect(
        0, 0.16,
        rect_width, 0.84,
        col = sig_info$color[[i]], border = NA
      )
      circlize::circos.text(
        count_label_x(rect_width, axis_max), 0.5, label,
        facing = sector_bending_facing(),
        niceFacing = TRUE,
        cex = track_label_cex, col = contrast_text_color(sig_info$color[[i]])
      )
    }
  )

  if (grouped) {
    circlize::circos.trackPlotRegion(
      ylim = c(0, 1), track.height = 0.078, bg.border = NA,
      panel.fun = function(x, y) {
        i <- match(circlize::CELL_META$sector.index, df$.sector)
        up_label <- as.character(df$UpCount[[i]])
        down_label <- as.character(df$DownCount[[i]])
        up_count <- safe_numeric(df$UpCount[[i]])
        down_count <- safe_numeric(df$DownCount[[i]])
        group_total <- up_count + down_count
        width_total <- count_width(group_total, axis_max, count_x)
        up_width <- if (group_total > 0) width_total * up_count / group_total else 0
        down_width <- if (group_total > 0) width_total * down_count / group_total else 0
        if (df$UpCount[[i]] > 0) {
          circlize::circos.rect(
            0, 0.18,
            up_width, 0.82,
            col = palette$group[["Up-regulated"]], border = NA
          )
          circlize::circos.text(
            count_label_x(up_width, axis_max), 0.5, up_label,
            facing = sector_bending_facing(),
            niceFacing = TRUE,
            cex = track_label_cex, col = contrast_text_color(palette$group[["Up-regulated"]])
          )
        }
        if (df$DownCount[[i]] > 0) {
          circlize::circos.rect(
            up_width, 0.18,
            up_width + down_width, 0.82,
            col = palette$group[["Down-regulated"]], border = NA
          )
          circlize::circos.text(
            pmin(axis_max - 0.02, pmax(up_width + down_width / 2, up_width + 0.08)), 0.5, down_label,
            facing = sector_bending_facing(),
            niceFacing = TRUE,
            cex = track_label_cex, col = contrast_text_color(palette$group[["Down-regulated"]])
          )
        }
      }
    )
  } else {
    circlize::circos.trackPlotRegion(
      ylim = c(0, 1), track.height = 0.075, bg.border = NA,
      panel.fun = function(x, y) {
        i <- match(circlize::CELL_META$sector.index, df$.sector)
        label <- as.character(df$SelectCount[[i]])
        rect_width <- count_width(df$SelectCount[[i]], axis_max, count_x)
        circlize::circos.rect(
          0, 0.18,
          rect_width, 0.82,
          col = palette$selected, border = NA
        )
        circlize::circos.text(
          count_label_x(rect_width, axis_max), 0.5, label,
          facing = sector_bending_facing(),
          niceFacing = TRUE,
          cex = track_label_cex, col = contrast_text_color(palette$selected)
        )
      }
    )
  }

  circlize::circos.trackPlotRegion(
    ylim = c(0, 1), track.height = 0.44, bg.col = palette$rich_bg, bg.border = "white",
    panel.fun = function(x, y) {
      i <- match(circlize::CELL_META$sector.index, df$.sector)
      for (grid_y in seq(0.2, 1, by = 0.2)) {
        circlize::circos.lines(c(0, axis_max), c(grid_y, grid_y), col = palette$grid, lwd = 0.35)
      }
      circlize::circos.rect(
        0, 0, axis_max, df$RichFactor[[i]],
        col = class_colors[[df$ClassI[[i]]]], border = NA
      )
    }
  )

  draw_center_legend(grouped, palette)

  legend_fig <- c(
    legend_left_in / device_width,
    (legend_left_in + legend_width_in) / device_width,
    legend_bottom_in / device_height,
    (legend_bottom_in + legend_height_in) / device_height
  )
  graphics::par(fig = legend_fig, mar = c(0, 0, 0, 0), new = TRUE, xpd = NA, family = font_family)
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
  if (wide_layout) {
    class_lines <- length(class_legend_labels) + as.integer(nzchar(class_legend_title)) + 0.7
    significance_lines <- length(sig_info$legend_labels) + 1.7
    class_height_in <- class_lines * legend_line_in
    significance_height_in <- significance_lines * legend_line_in
    legend_group_gap_in <- max(0.30, 1.25 * legend_line_in)
    legend_group_height_in <- class_height_in + legend_group_gap_in + significance_height_in
    legend_group_top <- min(0.98, 0.5 + legend_group_height_in / (2 * max(legend_height_in, 0.1)))
    significance_top <- legend_group_top - (class_height_in + legend_group_gap_in) / max(legend_height_in, 0.1)
    graphics::legend(
      x = 0.02, y = legend_group_top,
      legend = class_legend_labels,
      fill = unname(class_colors[class_legend_names]),
      border = NA,
      bty = "n",
      cex = legend_cex,
      title = class_legend_title,
      xjust = 0, yjust = 1,
      xpd = FALSE
    )
    graphics::legend(
      x = 0.02, y = significance_top,
      legend = sig_info$legend_labels,
      pch = 21,
      pt.bg = sig_info$legend_colors,
      col = sig_info$legend_colors,
      pt.cex = max(1.1, 1.25 * legend_cex),
      bty = "n",
      cex = legend_cex,
      title = significance_title,
      xjust = 0, yjust = 1,
      xpd = FALSE
    )
  } else {
    graphics::legend(
      x = 0.02, y = 0.98,
      legend = class_legend_labels,
      fill = unname(class_colors[class_legend_names]),
      border = NA,
      bty = "n",
      cex = legend_cex,
      title = class_legend_title,
      xjust = 0, yjust = 1,
      xpd = FALSE
    )
    graphics::legend(
      x = 0.53, y = 0.98,
      legend = sig_info$legend_labels,
      pch = 21,
      pt.bg = sig_info$legend_colors,
      col = sig_info$legend_colors,
      pt.cex = max(1.1, 1.25 * legend_cex),
      bty = "n",
      cex = legend_cex,
      title = significance_title,
      xjust = 0, yjust = 1,
      xpd = FALSE
    )
  }
}

materialize_enhanced_plot <- function(plot_obj, width, height) {
  if (identical(plot_obj$kind, "difference")) {
    return(make_difference_bubble_plot(
      plot_obj$data,
      analysis_type = plot_obj$analysis_type,
      metric = plot_obj$metric,
      top_n = plot_obj$top_n,
      palette_id = plot_obj$palette_id,
      font_family = plot_obj$font_family,
      base_size = plot_obj$base_size,
      show_table_title = plot_obj$show_table_title,
      plot_width = width,
      plot_height = height
    ))
  }
  if (!identical(plot_obj$kind, "category")) {
    return(plot_obj$plot)
  }
  make_category_bar_plot(
    plot_obj$data,
    group_df = plot_obj$group_df,
    mode = plot_obj$mode,
    analysis_type = plot_obj$analysis_type,
    total_genes = plot_obj$total_genes,
    label_mode = plot_obj$label_mode,
    palette_id = plot_obj$palette_id,
    plot_width = width,
    plot_height = height,
    font_family = plot_obj$font_family,
    base_size = plot_obj$base_size,
    fonts = plot_obj$fonts %||% register_plot_fonts()
  )
}

print_or_draw_enhanced_plot <- function(plot_obj, width = 13, height = 10) {
  fonts <- plot_obj$fonts %||% register_plot_fonts()
  if (identical(plot_obj$kind, "circos")) {
    begin_plot_text_rendering(96)
    on.exit(showtext::showtext_end(), add = TRUE)
    draw_enrichment_circos(plot_obj)
  } else {
    plot <- materialize_enhanced_plot(plot_obj, width, height)
    draw_plot_with_fonts(plot, fonts = fonts, dpi = 96)
  }
}

open_plot_device <- function(file, width, height, device, dpi = 600) {
  if (device == "pdf") {
    if (capabilities("cairo")) {
      grDevices::cairo_pdf(filename = file, width = width, height = height, onefile = FALSE)
    } else {
      grDevices::pdf(file = file, width = width, height = height, onefile = FALSE, useDingbats = FALSE)
    }
  } else if (device == "png") {
    if (capabilities("cairo")) {
      grDevices::png(filename = file, width = width, height = height, units = "in", res = dpi, type = "cairo-png")
    } else {
      grDevices::png(filename = file, width = width, height = height, units = "in", res = dpi)
    }
  } else if (device == "svg") {
    grDevices::svg(filename = file, width = width, height = height)
  } else {
    stop("不支持的导出格式：", device)
  }
}

save_ggplot_file <- function(file, plot, width, height, device, dpi = 600, fonts = register_plot_fonts()) {
  open_plot_device(file, width, height, device, dpi = dpi)
  on.exit({
    try(showtext::showtext_end(), silent = TRUE)
    grDevices::dev.off()
  }, add = TRUE)
  begin_plot_text_rendering(dpi)
  grob <- prepare_plot_grob(plot, fonts)
  grid::grid.draw(grob)
  invisible(TRUE)
}

save_enhanced_plot <- function(file, plot_obj, width, height, device) {
  if (!identical(plot_obj$kind, "circos")) {
    plot <- materialize_enhanced_plot(plot_obj, width, height)
    save_ggplot_file(file, plot, width, height, device, fonts = plot_obj$fonts %||% register_plot_fonts())
    return(invisible(TRUE))
  }

  open_plot_device(file, width, height, device)
  on.exit({
    try(showtext::showtext_end(), silent = TRUE)
    grDevices::dev.off()
  }, add = TRUE)
  begin_plot_text_rendering(600)
  draw_enrichment_circos(plot_obj)
  invisible(TRUE)
}

dataset_meta <- load_dataset_config("dataset.config")

for (pkg_name in dataset_meta$package_name) {
  if (requireNamespace(pkg_name, quietly = TRUE)) {
    suppressPackageStartupMessages(
      library(pkg_name, character.only = TRUE, quietly = TRUE, warn.conflicts = FALSE)
    )
  }
}

species_choices <- stats::setNames(dataset_meta$package_name, dataset_meta$display_name)
default_species <- dataset_meta$package_name[[1]]

pathway2name <- load_pathway2name("~/Rscripts/enrichment/pathway2name.csv")
legacy_pathway_names <- load_legacy_kegg_names("kegg_legacy_pathway_names.csv")

# 定义UI（bslib 现代科研宽屏工作台）
app_theme <- bslib::bs_theme(
  version = 5,
  bg = "#F5F2EB",
  fg = "#2C2A26",
  primary = "#568C87",
  secondary = "#5C564E",
  success = "#568C87",
  info = "#616C8C",
  warning = "#C27803",
  danger = "#D95F18",
  base_font = "Microsoft YaHei, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif",
  "body-bg" = "#F5F2EB",
  "navbar-bg" = "#FAF8F4",
  "card-bg" = "#FAF8F4",
  "card-cap-bg" = "#FAF8F4",
  "card-border-color" = "#E2DDD3",
  "card-border-radius" = "0.75rem",
  "input-bg" = "#FCFBF8",
  "input-border-color" = "#D6D0C4",
  "accordion-bg" = "#FAF8F4",
  "accordion-button-bg" = "#FAF8F4",
  "accordion-button-active-bg" = "#EFECE4",
  "accordion-button-active-color" = "#3F6D68"
)

ui <- local({
  page_navbar_formals <- names(formals(bslib::page_navbar))
  navbar_args <- list(
    id = "main_tabs",
    title = div(
      class = "brand-title-block",
      div("GO/KEGG富集分析", class = "brand-title-main"),
      div("Enrichment Analysis", class = "brand-title-sub")
    ),
    window_title = paste0("GO/KEGG富集分析 v", APP_VERSION),
    theme = app_theme
  )
  if ("fillable" %in% page_navbar_formals) navbar_args$fillable <- FALSE
  if ("fluid" %in% page_navbar_formals) navbar_args$fluid <- TRUE
  if ("navbar_options" %in% getNamespaceExports("bslib") && "navbar_options" %in% page_navbar_formals) {
    navbar_args$navbar_options <- getExportedValue("bslib", "navbar_options")(
      bg = "#FAF8F4", theme = "light", underline = FALSE
    )
  } else {
    if ("bg" %in% page_navbar_formals) navbar_args$bg <- "#FAF8F4"
    if ("inverse" %in% page_navbar_formals) navbar_args$inverse <- FALSE
    if ("underline" %in% page_navbar_formals) navbar_args$underline <- FALSE
  }

  do.call(bslib::page_navbar, c(navbar_args, list(
  header = tagList(
    tags$head(
      tags$link(
        rel = "icon",
        href = "data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 32 32'><circle cx='16' cy='16' r='14' fill='%23568C87'/><path d='M9 17h14M16 10v14' stroke='white' stroke-width='3'/></svg>"
      ),
      tags$style(HTML("
        body {
          background-color: #F5F2EB;
          color: #2C2A26;
          min-height: 100vh;
          padding-bottom: 54px;
        }
        .navbar {
          background-color: #FAF8F4 !important;
          border-bottom: 1px solid #E2DDD3 !important;
          box-shadow: 0 1px 3px rgba(44, 42, 38, 0.05);
          padding-top: 0.45rem;
          padding-bottom: 0.45rem;
        }
        .navbar-brand {
          display: flex;
          align-items: center;
          margin-right: 1.5rem;
          padding-top: 0;
          padding-bottom: 0;
        }
        .brand-title-block {
          display: flex;
          flex-direction: column;
          justify-content: center;
        }
        .brand-title-main {
          font-size: 16px;
          font-weight: 700;
          color: #2C2A26;
          line-height: 1.2;
        }
        .brand-title-sub {
          font-size: 11px;
          color: #6B655C;
          letter-spacing: 0.2px;
          line-height: 1.2;
          margin-top: 2px;
        }
        .navbar-nav .nav-link {
          border-radius: 0.5rem;
          padding: 0.42rem 0.85rem !important;
          margin: 0 2px;
          font-weight: 500;
          font-size: 0.9rem;
          color: #5C564E !important;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .navbar-nav .nav-link:hover {
          background-color: #EFECE4;
          color: #2C2A26 !important;
        }
        .navbar-nav .nav-link.active {
          background-color: #568C87 !important;
          color: #FAF8F4 !important;
          box-shadow: 0 1px 3px rgba(86, 140, 135, 0.30);
        }
        .status-pill {
          display: inline-flex;
          align-items: center;
          gap: 5px;
          padding: 0.28rem 0.65rem;
          border-radius: 999px;
          font-size: 12px;
          font-weight: 500;
          border: 1px solid #DFD9CE;
          background: #F2EFE7;
          color: #4A463F;
        }
        .status-pill-teal {
          background: #EBF3F2;
          border-color: #BFD7D4;
          color: #3F6D68;
        }
        .status-pill-up {
          background: #FBEAE8;
          border-color: #EFC6C2;
          color: #C83E37;
        }
        .status-pill-down {
          background: #E8F1FA;
          border-color: #C3D9F0;
          color: #2563EB;
        }
        .card {
          background-color: #FAF8F4;
          box-shadow: 0 1px 3px rgba(44, 42, 38, 0.05);
          border-color: #E2DDD3;
        }
        .card-header {
          background-color: #FAF8F4;
          border-bottom: 1px solid #EAE5DB;
          font-weight: 600;
          color: #2C2A26;
        }
        .bslib-sidebar-layout {
          border-radius: 0.75rem;
          border: 1px solid #E2DDD3;
          background-color: #F5F2EB;
        }
        .bslib-sidebar-layout > .sidebar {
          background-color: #FAF8F4;
          border-right: 1px solid #E2DDD3;
        }
        .bslib-sidebar-layout > .sidebar .sidebar-content {
          overflow-x: visible;
        }
        .bslib-sidebar-layout > .main {
          background-color: #F5F2EB;
          padding: 1rem;
        }
        .workbench-page {
          padding: 1rem 1.25rem 1.25rem 1.25rem;
        }
        .callout-tip {
          background-color: #EBF3F2;
          border: 1px solid #C5DCD9;
          border-left: 4px solid #568C87;
          border-radius: 0.5rem;
          padding: 0.75rem 0.9rem;
          font-size: 13px;
          color: #2E524E;
        }
        .callout-warn {
          background-color: #FAF1DF;
          border: 1px solid #EBD5AD;
          border-left: 4px solid #C27803;
          border-radius: 0.5rem;
          padding: 0.75rem 0.9rem;
          font-size: 13px;
          color: #6B4208;
        }
        .callout-muted {
          background-color: #F2EFE7;
          border: 1px solid #DFD9CE;
          border-radius: 0.5rem;
          padding: 0.75rem 0.9rem;
          font-size: 12.5px;
          color: #5C564E;
        }
        .kpi-card {
          background: #FAF8F4;
          border: 1px solid #E2DDD3;
          border-radius: 0.75rem;
          padding: 0.85rem 1rem;
          box-shadow: 0 1px 2px rgba(44, 42, 38, 0.04);
        }
        .kpi-label {
          font-size: 12px;
          color: #6B655C;
          margin-bottom: 0.25rem;
        }
        .kpi-value {
          font-size: 1.35rem;
          font-weight: 700;
          line-height: 1.2;
          font-variant-numeric: tabular-nums;
          color: #2C2A26;
        }
        .kpi-note {
          font-size: 12px;
          color: #6B655C;
          margin-top: 0.25rem;
        }
        .plot-pan-viewport {
          width: 100%;
          height: min(68vh, 760px);
          min-height: 420px;
          overflow: auto;
          overscroll-behavior: contain;
          cursor: grab;
          background-color: #F2EFE7;
          background-image:
            linear-gradient(45deg, #EAE5DA 25%, transparent 25%),
            linear-gradient(-45deg, #EAE5DA 25%, transparent 25%),
            linear-gradient(45deg, transparent 75%, #EAE5DA 75%),
            linear-gradient(-45deg, transparent 75%, #EAE5DA 75%);
          background-size: 20px 20px;
          background-position: 0 0, 0 10px, 10px -10px, -10px 0;
          border: 1px solid #D6D0C4;
          border-radius: 0.5rem;
          touch-action: none;
        }
        .card.bslib-full-screen .plot-pan-viewport {
          height: calc(100vh - 180px);
          max-height: none;
        }
        .plot-pan-viewport.is-panning {
          cursor: grabbing;
          user-select: none;
        }
        .plot-pan-stage {
          display: grid;
          place-items: center;
          width: max-content;
          height: max-content;
          min-width: 100%;
          min-height: 100%;
          padding: 20px;
          box-sizing: border-box;
        }
        .plot-fixed-canvas {
          flex: 0 0 auto;
          background: #FFFFFF;
          box-shadow: 0 2px 10px rgba(44, 42, 38, 0.14);
        }
        .plot-fixed-canvas .shiny-plot-output,
        .plot-fixed-canvas img {
          display: block;
          width: 100% !important;
          height: 100% !important;
        }
        .empty-state-box {
          min-height: 360px;
          display: flex;
          flex-direction: column;
          align-items: center;
          justify-content: center;
          text-align: center;
          color: #6B655C;
          padding: 2rem;
          border: 1.5px dashed #CFC9BC;
          border-radius: 0.75rem;
          background: #F2EFE7;
        }
        pre.shiny-text-output {
          background-color: #F2EFE7;
          border: 1px solid #DFD9CE;
          border-radius: 0.5rem;
          padding: 0.75rem;
          font-size: 12.5px;
          color: #2C2A26;
          white-space: pre-wrap;
        }
        .form-control, .form-select, .selectize-input,
        .bootstrap-select > .dropdown-toggle {
          background-color: #FCFBF8 !important;
          border-color: #D6D0C4 !important;
          color: #2C2A26 !important;
        }
        .selectize-dropdown,
        .bootstrap-select .dropdown-menu {
          background-color: #FCFBF8 !important;
          border-color: #D6D0C4 !important;
          color: #2C2A26 !important;
          z-index: 1080 !important;
        }
        table.dataTable {
          background-color: #FAF8F4 !important;
          color: #2C2A26 !important;
        }
        table.dataTable thead th,
        table.dataTable tbody td {
          white-space: nowrap;
        }
        table.dataTable thead th {
          background-color: #EFECE4 !important;
          color: #2C2A26 !important;
          border-bottom-color: #D6D0C4 !important;
          min-width: 96px;
          padding-left: 12px !important;
          padding-right: 26px !important;
        }
        table.dataTable tbody tr {
          background-color: #FAF8F4 !important;
        }
        table.dataTable.stripe tbody tr.odd,
        table.dataTable.display tbody tr.odd {
          background-color: #F4F1EA !important;
        }
        table.dataTable.hover tbody tr:hover,
        table.dataTable.display tbody tr:hover {
          background-color: #EAE5DA !important;
        }
        .dataTables_wrapper .dataTables_filter input,
        .dataTables_wrapper .dataTables_length select {
          background-color: #FCFBF8 !important;
          border: 1px solid #D6D0C4 !important;
          border-radius: 0.375rem;
          color: #2C2A26 !important;
          padding: 0.25rem 0.5rem;
        }
        .dataTables_wrapper .dataTables_length select {
          padding-right: 1.75rem !important;
          min-width: 4.5rem;
        }
        .accordion-item, .accordion-button, .accordion-body {
          background-color: #FAF8F4;
          color: #2C2A26;
          border-color: #E2DDD3;
        }
        .accordion-button:not(.collapsed) {
          background-color: #EFECE4;
          color: #3F6D68;
        }
        #shiny-notification-panel {
          top: auto;
          bottom: 56px;
          right: 24px;
          width: auto;
          max-width: 480px;
          z-index: 2000;
        }
        .shiny-notification:has(.progress) {
          min-width: 420px;
          background: #FAF8F4;
          border: 2px solid #568C87;
          border-radius: 0.75rem;
          box-shadow: 0 12px 30px rgba(44, 42, 38, 0.16);
          padding: 1rem 1.15rem;
          opacity: 1;
        }
        .shiny-progress-notification .progress {
          height: 12px;
          border-radius: 999px;
          background-color: #E2DDD3;
          margin-top: 8px;
          margin-bottom: 8px;
        }
        .progress-bar,
        .shiny-progress-notification .progress-bar {
          background-color: #568C87 !important;
          background-image: linear-gradient(45deg, rgba(250,248,244,.25) 25%, transparent 25%, transparent 50%, rgba(250,248,244,.25) 50%, rgba(250,248,244,.25) 75%, transparent 75%, transparent);
          background-size: 1rem 1rem;
          transition: width 0.25s ease;
        }
        .shiny-progress-notification .progress-text {
          font-size: 14px;
          color: #2C2A26;
        }
        .shiny-progress-notification .progress-message {
          font-weight: 700;
          color: #3F6D68;
          display: block;
          margin-bottom: 2px;
        }
        .shiny-progress-notification .progress-detail {
          font-size: 13px;
          color: #5C564E;
        }
        .slim-footer {
          position: fixed;
          bottom: 0;
          left: 0;
          right: 0;
          z-index: 1030;
          background-color: #FAF8F4;
          border-top: 1px solid #E2DDD3;
          padding: 0.55rem 1.5rem;
          font-size: 12px;
          color: #6B655C;
          box-shadow: 0 -1px 4px rgba(44, 42, 38, 0.04);
        }
        .slim-footer a {
          color: #467772;
          text-decoration: none;
        }
        .slim-footer a:hover {
          text-decoration: underline;
        }
        .minicolors-panel {
          z-index: 1080 !important;
        }
        .btn-primary, .btn-success {
          background-color: #568C87 !important;
          border-color: #568C87 !important;
          color: #FAF8F4 !important;
        }
        .btn-primary:hover, .btn-primary:focus, .btn-primary:active,
        .btn-success:hover, .btn-success:focus, .btn-success:active {
          background-color: #467772 !important;
          border-color: #467772 !important;
          color: #FAF8F4 !important;
        }
        .btn-outline-primary {
          color: #467772 !important;
          border-color: #568C87 !important;
        }
        .btn-outline-primary:hover, .btn-outline-primary:focus {
          background-color: #568C87 !important;
          border-color: #568C87 !important;
          color: #FAF8F4 !important;
        }
        .page-item.active .page-link {
          background-color: #568C87 !important;
          border-color: #568C87 !important;
          color: #FAF8F4 !important;
        }
        .shiny-input-container .input-group .btn-file,
        .btn-file {
          background-color: #568C87 !important;
          border-color: #568C87 !important;
          color: #FAF8F4 !important;
          font-weight: 500;
        }
        .shiny-input-container .input-group .btn-file:hover,
        .shiny-input-container .input-group .btn-file:focus,
        .shiny-input-container .input-group .btn-file:active,
        .btn-file:hover, .btn-file:focus, .btn-file:active {
          background-color: #467772 !important;
          border-color: #467772 !important;
          color: #FAF8F4 !important;
        }
      ")),
      tags$script(HTML("
        (function(){
          var active=null;
          function beginPan(e){
            var v=e.target.closest('.plot-pan-viewport'); if(!v || e.button!==0) return;
            active={v:v,x:e.clientX,y:e.clientY,left:v.scrollLeft,top:v.scrollTop};
            v.classList.add('is-panning');
            if(e.pointerId!==undefined && v.setPointerCapture){try{v.setPointerCapture(e.pointerId);}catch(ignore){}}
            e.preventDefault();
          }
          function movePan(e){
            if(!active) return; active.v.scrollLeft=active.left-(e.clientX-active.x); active.v.scrollTop=active.top-(e.clientY-active.y);
            e.preventDefault();
          }
          function stopPan(){if(active){active.v.classList.remove('is-panning');active=null;}}
          document.addEventListener('pointerdown',beginPan); document.addEventListener('pointermove',movePan);
          document.addEventListener('pointerup',stopPan); document.addEventListener('pointercancel',stopPan);
          document.addEventListener('mousedown',function(e){if(!active)beginPan(e);}); document.addEventListener('mousemove',movePan); document.addEventListener('mouseup',stopPan);
          document.addEventListener('wheel',function(e){var v=e.target.closest('.plot-pan-viewport');if(v&&e.shiftKey){v.scrollLeft+=e.deltaY;e.preventDefault();}},{passive:false});
          document.addEventListener('shiny:value',function(e){if(e.name==='basic_plot_ui'||e.name==='enhanced_plot_ui'){setTimeout(function(){document.querySelectorAll('.plot-pan-viewport').forEach(function(v){v.scrollLeft=0;v.scrollTop=0;});},60);}});
        })();
        if (window.Shiny) {
          Shiny.addCustomMessageHandler('toggleRunBtn', function(msg) {
            var btn = document.getElementById('run_enrichment');
            if (!btn) return;
            if (msg.disabled) {
              btn.disabled = true;
              btn.dataset.origHtml = btn.innerHTML;
              btn.innerHTML = '<i class=\"fa fa-spinner fa-spin\"></i> GO/KEGG 富集计算中...';
            } else {
              btn.disabled = false;
              if (btn.dataset.origHtml) btn.innerHTML = btn.dataset.origHtml;
            }
          });
        }
      "))
    )
  ),

  footer = tags$footer(
    class = "slim-footer",
    div(
      class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
      span("GO/KEGG富集分析平台 | 作者：朱云涛（北京林业大学园林学院）"),
      span(
        "邮箱：",
        tags$a("yuntaozhu1997@gmail.com", href = "mailto:yuntaozhu1997@gmail.com"),
        "  |  ",
        span(paste0("App v", APP_VERSION, " · clusterProfiler v", CLUSTERPROFILER_VERSION), class = "app-version-badge"),
        "  |  最后更新: 2026-12-11"
      )
    )
  ),

  # 1. 数据导入
  bslib::nav_panel(
    title = "1. 数据导入",
    value = "data_import",
    icon = icon("upload"),
    div(
      class = "workbench-page",
      bslib::layout_columns(
        col_widths = c(5, 7),
        bslib::card(
          bslib::card_header("基因 ID 输入与物种配置"),
          bslib::card_body(
            class = "d-flex flex-column justify-content-between gap-3",
            div(
              radioButtons(
                "input_method", "选择输入方式：",
                choices = list("上传文件" = "file", "文本输入" = "text"),
                selected = "text",
                inline = TRUE
              ),
              conditionalPanel(
                condition = "input.input_method == 'file'",
                div(
                  class = "callout-tip mb-3",
                  tags$strong("可直接上传差异分析结果 CSV 表格", class = "d-block mb-1"),
                  "检测到 Gene_ID 与 Regulation（或 Direction）列时，将自动保留 Up/Down、排除 NS，并读取增强图分组。"
                ),
                fileInput(
                  "gene_file", "选择文件（支持 CSV, TSV, XLS, XLSX, TXT）：",
                  accept = c(".csv", ".tsv", ".xls", ".xlsx", ".txt"),
                  width = "100%"
                ),
                div(
                  class = "callout-muted mb-3",
                  "普通基因列表默认读取 Gene_ID / gene_id 或第一列；标准差异分析表若含 Regulation / Direction 列，将自动保留 Up/Down、排除 NS，并作为增强版锁定分组。"
                )
              ),
              conditionalPanel(
                condition = "input.input_method == 'text'",
                textAreaInput(
                  "gene_text", "基因ID（每行一个）：",
                  placeholder = "例如：\nLily07G02690.1\nLily03G01234.1\n...",
                  rows = 10, width = "100%"
                ),
                div(class = "callout-muted mb-3", "请每行输入一个基因 ID，确认时将自动去重并清理空白。")
              ),
              selectInput(
                "species", "选择注释数据库：",
                choices = species_choices,
                selected = default_species,
                width = "100%"
              )
            ),
            actionButton("confirm_input", "确认输入", icon = icon("check"), class = "btn btn-primary btn-lg w-100")
          )
        ),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header("数据库示例与导入概览"),
          bslib::card_body(
            div(
              class = "mb-3",
              tags$div("当前数据库序列 ID 格式提示：", class = "fw-semibold text-dark mb-1"),
              verbatimTextOutput("species_id_hint")
            ),
            hr(class = "my-2"),
            conditionalPanel(
              condition = "output.data_loaded",
              div(
                tags$div("数据导入概览", class = "fw-semibold mb-2", style = "color: #3F6D68;"),
                verbatimTextOutput("data_summary")
              )
            ),
            conditionalPanel(
              condition = "!output.data_loaded",
              div(
                class = "empty-state-box",
                icon("upload", class = "fa-3x mb-3 text-secondary"),
                h5("尚未确认基因数据", class = "text-dark mb-1"),
                p("请在左侧上传文件或输入基因 ID，选择注释数据库后点击「确认输入」。", class = "mb-0")
              )
            )
          )
        )
      )
    )
  ),

  # 2. 富集分析
  bslib::nav_panel(
    title = "2. 富集分析",
    value = "enrichment",
    icon = icon("chart-line"),
    div(
      class = "workbench-page",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          width = 320,
          open = "desktop",
          h6("GO & KEGG 一键分析", class = "fw-bold mb-2"),
          conditionalPanel(
            condition = "output.data_loaded",
            div(
              class = "callout-tip mb-3",
              "使用当前已导入的基因集合依次执行 GO 与 KEGG 富集分析，单项失败不阻断另一项。"
            ),
            actionButton(
              "run_enrichment", "运行GO和KEGG富集分析",
              icon = icon("play"),
              class = "btn btn-primary btn-lg w-100"
            ),
            conditionalPanel(
              condition = "output.analysis_running",
              div(
                class = "callout-tip mt-3 fw-semibold",
                icon("spinner", class = "fa-spin"),
                " 正在依次运行 GO 和 KEGG 富集分析..."
              )
            ),
            conditionalPanel(
              condition = "output.analysis_attempted || output.go_done || output.kegg_done",
              hr(class = "my-3"),
              h6("分析状态", class = "fw-bold mb-2"),
              uiOutput("analysis_status_ui")
            )
          ),
          conditionalPanel(
            condition = "!output.data_loaded",
            div(
              class = "callout-warn",
              tags$strong("请先导入基因数据", class = "d-block text-danger mb-1"),
              "请先前往「1. 数据导入」页面上传或输入基因 ID 并点击确认。"
            )
          )
        ),
        div(
          conditionalPanel(
            condition = "!output.data_loaded",
            bslib::card(
              bslib::card_body(
                div(
                  class = "empty-state-box",
                  icon("circle-exclamation", class = "fa-3x mb-3 text-danger"),
                  h4("请先导入基因数据", class = "text-danger mb-1"),
                  p("请前往「1. 数据导入」页面上传文件或粘贴基因 ID 列表。", class = "mb-0")
                )
              )
            )
          ),
          conditionalPanel(
            condition = "output.data_loaded && (output.analysis_attempted || output.go_done || output.kegg_done)",
            bslib::card(
              full_screen = TRUE,
              bslib::card_header("分析简报与质控汇总"),
              bslib::card_body(
                uiOutput("analysis_report_ui")
              )
            )
          ),
          conditionalPanel(
            condition = "output.data_loaded && !(output.analysis_attempted || output.go_done || output.kegg_done)",
            bslib::card(
              bslib::card_body(
                div(
                  class = "empty-state-box",
                  icon("chart-line", class = "fa-3x mb-3 text-secondary"),
                  h5("数据已就绪，等待运行富集分析", class = "text-dark mb-1"),
                  p("点击左侧「运行GO和KEGG富集分析」按钮后，此处将展示分析简报与指标卡。", class = "mb-0")
                )
              )
            )
          )
        )
      )
    )
  ),

  # 3. GO结果
  bslib::nav_panel(
    title = "3. GO结果",
    value = "go_results",
    icon = icon("table"),
    div(
      class = "workbench-page",
      conditionalPanel(
        condition = "output.go_done",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 320,
            open = "desktop",
            h6("GO 结果摘要", class = "fw-bold mb-2"),
            verbatimTextOutput("go_summary"),
            hr(class = "my-2"),
            h6("表格阈值筛选", class = "fw-bold mb-2"),
            checkboxInput("go_filter", "启用阈值筛选", value = FALSE),
            conditionalPanel(
              condition = "input.go_filter",
              div(
                class = "callout-muted mb-2",
                numericInput("go_pval_filter", "P值阈值：", value = 0.05, min = 0, max = 1, step = 0.01),
                numericInput("go_qval_filter", "Q值阈值：", value = 0.2, min = 0, max = 1, step = 0.01)
              )
            ),
            hr(class = "my-2"),
            downloadButton("download_go", "下载GO结果 (CSV)", class = "btn btn-primary w-100")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("GO 富集分析结果表"),
            bslib::card_body(
              DT::dataTableOutput("go_table")
            )
          )
        )
      ),
      conditionalPanel(
        condition = "!output.go_done",
        bslib::card(
          bslib::card_body(
            div(
              class = "empty-state-box",
              icon("table", class = "fa-3x mb-3 text-danger"),
              h4("暂无GO分析结果", class = "text-danger mb-1"),
              p("请先前往「2. 富集分析」页面运行 GO 富集分析。", class = "mb-0")
            )
          )
        )
      )
    )
  ),

  # 4. KEGG结果
  bslib::nav_panel(
    title = "4. KEGG结果",
    value = "kegg_results",
    icon = icon("diagram-project"),
    div(
      class = "workbench-page",
      conditionalPanel(
        condition = "output.kegg_done",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 330,
            open = "desktop",
            h6("KEGG 结果摘要", class = "fw-bold mb-2"),
            verbatimTextOutput("kegg_summary"),
            hr(class = "my-2"),
            h6("植物适用性与阈值筛选", class = "fw-bold mb-2"),
            checkboxInput(
              "kegg_plant_filter_result",
              "智能排除植物不适用的KEGG通路（推荐）",
              value = TRUE
            ),
            uiOutput("kegg_plant_filter_status"),
            checkboxInput("kegg_filter", "启用阈值筛选", value = FALSE),
            conditionalPanel(
              condition = "input.kegg_filter",
              div(
                class = "callout-muted mb-2",
                numericInput("kegg_pval_filter", "P值阈值：", value = 0.05, min = 0, max = 1, step = 0.01),
                numericInput("kegg_qval_filter", "Q值阈值：", value = 0.2, min = 0, max = 1, step = 0.01)
              )
            ),
            hr(class = "my-2"),
            h6("下载结果表格", class = "fw-bold mb-2"),
            div(
              class = "d-flex flex-column gap-2",
              downloadButton("download_kegg_plant_filtered", "下载植物适用KEGG结果", class = "btn btn-primary w-100"),
              downloadButton("download_kegg", "下载原始KEGG结果", class = "btn btn-outline-primary w-100")
            )
          ),
          div(
            class = "d-flex flex-column gap-3",
            bslib::card(
              full_screen = TRUE,
              bslib::card_header("KEGG 富集分析结果表"),
              bslib::card_body(
                DT::dataTableOutput("kegg_table")
              )
            ),
            conditionalPanel(
              condition = "input.kegg_plant_filter_result",
              bslib::accordion(
                id = "kegg_excluded_accordion",
                open = FALSE,
                bslib::accordion_panel(
                  title = "查看智能排除明细",
                  icon = icon("filter"),
                  DT::dataTableOutput("kegg_excluded_table")
                )
              )
            )
          )
        )
      ),
      conditionalPanel(
        condition = "!output.kegg_done",
        bslib::card(
          bslib::card_body(
            div(
              class = "empty-state-box",
              icon("diagram-project", class = "fa-3x mb-3 text-danger"),
              h4("暂无KEGG分析结果", class = "text-danger mb-1"),
              p("请先前往「2. 富集分析」页面运行 KEGG 富集分析。", class = "mb-0")
            )
          )
        )
      )
    )
  ),

  # 5. 基础可视化
  bslib::nav_panel(
    title = "5. 基础可视化",
    value = "visualization",
    icon = icon("chart-bar"),
    div(
      class = "workbench-page",
      conditionalPanel(
        condition = "output.go_done || output.kegg_done",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 360,
            open = "desktop",
            h6("基础版可视化参数", class = "fw-bold mb-2"),
            actionButton("generate_plot", "生成图表", icon = icon("play"), class = "btn btn-primary w-100 mb-3"),
            bslib::accordion(
              id = "basic_param_accordion",
              open = c("数据与筛选", "外观与配色"),
              multiple = TRUE,
              bslib::accordion_panel(
                title = "数据与筛选",
                radioButtons(
                  "plot_type", "选择要可视化的数据：",
                  choices = list("GO分析结果" = "go", "KEGG分析结果" = "kegg"),
                  selected = "go"
                ),
                conditionalPanel(
                  condition = "input.plot_type == 'kegg'",
                  radioButtons(
                    "basic_kegg_data_source", "KEGG通路来源：",
                    choices = list(
                      "智能排除植物不适用条目（推荐）" = "filtered",
                      "使用原始KEGG结果" = "raw"
                    ),
                    selected = "filtered"
                  ),
                  uiOutput("basic_kegg_filter_status")
                ),
                conditionalPanel(
                  condition = "input.plot_type == 'go'",
                  radioButtons(
                    "go_ontology", "选择GO Ontology：",
                    choices = list(
                      "不分类" = "none",
                      "按照BP/MF/CC分类" = "by_ontology",
                      "只显示BP" = "BP",
                      "只显示MF" = "MF",
                      "只显示CC" = "CC"
                    ),
                    selected = "none"
                  )
                ),
                selectInput(
                  "chart_type", "选择图表类型：",
                  choices = list("点图(Dotplot)" = "dotplot", "柱状图(Barplot)" = "barplot"),
                  selected = "dotplot"
                ),
                bslib::layout_columns(
                  col_widths = c(6, 6),
                  numericInput("plot_pval", "P值阈值：", value = 0.05, min = 0, max = 1, step = 0.01),
                  numericInput("plot_qval", "Q值阈值：", value = 0.2, min = 0, max = 1, step = 0.01)
                ),
                numericInput("top_n", "显示前N个条目：", value = 20, min = 1, max = 100, step = 1)
              ),
              bslib::accordion_panel(
                title = "外观与配色",
                selectInput(
                  "gg_theme", "选择主题：",
                  choices = c("nature", "bw", "classic", "minimal", "gray", "light", "void"),
                  selected = "nature"
                ),
                radioButtons(
                  "y_label_mode", "左侧坐标轴标签：",
                  choices = list(
                    "通路ID号" = "id",
                    "通路名称" = "name",
                    "通路ID+名称" = "id_name"
                  ),
                  selected = "name"
                ),
                bslib::layout_columns(
                  col_widths = c(6, 6),
                  colourpicker::colourInput("low_color", "低值颜色：", value = "#3498DB"),
                  colourpicker::colourInput("high_color", "高值颜色：", value = "#E74C3C")
                ),
                bslib::layout_columns(
                  col_widths = c(6, 6),
                  selectInput(
                    "font_family", "选择字体：",
                    choices = list(
                      "Times New Roman + 宋体" = "times_simsun",
                      "Arial + 宋体" = "arial_simsun"
                    ),
                    selected = "times_simsun"
                  ),
                  numericInput(
                    "font_size", "基础字号(pt)：",
                    value = 14, min = 6, max = 24, step = 0.5
                  )
                ),
                bslib::layout_columns(
                  col_widths = c(6, 6),
                  numericInput("plot_width", "宽度(英寸)：", value = 12, min = 6, max = 20, step = 1),
                  numericInput("plot_height", "高度(英寸)：", value = 8, min = 4, max = 16, step = 1)
                )
              ),
              bslib::accordion_panel(
                title = "标题、图例与坐标轴",
                checkboxInput("show_plot_title", "显示图表标题", TRUE),
                textInput("plot_title_text", "图表标题内容：", value = ""),
                checkboxInput("show_color_legend", "显示显著性图例(-log10(p.adjust))", TRUE),
                textInput("color_legend_title", "显著性图例标题：", value = "-log10(p.adjust)"),
                checkboxInput("show_size_legend", "显示基因数量图例", TRUE),
                textInput("size_legend_title", "基因数量图例标题：", value = "Gene Count"),
                checkboxInput("show_axis_titles", "显示坐标轴标题", value = TRUE),
                conditionalPanel(
                  condition = "input.show_axis_titles",
                  textInput("x_axis_title", "X轴标题：", value = "Gene Count"),
                  textInput("y_axis_title", "Y轴标题：", value = "Term")
                )
              )
            ),
            conditionalPanel(
              condition = "output.plot_generated",
              hr(class = "my-2"),
              h6("导出图表 (PDF / PNG / SVG)", class = "fw-bold mb-2"),
              bslib::layout_columns(
                col_widths = c(4, 4, 4),
                downloadButton("download_pdf", "PDF", class = "btn btn-primary btn-sm w-100"),
                downloadButton("download_png", "PNG", class = "btn btn-outline-primary btn-sm w-100"),
                downloadButton("download_svg", "SVG", class = "btn btn-outline-primary btn-sm w-100")
              )
            )
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header(
              class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
              span("基础版可视化画布（支持滚轮、鼠标拖拽浏览大图及右下角全屏放大）"),
              div(
                class = "d-flex align-items-center gap-2",
                uiOutput("basic_plot_header_badge"),
                tags$button(
                  type = "button",
                  class = "btn btn-primary btn-sm",
                  onclick = "var b=document.getElementById('generate_plot');if(b){b.click();}",
                  icon("play"), " 生成图表"
                )
              )
            ),
            bslib::card_body(
              conditionalPanel(
                condition = "output.plot_generated",
                uiOutput("basic_plot_ui")
              ),
              conditionalPanel(
                condition = "!output.plot_generated",
                div(
                  class = "empty-state-box",
                  icon("chart-bar", class = "fa-3x mb-3 text-secondary"),
                  h5("请设置参数并生成图表", class = "text-dark mb-1"),
                  p("在左侧调整筛选条件、颜色或字体后，点击「生成图表」即可在此预览与导出。", class = "mb-0")
                )
              )
            )
          )
        )
      ),
      conditionalPanel(
        condition = "!output.go_done && !output.kegg_done",
        bslib::card(
          bslib::card_body(
            div(
              class = "empty-state-box",
              icon("chart-bar", class = "fa-3x mb-3 text-danger"),
              h4("请先完成富集分析", class = "text-danger mb-1"),
              p("请先前往「2. 富集分析」页面运行 GO 或 KEGG 富集分析。", class = "mb-0")
            )
          )
        )
      )
    )
  ),

  # 6. 增强可视化
  bslib::nav_panel(
    title = "6. 增强可视化",
    value = "visualization_enhanced",
    icon = icon("circle-notch"),
    div(
      class = "workbench-page",
      conditionalPanel(
        condition = "output.go_done || output.kegg_done",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 380,
            open = "desktop",
            h6("增强版可视化参数", class = "fw-bold mb-2"),
            actionButton("generate_enhanced_plot", "生成增强图表", icon = icon("play"), class = "btn btn-primary w-100 mb-3"),
            bslib::accordion(
              id = "enhanced_param_accordion",
              open = c("数据与图形", "分组与筛选"),
              multiple = TRUE,
              bslib::accordion_panel(
                title = "数据与图形",
                radioButtons(
                  "enhanced_data_type", "选择要可视化的数据：",
                  choices = list("GO分析结果" = "go", "KEGG分析结果" = "kegg"),
                  selected = "go"
                ),
                conditionalPanel(
                  condition = "input.enhanced_data_type == 'kegg'",
                  radioButtons(
                    "enhanced_kegg_data_source", "KEGG通路来源：",
                    choices = list(
                      "智能排除植物不适用条目（推荐）" = "filtered",
                      "使用原始KEGG结果" = "raw"
                    ),
                    selected = "filtered"
                  ),
                  uiOutput("enhanced_kegg_filter_status")
                ),
                selectInput(
                  "enhanced_plot_type", "增强图类型：",
                  choices = list(
                    "分类柱状图" = "category_bar",
                    "富集分析circos图" = "circos",
                    "富集差异气泡图" = "difference_bubble"
                  ),
                  selected = "category_bar"
                ),
                conditionalPanel(
                  condition = "input.enhanced_plot_type == 'category_bar'",
                  radioButtons(
                    "enhanced_bar_mode", "分类柱状图形式：",
                    choices = list(
                      "不分组（默认）" = "plain",
                      "上调/下调肩并肩式" = "dodge",
                      "上调/下调堆叠式" = "stack"
                    ),
                    selected = "plain"
                  )
                ),
                conditionalPanel(
                  condition = "input.enhanced_plot_type == 'circos'",
                  radioButtons(
                    "enhanced_circos_mode", "circos图形式：",
                    choices = list(
                      "区分上调/下调" = "grouped",
                      "不区分上调/下调" = "plain"
                    ),
                    selected = "grouped"
                  ),
                  div(
                    class = "callout-warn mb-2",
                    tags$strong("circos图解读", class = "d-block mb-1"),
                    tags$ul(
                      class = "mb-0 ps-3",
                      tags$li("每个扇区代表一个GO条目或KEGG通路；外圈彩色块表示所属GO本体或KEGG Class I，扇区先按大类分组，再在大类内按Rich Factor从高到低排列。"),
                      tags$li("最外侧标尺为基因数量的对数刻度，1、10、100、1000用于比较不同扇区中色块长度对应的数量级。"),
                      tags$li("显著性色块用颜色深浅表示-log10(p/q值)：颜色越深，富集显著性越强；色块内数字为该条目的背景或注释基因数。"),
                      tags$li("区分上调/下调时，中间红蓝色块分别表示上调和下调富集基因数；不区分时显示选中基因数。"),
                      tags$li("最内层柱高表示Rich Factor，柱越高说明输入基因在该条目背景中的占比越高。"),
                      tags$li("建议仅显示通路ID，并将条目数控制在20以内，以获得最接近发表图的排版。")
                    )
                  )
                ),
                conditionalPanel(
                  condition = "input.enhanced_plot_type == 'difference_bubble'",
                  checkboxInput("enhanced_show_bubble_title", "显示右侧Top条目标题", value = TRUE),
                  div(
                    class = "callout-tip mb-2",
                    tags$strong("气泡图解读", class = "d-block mb-1"),
                    tags$ul(
                      class = "mb-0 ps-3",
                      tags$li("横轴为上下调方向分数：(上调基因数-下调基因数)/(上调基因数+下调基因数)，越靠右越偏上调，越靠左越偏下调。"),
                      tags$li("纵轴为所选显著性指标的-log10值，越高说明富集越显著；水平参考线对应0.05阈值。"),
                      tags$li("气泡大小表示富集基因数量，颜色表示GO本体或KEGG Class I；右侧表格列出当前Top条目的ID和Description。")
                    )
                  )
                )
              ),
              bslib::accordion_panel(
                title = "分组与筛选",
                tags$div("分组文件", class = "fw-semibold mb-1"),
                conditionalPanel(
                  condition = "input.enhanced_plot_type == 'difference_bubble' || (input.enhanced_plot_type == 'category_bar' && input.enhanced_bar_mode != 'plain') || (input.enhanced_plot_type == 'circos' && input.enhanced_circos_mode != 'plain')",
                  conditionalPanel(
                    condition = "output.auto_group_loaded",
                    div(
                      class = "callout-tip mb-2",
                      icon("circle-check"),
                      " ",
                      textOutput("auto_group_status", inline = TRUE)
                    )
                  ),
                  conditionalPanel(
                    condition = "!output.auto_group_loaded",
                    fileInput(
                      "enhanced_group_file", "上传上调/下调分组文件：",
                      accept = c(".csv", ".tsv", ".txt", ".xls", ".xlsx"),
                      width = "100%"
                    ),
                    downloadButton("download_group_template", "下载分组文件模板", class = "btn btn-outline-primary btn-sm w-100"),
                    div(class = "callout-muted mt-2 mb-2", "模板字段：gene_id, group；建议group填写up或down。")
                  )
                ),
                conditionalPanel(
                  condition = "(input.enhanced_plot_type == 'category_bar' && input.enhanced_bar_mode == 'plain') || (input.enhanced_plot_type == 'circos' && input.enhanced_circos_mode == 'plain')",
                  div(class = "callout-muted mb-2", "当前不分组图不需要上传分组文件。")
                ),
                hr(class = "my-2"),
                checkboxGroupInput(
                  "enhanced_filter_options", "条目筛选方式：",
                  choices = list(
                    "启用p/q阈值筛选" = "threshold",
                    "启用Top N筛选" = "top_n"
                  ),
                  selected = c("threshold", "top_n")
                ),
                selectInput(
                  "enhanced_metric", "显著性指标：",
                  choices = list("pvalue" = "pvalue", "qvalue" = "qvalue", "p.adjust" = "p.adjust"),
                  selected = "qvalue"
                ),
                conditionalPanel(
                  condition = "input.enhanced_filter_options && input.enhanced_filter_options.indexOf('threshold') >= 0",
                  numericInput("enhanced_threshold", "阈值（小于）：", value = 0.05, min = 0, max = 1, step = 0.01)
                ),
                conditionalPanel(
                  condition = "input.enhanced_filter_options && input.enhanced_filter_options.indexOf('top_n') >= 0",
                  numericInput("enhanced_top_n", "显示前N个条目：", value = 20, min = 1, max = 100, step = 1),
                  selectInput(
                    "enhanced_top_by", "Top N排序：",
                    choices = list("按所选显著性指标排序" = "metric", "按基因数量排序" = "count"),
                    selected = "metric"
                  )
                ),
                shinyWidgets::pickerInput(
                  "enhanced_keep_terms", "显示条目/通路（分类柱状图中作为Class II汇总输入）：",
                  choices = NULL,
                  selected = NULL,
                  multiple = TRUE,
                  width = "100%",
                  options = list(
                    `actions-box` = TRUE,
                    `live-search` = TRUE,
                    `selected-text-format` = "count > 3",
                    `none-selected-text` = "未选择任何条目",
                    `count-selected-text` = "{0} 个条目已选择"
                  )
                ),
                div(
                  class = "callout-muted mt-1",
                  "默认全选；取消勾选会先剔除对应条目，再执行阈值和Top N筛选，Top N会自动由下一条候选补位；未选中的剔除项会保留在列表中，方便重新勾选恢复。"
                )
              ),
              bslib::accordion_panel(
                title = "标签、配色与排版",
                radioButtons(
                  "enhanced_label_mode", "通路/条目标签：",
                  choices = list(
                    "只显示ID号" = "id",
                    "只显示通路名称" = "name",
                    "通路ID+名称" = "id_name"
                  ),
                  selected = "name"
                ),
                conditionalPanel(
                  condition = "input.enhanced_data_type == 'kegg' && input.enhanced_plot_type == 'category_bar'",
                  div(
                    class = "callout-muted mb-2",
                    "KEGG分类柱状图按Class II汇总，每根柱包含多个通路，因此仅显示Class II分类名称，没有单一KO ID。"
                  )
                ),
                selectInput(
                  "enhanced_palette", "选择增强图配色：",
                  choices = enhanced_palette_choices(),
                  selected = "nature_classic"
                ),
                div(class = "callout-muted mb-2", "色块内文字会按背景明暗自动切换深色或白色，以保证可读性。"),
                bslib::layout_columns(
                  col_widths = c(6, 6),
                  numericInput("enhanced_plot_width", "宽度(英寸)：", value = 13, min = 6, max = 24, step = 0.5),
                  numericInput("enhanced_plot_height", "高度(英寸)：", value = 10, min = 4, max = 20, step = 0.5)
                ),
                div(
                  class = "callout-muted mb-2",
                  "切换增强图类型时会自动填入推荐图片比例；气泡图默认使用更宽的横版比例，分类柱状图和circos图默认使用接近参考图的比例。"
                ),
                bslib::layout_columns(
                  col_widths = c(6, 6),
                  selectInput(
                    "enhanced_font_family", "字体：",
                    choices = list(
                      "Times New Roman + 宋体" = "times_simsun",
                      "Arial + 宋体" = "arial_simsun"
                    ),
                    selected = "times_simsun"
                  ),
                  conditionalPanel(
                    condition = "input.enhanced_plot_type != 'circos'",
                    numericInput("enhanced_font_size", "基础字号(pt)：", value = 12, min = 6, max = 18, step = 0.5)
                  )
                ),
                conditionalPanel(
                  condition = "input.enhanced_plot_type == 'circos'",
                  tags$div("Circos字号设置", class = "fw-semibold mt-2 mb-1"),
                  bslib::layout_columns(
                    col_widths = c(6, 6),
                    numericInput("circos_outer_font_size", "外圈条目(pt)：", value = 12, min = 5, max = 18, step = 0.5),
                    numericInput("circos_track_font_size", "轨道数字(pt)：", value = 9, min = 5, max = 18, step = 0.5)
                  ),
                  bslib::layout_columns(
                    col_widths = c(6, 6),
                    numericInput("circos_axis_font_size", "坐标刻度(pt)：", value = 9, min = 5, max = 18, step = 0.5),
                    numericInput("circos_legend_font_size", "图例(pt)：", value = 13, min = 5, max = 18, step = 0.5)
                  )
                )
              ),
              bslib::accordion_panel(
                title = "使用说明",
                div(
                  class = "callout-tip mb-0",
                  tags$ul(
                    class = "mb-0 ps-3",
                    tags$li("分类柱状图默认不需要分组文件；选择分组、circos或差异气泡图时需上传gene_id/group分组文件。"),
                    tags$li("KEGG分类使用KEGG BRITE Class II，首次生成KEGG增强图时会联网读取最新分类。"),
                    tags$li("筛选可同时启用p/q阈值和Top N；也可在「分组与筛选」中取消勾选不想显示的条目。"),
                    tags$li("配色可选择Nature、Okabe–Ito、Lancet、JAMA、莫兰迪或基迪奥风格；色块文字会自动切换黑/白以保证可读性。")
                  )
                )
              )
            ),
            conditionalPanel(
              condition = "output.enhanced_plot_generated",
              hr(class = "my-2"),
              h6("导出增强图表 (PDF / PNG / SVG)", class = "fw-bold mb-2"),
              bslib::layout_columns(
                col_widths = c(4, 4, 4),
                downloadButton("download_enhanced_pdf", "PDF", class = "btn btn-primary btn-sm w-100"),
                downloadButton("download_enhanced_png", "PNG", class = "btn btn-outline-primary btn-sm w-100"),
                downloadButton("download_enhanced_svg", "SVG", class = "btn btn-outline-primary btn-sm w-100")
              )
            )
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header(
              class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
              span("增强版可视化画布（支持滚轮、鼠标拖拽浏览大图及右下角全屏放大）"),
              div(
                class = "d-flex align-items-center gap-2",
                uiOutput("enhanced_plot_header_badge"),
                tags$button(
                  type = "button",
                  class = "btn btn-primary btn-sm",
                  onclick = "var b=document.getElementById('generate_enhanced_plot');if(b){b.click();}",
                  icon("play"), " 生成增强图表"
                )
              )
            ),
            bslib::card_body(
              conditionalPanel(
                condition = "output.enhanced_plot_generated",
                uiOutput("enhanced_plot_ui")
              ),
              conditionalPanel(
                condition = "!output.enhanced_plot_generated",
                div(
                  class = "empty-state-box",
                  icon("circle-notch", class = "fa-3x mb-3 text-secondary"),
                  h5("请设置参数并生成增强图表", class = "text-dark mb-1"),
                  p("在左侧选择图类型、分组/筛选及配色参数后，点击「生成增强图表」即可在此预览与导出。", class = "mb-0")
                )
              )
            )
          )
        )
      ),
      conditionalPanel(
        condition = "!output.go_done && !output.kegg_done",
        bslib::card(
          bslib::card_body(
            div(
              class = "empty-state-box",
              icon("circle-notch", class = "fa-3x mb-3 text-danger"),
              h4("请先完成GO或KEGG富集分析", class = "text-danger mb-1"),
              p("请先前往「2. 富集分析」页面运行 GO 或 KEGG 富集分析。", class = "mb-0")
            )
          )
        )
      )
    )
  ),

  # 7. 更新日志
  bslib::nav_panel(
    title = "更新日志",
    value = "changelog",
    icon = icon("clock-rotate-left"),
    div(
      class = "workbench-page",
      bslib::card(
        bslib::card_header("版本更新日志"),
        bslib::card_body(
          div(
            style = "padding: 10px 14px;",

            h3("v1.5.3", style = "color: #3F6D68; border-bottom: 2px solid #568C87; padding-bottom: 10px;"),
            h5("更新日期：2026年12月11日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("参照 DESeq2ShinyApp v1.4.0 升级为 bslib (Bootstrap 5) 现代科研宽屏工作台：采用暖米白与鼠尾草青配色体系、顶部导航栏与实时状态徽章"),
              tags$li("重构分析与可视化页面为可折叠侧边栏 (layout_sidebar) 与分组手风琴参数面板 (accordion)，结果表格与画布卡片支持右下角一键全屏放大"),
              tags$li("分析简报指标卡与摘要区域升级为 kpi-card 与状态提示条，底部固定轻量信息栏，交互模式下默认在系统浏览器宽屏打开"),
              tags$li("完整保留所有已有输入输出 ID、富集统计逻辑、植物适用性过滤、增强绘图管线及 PDF/PNG/SVG 导出格式")
            ),
            br(),

            h3("v1.5.2", style = "color: #3F6D68; border-bottom: 2px solid #568C87; padding-bottom: 10px;"),
            h5("更新日期：2026年12月11日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("显式指定 colourpicker::colourInput()，修复同一 R 会话加载 shinyjs 后触发 colourInput() 遮蔽报错的隐患"),
              tags$li("为表格筛选、下拉选择器、UI 组件、数据读写与富集调用补齐显式包命名空间前缀，降低多包同名函数冲突风险"),
              tags$li("新增 v1.5.2 命名空间遮蔽回归测试；保留界面、配色、富集统计方法与输入输出格式")
            ),
            br(),

            h3("v1.5.1", style = "color: #3F6D68; border-bottom: 2px solid #568C87; padding-bottom: 10px;"),
            h5("更新日期：2026年10月11日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("注释数据库下拉框默认占满卡片宽度，长名称显示更清楚，并支持窄屏自适应"),
              tags$li("修复数值分组-1被误识别为上调，并检查手动分组文件的方向冲突"),
              tags$li("切换注释数据库时保留已导入基因及自动Up/Down分组，清空旧分析结果"),
              tags$li("差异气泡图复用共享筛选结果，不再重复排序或强制截断Top N"),
              tags$li("绘图失败或无数据时清空旧图，下载名称与成功生成的图形类型保持一致"),
              tags$li("保留配色、富集统计方法及下载格式")
            ),
            br(),

            h3("v1.5.0", style = "color: #3F6D68; border-bottom: 2px solid #568C87; padding-bottom: 10px;"),
            h5("更新日期：2026年9月4日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("重建应用外壳，统一导航、卡片、操作按钮和状态反馈"),
              tags$li("界面以16:9为默认设计基准，并支持窄屏响应式导航和参数面板"),
              tags$li("基础版和增强版参数区支持收起，结果预览可获得更大工作空间"),
              tags$li("图片预览按用户设置尺寸显示，大图支持上下左右滚动、鼠标和触控拖动"),
              tags$li("增强版新增低饱和度配色1/2/3，并为不同方案配置差异化的上调/下调颜色；基迪奥风格保持不变"),
              tags$li("保持v1.4.3的分析逻辑、结果统计、输入输出ID和下载格式不变")
            ),
            br(),

            h3("v1.4.3", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2026年9月3日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("GO和KEGG富集分析合并为一个按钮，两项独立执行并保留成功结果"),
              tags$li("分析简报升级为数据库、输入与差异基因比例、显著GO/KEGG构成、自动结论和分析警告"),
              tags$li("新增Okabe–Ito、Lancet、JAMA和莫兰迪四套增强版配色"),
              tags$li("Circos中心图例放大并增加行距，右侧分类和显著性图例整体垂直居中"),
              tags$li("数据导入区明确支持直接上传带Gene_ID和Regulation的差异分析CSV"),
              tags$li("简报生成纳入一键分析进度，改为数据库、输入、差异基因、显著GO/KEGG及过滤前后Class I统计"),
              tags$li("基础版和增强版在合格条目不足Top N时显示实际绘图数量"),
              tags$li("调整Circos计数轴端点标签，减少相邻扇区1000与1的重叠")
            ),
            br(),

            h3("v1.4.2", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2026年9月2日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("基础版和增强版新增Times New Roman+宋体、Arial+宋体字体方案"),
              tags$li("基础版新增字号控件，坐标轴与图例默认改为英文并取消坐标轴粗体"),
              tags$li("修复改变图片宽高后增强图主图、底部标签框和图例错位"),
              tags$li("增强分类图按实际图片尺寸和字体宽度换行，减少底部空白"),
              tags$li("circos新增外圈条目、轨道数字、坐标刻度和图例四类字号控件"),
              tags$li("KEGG新增默认开启的植物适用性智能过滤、排除原因明细及原始/植物适用结果双下载"),
              tags$li("结果页、基础版和增强版的KEGG数据源全局同步，BRITE不可用时回退到名称规则并提示部分过滤"),
              tags$li("修复增强版选择器与实际绘图条目不一致：取消条目后自动补位，所有增强图使用同一批通路ID"),
              tags$li("提高基础图、增强分类图、差异气泡图和circos默认字号，并对高密度参数组合给出排版建议"),
              tags$li("修复分类柱状图仅有上调或仅有下调时单根柱宽翻倍，固定保留Up/Down两个位置"),
              tags$li("修复KEGG植物过滤默认状态不同步及Top 20过滤后不递补的问题"),
              tags$li("增加已退役KEGG通路ID名称兼容，KO01058显示为Acridone alkaloid biosynthesis"),
              tags$li("基础图默认标题改为英文，并修复增强版GO首次进入时选择器未就绪导致无数据可绘制"),
              tags$li("KEGG分类柱状图仅显示Class II分类名称；切换到Circos、气泡图或GO分类图后恢复ID、名称和ID+名称选项"),
              tags$li("Circos中心图例按完整边界精确居中，圆图区保持等比例，外侧图例使用独立区域并固定保留10 mm间距")
            ),
            br(),

            h3("v1.4.1", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2026年9月1日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("基础版默认渐变色更新为低值#3498DB、高值#E74C3C"),
              tags$li("修复KEGG基础版和增强版通路ID与名称显示，统一使用KOxxxxx格式"),
              tags$li("新增跨平台中文字体自动检测与回退，修复PNG、PDF、SVG导出中文方框"),
              tags$li("纯英文和数字统一使用Times New Roman；含中文的完整标题或标签整段使用自动检测到的中文字体"),
              tags$li("标准差异分析CSV自动读取Gene_ID与Regulation作为锁定分组，自动分组存在时隐藏手动上传控件"),
              tags$li("放大增强分类柱状图底部条目和大类标签，并优化换行与底部留白")
            ),
            br(),

            h3("v1.4.0", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2026年6月30日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("新增结果可视化（增强版），提供GO/KEGG分类柱状图、富集分析circos图和富集差异气泡图"),
              tags$li("增强版支持上调/下调分组文件，提供up/down模板下载，并支持csv、tsv、xls、xlsx上传"),
              tags$li("增强版筛选改为可组合选项，默认qvalue < 0.05并显示Top 20"),
              tags$li("增强版新增标签显示方式和显示条目/通路控件，可手动剔除不需要的条目"),
              tags$li("GO/KEGG分类柱状图改为连续图框，BP/MF/CC或KEGG Class I显示在底部"),
              tags$li("绘图和导出流程增加进度提示，并修复PDF下载设备兼容问题"),
              tags$li("KEGG分类柱状图使用KEGG BRITE br08901的Class II分类，并按需从KEGG REST加载最新分类"),
              tags$li("绘图配色更新为低饱和Nature风格配色")
            ),
            br(),

            h3("v1.3.2", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2026年3月27日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("修复绘图模块阈值筛选逻辑：P值阈值改为按pvalue筛选，不再错误使用p.adjust"),
              tags$li("增强绘图筛选兼容性：当qvalue缺失时自动回退使用p.adjust，减少误判“无可绘制数据”")
            ),
            br(),

            h3("v1.3.1", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2026年3月27日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("修复GO富集分析在基因ID与注释库不匹配时只返回空结果的问题，新增重叠检查与明确提示"),
              tags$li("选择注释数据库后显示该库部分序列ID示例，便于核对输入格式")
            ),
            br(),

            h3("v1.3.0", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2026年3月27日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("将物种数据库配置从R脚本迁移至dataset.config"),
              tags$li("分析时根据dataset.config动态读取元数据和OrgDb对象"),
              tags$li("新增物种时仅需维护dataset.config即可生效")
            ),
            br(),

            h3("v1.2.6", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2025年10月8日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("默认数据输出模式更改为数据框输入"),
              tags$li("修复了偶尔出现的GO/KEGG结果出现NA导致报错的bug")
            ),
            br(),

            h3("v1.2.5", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            h5("更新日期：2025年9月16日", style = "color: #6B655C; margin-bottom: 15px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li("添加了对岷江百合的支持"),
              tags$li("改进了数据处理性能"),
              tags$li("修复了已知bug")
            ),
            br(),

            h3("历史版本", style = "color: #5C564E; border-bottom: 2px solid #D6D0C4; padding-bottom: 10px;"),
            tags$ul(
              style = "font-size: 15px; line-height: 1.8;",
              tags$li(tags$strong("v1.2.1-v1.2.4"), " - 添加了KEGG富集分析功能，修复若干bug"),
              tags$li(tags$strong("v1.1.0"), " - 添加了可视化参数自定义功能"),
              tags$li(tags$strong("v1.0.0"), " - 初始测试版本发布")
            ),
            br(),

            div(
              class = "callout-tip mt-3",
              h5("关于本平台", style = "color: #3F6D68; margin-top: 0;"),
              p("本平台是基于R Shiny开发的GO/KEGG富集分析工具，旨在为非模式植物研究提供全自动的数据分析技术支撑。", style = "margin-bottom: 8px;"),
              p(tags$strong("开发者："), "朱云涛", style = "margin-bottom: 4px;"),
              p(tags$strong("单位："), "北京林业大学园林学院", style = "margin-bottom: 4px;"),
              p(tags$strong("技术支持："), "yuntaozhu1997@gmail.com", style = "margin-bottom: 0;")
            )
          )
        )
      )
    )
  ),

  bslib::nav_spacer(),
  bslib::nav_item(uiOutput("navbar_status"))
  )))
})

server <- function(input, output, session) {
  options(shiny.maxRequestSize = 100*1024^2)

  # 顶部实时状态徽章
  output$navbar_status <- renderUI({
    gene_pill <- if (is.null(values$gene_ids) || length(values$gene_ids) == 0) {
      span(class = "status-pill", "未导入基因")
    } else {
      span(class = "status-pill status-pill-teal", paste0("● ", format(length(values$gene_ids), big.mark = ","), " 个基因"))
    }

    group_pills <- if (is.null(values$auto_group_mapping)) {
      NULL
    } else {
      n_up <- sum(values$auto_group_mapping$group == "Up-regulated", na.rm = TRUE)
      n_down <- sum(values$auto_group_mapping$group == "Down-regulated", na.rm = TRUE)
      tagList(
        span(class = "status-pill status-pill-up", paste0("↑ ", format(n_up, big.mark = ","))),
        span(class = "status-pill status-pill-down", paste0("↓ ", format(n_down, big.mark = ",")))
      )
    }

    go_pill <- if (is.null(values$go_result)) {
      NULL
    } else {
      span(class = "status-pill status-pill-teal", paste0("GO ", format(nrow(values$go_result), big.mark = ",")))
    }

    kegg_pill <- if (is.null(values$kegg_result)) {
      NULL
    } else {
      span(class = "status-pill status-pill-teal", paste0("KEGG ", format(nrow(values$kegg_result), big.mark = ",")))
    }

    div(class = "d-flex flex-wrap align-items-center gap-2", gene_pill, group_pills, go_pill, kegg_pill)
  })

  output$basic_plot_header_badge <- renderUI({
    req(values$current_plot, values$current_plot_meta)
    span(
      class = "status-pill status-pill-teal",
      paste0(toupper(values$current_plot_meta$analysis_type), " · ", values$current_plot_meta$chart_type)
    )
  })

  output$enhanced_plot_header_badge <- renderUI({
    req(values$current_enhanced_plot)
    plot_label <- switch(
      values$current_enhanced_plot$plot_type %||% "",
      category_bar = "分类柱状图",
      circos = "Circos图",
      difference_bubble = "差异气泡图",
      values$current_enhanced_plot$plot_type %||% ""
    )
    span(
      class = "status-pill status-pill-teal",
      paste0(toupper(values$current_enhanced_plot$data_type %||% ""), " · ", plot_label)
    )
  })

  values <- reactiveValues(
    gene_ids = NULL,
    go_result = NULL,
    kegg_result = NULL,
    current_plot = NULL,
    current_plot_fonts = NULL,
    current_plot_meta = NULL,
    current_enhanced_plot = NULL,
    kegg_class = NULL,
    enhanced_keep_key = NULL,
    enhanced_filter_key = NULL,
    enhanced_hidden_terms = character(),
    enhanced_choice_ids = character(),
    enhanced_visible_ids = character(),
    duplicate_info = NULL,
    import_info = NULL,
    auto_group_mapping = NULL,
    analysis_running = FALSE,
    analysis_attempted = FALSE,
    analysis_status = list(go = "idle", kegg = "idle"),
    analysis_metrics = list(),
    analysis_messages = list(go = NULL, kegg = NULL),
    analysis_report = NULL
  )

  kegg_plant_filter_enabled <- reactiveVal(TRUE)
  mirror_kegg_filter_controls <- function(enabled = kegg_plant_filter_enabled()) {
    enabled <- isTRUE(enabled)
    updateCheckboxInput(session, "kegg_plant_filter_result", value = enabled)
    updateRadioButtons(session, "basic_kegg_data_source", selected = if (enabled) "filtered" else "raw")
    updateRadioButtons(session, "enhanced_kegg_data_source", selected = if (enabled) "filtered" else "raw")
  }
  set_kegg_filter_enabled <- function(enabled, clear_plots = TRUE) {
    enabled <- isTRUE(enabled)
    changed <- !identical(enabled, kegg_plant_filter_enabled())
    kegg_plant_filter_enabled(enabled)
    mirror_kegg_filter_controls(enabled)
    if (!isTRUE(clear_plots)) return(invisible(changed))
    values$current_plot <- NULL
    values$current_plot_fonts <- NULL
    values$current_plot_meta <- NULL
    values$current_enhanced_plot <- NULL
    values$enhanced_filter_key <- NULL
    values$enhanced_hidden_terms <- character()
    values$enhanced_choice_ids <- character()
    values$enhanced_visible_ids <- character()
    invisible(changed)
  }

  session$onFlushed(function() mirror_kegg_filter_controls(TRUE), once = TRUE)

  observeEvent(input$kegg_plant_filter_result, {
    if (is.null(input$kegg_plant_filter_result)) return()
    if (!identical(isTRUE(input$kegg_plant_filter_result), kegg_plant_filter_enabled())) {
      set_kegg_filter_enabled(input$kegg_plant_filter_result)
    }
  }, ignoreInit = TRUE)
  observeEvent(input$basic_kegg_data_source, {
    if (is.null(input$basic_kegg_data_source)) return()
    enabled <- identical(input$basic_kegg_data_source, "filtered")
    if (!identical(enabled, kegg_plant_filter_enabled())) set_kegg_filter_enabled(enabled)
  }, ignoreInit = TRUE)
  observeEvent(input$enhanced_kegg_data_source, {
    if (is.null(input$enhanced_kegg_data_source)) return()
    enabled <- identical(input$enhanced_kegg_data_source, "filtered")
    if (!identical(enabled, kegg_plant_filter_enabled())) set_kegg_filter_enabled(enabled)
  }, ignoreInit = TRUE)

  observeEvent(input$plot_type, {
    if (identical(input$plot_type, "kegg")) {
      mirror_kegg_filter_controls()
    }
    updateRadioButtons(
      session, "y_label_mode",
      selected = if (identical(input$plot_type, "kegg")) "id_name" else "name"
    )
  }, ignoreInit = TRUE)
  observeEvent(input$enhanced_data_type, {
    if (identical(input$enhanced_data_type, "kegg")) {
      mirror_kegg_filter_controls()
    }
  }, ignoreInit = TRUE)

  sync_enhanced_label_control <- function() {
    is_kegg_category <- identical(input$enhanced_data_type %||% "go", "kegg") &&
      identical(input$enhanced_plot_type %||% "category_bar", "category_bar")
    if (is_kegg_category) {
      updateRadioButtons(
        session, "enhanced_label_mode",
        label = "分类标签：",
        choices = list("KEGG Class II分类名称" = "name"),
        selected = "name"
      )
      return(invisible(NULL))
    }
    default_mode <- if (identical(input$enhanced_plot_type, "circos")) {
      "id"
    } else if (identical(input$enhanced_plot_type, "difference_bubble")) {
      "id_name"
    } else {
      "name"
    }
    updateRadioButtons(
      session, "enhanced_label_mode",
      label = "通路/条目标签：",
      choices = list(
        "只显示ID号" = "id",
        "只显示通路名称" = "name",
        "通路ID+名称" = "id_name"
      ),
      selected = default_mode
    )
  }

  observeEvent(
    list(input$enhanced_data_type, input$enhanced_plot_type),
    sync_enhanced_label_control(),
    ignoreInit = FALSE
  )

  observeEvent(input$enhanced_plot_type, {
    if (identical(input$enhanced_plot_type, "difference_bubble")) {
      updateNumericInput(session, "enhanced_plot_width", value = 13)
      updateNumericInput(session, "enhanced_plot_height", value = 7.2)
    } else {
      updateNumericInput(session, "enhanced_plot_width", value = 13)
      updateNumericInput(session, "enhanced_plot_height", value = 10)
    }
  }, ignoreInit = TRUE)
  map_species <- function(db) {
    matched <- dataset_meta %>% dplyr::filter(package_name == db)
    if (nrow(matched) == 0) {
      return(paste0("未知数据库(", db, ")"))
    }
    matched$display_name[[1]]
  }

  get_orgdb <- function(db) {
    if (!db %in% dataset_meta$package_name) {
      stop(paste0("dataset.config未配置该数据库：", db))
    }

    if (!requireNamespace(db, quietly = TRUE)) {
      stop(paste0("数据库包未安装或加载失败：", db))
    }

    get(db, envir = asNamespace(db))
  }

  resolve_go_keytype <- function(orgdb) {
    available_keytypes <- AnnotationDbi::keytypes(orgdb)
    preferred_keytypes <- c("GID", "GENEID", "SYMBOL", "ENSEMBL", "ENTREZID")
    matched <- preferred_keytypes[preferred_keytypes %in% available_keytypes]
    if (length(matched) > 0) {
      return(matched[[1]])
    }
    available_keytypes[[1]]
  }

  annotation_cache <- new.env(parent = emptyenv())

  get_annotation_info <- function(db) {
    if (exists(db, envir = annotation_cache, inherits = FALSE)) {
      return(get(db, envir = annotation_cache, inherits = FALSE))
    }

    orgdb <- get_orgdb(db)
    selected_keytype <- resolve_go_keytype(orgdb)
    all_ids <- AnnotationDbi::keys(orgdb, keytype = selected_keytype)
    all_ids <- unique(all_ids[!is.na(all_ids) & all_ids != ""])

    info <- list(ids = all_ids, keytype = selected_keytype)
    assign(db, info, envir = annotation_cache)
    info
  }

  output$species_id_hint <- renderText({
    req(input$species)

    hint <- tryCatch({
      anno_info <- get_annotation_info(input$species)
      id_preview <- head(anno_info$ids, 6)
      preview_text <- if (length(id_preview) > 0) {
        paste(id_preview, collapse = ", ")
      } else {
        "当前数据库未检索到可用序列ID"
      }
      paste0(
        "格式提示（", map_species(input$species), "）\n",
        "建议使用与注释数据库一致的ID类型：", anno_info$keytype, "\n",
        "序列ID示例：", preview_text
      )
    }, error = function(e) {
      paste0("格式提示读取失败：", e$message)
    })

    hint
  })
  outputOptions(output, "species_id_hint", suspendWhenHidden = FALSE)
  
  # 数据导入
  observeEvent(input$confirm_input, {
    tryCatch({
      values$gene_ids <- NULL
      values$duplicate_info <- NULL
      values$import_info <- NULL
      values$auto_group_mapping <- NULL
      values$analysis_running <- FALSE
      values$analysis_attempted <- FALSE
      values$analysis_status <- list(go = "idle", kegg = "idle")
      values$analysis_metrics <- list()
      values$analysis_messages <- list(go = NULL, kegg = NULL)
      values$analysis_report <- NULL
      values$go_result <- NULL
      values$kegg_result <- NULL
      values$current_plot <- NULL
      values$current_plot_fonts <- NULL
      values$current_plot_meta <- NULL
      values$current_enhanced_plot <- NULL
      values$enhanced_filter_key <- NULL
      values$enhanced_hidden_terms <- character()
      values$enhanced_choice_ids <- character()
      values$enhanced_visible_ids <- character()

      gene_list <- NULL
      
      if (input$input_method == "file") {
        req(input$gene_file)
        
        file_ext <- tools::file_ext(input$gene_file$datapath)
        
        if (file_ext %in% c("csv", "txt")) {
          df <- readr::read_csv(input$gene_file$datapath, show_col_types = FALSE)
        } else if (file_ext == "tsv") {
          df <- readr::read_tsv(input$gene_file$datapath, show_col_types = FALSE)
        } else if (file_ext %in% c("xls", "xlsx")) {
          df <- readxl::read_excel(input$gene_file$datapath)
        } else {
          df <- read.delim(input$gene_file$datapath, sep = "\t")
        }
        
        extracted <- extract_uploaded_gene_ids(df)
        gene_list <- extracted$gene_ids
        values$import_info <- extracted
        values$auto_group_mapping <- extracted$group_mapping
        
      } else if (input$input_method == "text") {
        req(input$gene_text)
        gene_list <- trimws(strsplit(input$gene_text, "\n")[[1]])
        gene_list <- gene_list[gene_list != "" & !is.na(gene_list)]
        values$import_info <- list(
          input_row_count = length(gene_list),
          input_unique_count = length(unique(gene_list)),
          direction_filtered = FALSE,
          excluded_count = 0L,
          up_count = NA_integer_,
          down_count = NA_integer_
        )
        values$auto_group_mapping <- NULL
      }
      
      if (is.null(gene_list) || length(gene_list) == 0) {
        showNotification("未检测到有效的基因ID", type = "error", duration = 5)
        return()
      }
      
      # 统计重复基因
      original_count <- length(gene_list)
      duplicated_genes <- gene_list[duplicated(gene_list)]
      unique_genes <- unique(gene_list)
      unique_count <- length(unique_genes)
      duplicate_count <- original_count - unique_count
      
      values$gene_ids <- unique_genes
      values$duplicate_info <- list(
        original_count = original_count,
        unique_count = unique_count,
        duplicate_count = duplicate_count,
        duplicated_genes = duplicated_genes
      )
      
      values$go_result <- NULL
      values$kegg_result <- NULL
      values$current_plot <- NULL
      values$current_plot_fonts <- NULL
      values$current_plot_meta <- NULL
      values$current_enhanced_plot <- NULL

      # 构建通知消息
      if (!is.null(values$import_info) && isTRUE(values$import_info$direction_filtered)) {
        showNotification(
          paste0(
            "已识别差异分析表并按", values$import_info$direction_column,
            "列保留 Up/Down 基因：", unique_count, "个（Up ", values$import_info$up_count,
            "，Down ", values$import_info$down_count, "；排除 NS ", values$import_info$excluded_count, "）"
          ),
          type = "message", duration = 8
        )
      } else if (duplicate_count > 0) {
        showNotification(paste("成功导入", unique_count, "个唯一基因ID，检测到", duplicate_count, "个重复基因已去除"), 
                        type = "message", duration = 5)
      } else {
        showNotification(paste("成功导入", unique_count, "个基因ID"), type = "message", duration = 3)
      }
      
    }, error = function(e) {
      showNotification(paste("数据导入失败：", e$message), type = "error", duration = 5)
    })
  })
  
  # 数据加载状态
  output$data_loaded <- reactive({
    return(!is.null(values$gene_ids))
  })
  observeEvent(input$species, {
    values$go_result <- NULL
    values$kegg_result <- NULL
    values$current_plot <- NULL
    values$current_plot_fonts <- NULL
    values$current_plot_meta <- NULL
    values$current_enhanced_plot <- NULL
    values$analysis_running <- FALSE
    values$analysis_attempted <- FALSE
    values$analysis_status <- list(go = "idle", kegg = "idle")
    values$analysis_metrics <- list()
    values$analysis_messages <- list(go = NULL, kegg = NULL)
    values$analysis_report <- NULL
    values$enhanced_filter_key <- NULL
    values$enhanced_hidden_terms <- character()
    values$enhanced_choice_ids <- character()
    values$enhanced_visible_ids <- character()
  }, ignoreInit = TRUE)

  outputOptions(output, 'data_loaded', suspendWhenHidden = FALSE)

  output$auto_group_loaded <- reactive({
    !is.null(values$auto_group_mapping) && nrow(values$auto_group_mapping) > 0
  })
  outputOptions(output, "auto_group_loaded", suspendWhenHidden = FALSE)

  output$auto_group_status <- renderText({
    req(values$auto_group_mapping)
    up <- sum(values$auto_group_mapping$group == "Up-regulated")
    down <- sum(values$auto_group_mapping$group == "Down-regulated")
    paste0(
      "当前已经自动读取分组，不需要手动上传。Up：", up,
      "；Down：", down, "。"
    )
  })
  
  # 数据概览
  output$data_summary <- renderText({
    req(values$gene_ids)
    
    summary_text <- paste(
      "注释数据库：", map_species(input$species), "\n",
      "唯一基因数量：", length(values$gene_ids), "\n"
    )
    
    # 添加重复基因信息
    if (!is.null(values$duplicate_info)) {
      if (values$duplicate_info$duplicate_count > 0) {
        summary_text <- paste(summary_text,
          "原始输入数量：", values$duplicate_info$original_count, "\n",
          "重复基因数量：", values$duplicate_info$duplicate_count, "\n",
          "重复基因示例：", paste(head(values$duplicate_info$duplicated_genes, 3), collapse = ", "), 
          if(length(values$duplicate_info$duplicated_genes) > 3) "..." else "", "\n"
        )
      }
    }
    
    summary_text <- paste(summary_text,
      "示例基因：", paste(head(values$gene_ids, 3), collapse = ", "), "..."
    )
    
    if (!is.null(values$import_info) && isTRUE(values$import_info$direction_filtered)) {
      summary_text <- paste0(
        summary_text,
        "\n",
        "识别到差异分组列：", values$import_info$direction_column, "\n",
        "已自动排除非显著行：", values$import_info$excluded_count, "\n",
        "保留Up/Down：", values$import_info$up_count, "/", values$import_info$down_count, "\n"
      )
    }

    return(summary_text)
  })
  
  # 分析状态
  output$go_done <- reactive({
    return(!is.null(values$go_result))
  })
  outputOptions(output, 'go_done', suspendWhenHidden = FALSE)

  output$kegg_done <- reactive({
    return(!is.null(values$kegg_result))
  })
  outputOptions(output, 'kegg_done', suspendWhenHidden = FALSE)
  output$analysis_running <- reactive(isTRUE(values$analysis_running))
  output$analysis_attempted <- reactive(isTRUE(values$analysis_attempted))
  outputOptions(output, "analysis_running", suspendWhenHidden = FALSE)
  outputOptions(output, "analysis_attempted", suspendWhenHidden = FALSE)

  status_label <- function(type, status) {
    labels <- c(idle = "尚未运行", running = "分析中", success = "完成", empty = "无结果", blocked = "已停止", failed = "失败")
    text <- labels[[status]] %||% status
    if (nzchar(type)) paste0(type, "：", text) else text
  }

  output$analysis_status_ui <- renderUI({
    go_status <- values$analysis_status$go %||% "idle"
    kegg_status <- values$analysis_status$kegg %||% "idle"
    badge <- function(type, status) {
      color <- switch(status, success = "#568C87", running = "#3F6D68", empty = "#C27803", blocked = "#C27803", failed = "#D95F18", "#6B655C")
      bg <- switch(status, success = "#EBF3F2", running = "#EBF3F2", empty = "#FAF1DF", blocked = "#FAF1DF", failed = "#FBEAE8", "#F2EFE7")
      detail <- values$analysis_messages[[tolower(type)]]
      div(
        tags$strong(paste0(status_label(type, status), if (!is.null(detail)) paste0("：", detail) else "")),
        style = paste0("padding:0.6rem 0.75rem; border:1px solid #E2DDD3; border-left:4px solid ", color, "; border-radius:0.5rem; background:", bg, "; font-size:12.5px; color:#2C2A26;")
      )
    }
    div(class = "d-flex flex-column gap-2", badge("GO", go_status), badge("KEGG", kegg_status))
  })

  run_go_enrichment <- function(gene_ids, species) {
    orgdb <- get_orgdb(species)
    anno_info <- get_annotation_info(species)
    overlap_ids <- intersect(gene_ids, anno_info$ids)
    metrics <- list(mapped = length(overlap_ids), background = length(anno_info$ids), input = length(gene_ids))
    if (length(overlap_ids) == 0) {
      return(list(status = "blocked", result = NULL, metrics = metrics, message = paste0("输入ID与数据库无重叠（keyType=", anno_info$keytype, "）")))
    }
    background_fraction <- length(overlap_ids) / max(1, length(anno_info$ids))
    metrics$background_fraction <- background_fraction
    if (background_fraction >= 0.95) {
      return(list(status = "blocked", result = NULL, metrics = metrics, message = paste0("输入覆盖GO背景", round(background_fraction * 100, 1), "%；请仅输入显著Up/Down基因")))
    }
    result <- clusterProfiler::enrichGO(
      gene = overlap_ids, OrgDb = orgdb, keyType = anno_info$keytype,
      universe = anno_info$ids, ont = "ALL", pAdjustMethod = "BH",
      pvalueCutoff = 1, qvalueCutoff = 1
    )
    go_df <- if (is.null(result)) NULL else data.frame(result@result, stringsAsFactors = FALSE, check.names = FALSE)
    if (is.null(go_df) || nrow(go_df) == 0) {
      return(list(status = "empty", result = NULL, metrics = metrics, message = "未发现GO富集结果"))
    }
    rownames(go_df) <- NULL
    if ("ONTOLOGY" %in% names(go_df) && !"Ontology" %in% names(go_df)) go_df$Ontology <- go_df$ONTOLOGY
    metrics$terms <- nrow(go_df)
    metrics$significant <- sum(safe_numeric(go_df$p.adjust) <= 0.05, na.rm = TRUE)
    list(status = "success", result = go_df, metrics = metrics, message = paste0(nrow(go_df), "个富集条目"))
  }

  decorate_kegg_result <- function(kegg_df) {
    if (is.null(kegg_df$ID) || !any(!is.na(kegg_df$ID))) {
      kegg_df$PathwayName <- NA_character_
      return(kegg_df)
    }
    local_pathway_names <- pathway2name
    if (nrow(local_pathway_names) > 0 && all(c("Pathway", "Name") %in% names(local_pathway_names))) {
      local_pathway_names$PathwayCode <- normalize_kegg_pathway_id(local_pathway_names$Pathway)
      kegg_df$PathwayName <- local_pathway_names$Name[match(normalize_kegg_pathway_id(kegg_df$ID), local_pathway_names$PathwayCode)]
    } else {
      kegg_df$PathwayName <- NA_character_
    }
    if (nrow(legacy_pathway_names) > 0 && all(c("Pathway", "Name") %in% names(legacy_pathway_names))) {
      legacy_codes <- normalize_kegg_pathway_id(legacy_pathway_names$Pathway)
      legacy_match <- as.character(legacy_pathway_names$Name[match(normalize_kegg_pathway_id(kegg_df$ID), legacy_codes)])
      use_legacy <- (is.na(kegg_df$PathwayName) | kegg_df$PathwayName == "") & !is.na(legacy_match) & legacy_match != ""
      kegg_df$PathwayName[use_legacy] <- legacy_match[use_legacy]
    }
    kegg_df$Description <- ifelse(
      !is.na(kegg_df$PathwayName) & kegg_df$PathwayName != "" &
        (is.na(kegg_df$Description) | kegg_df$Description == "" | kegg_df$Description == kegg_df$ID),
      kegg_df$PathwayName, kegg_df$Description
    )
    kegg_df
  }

  run_kegg_enrichment <- function(gene_ids, species) {
    orgdb <- get_orgdb(species)
    anno_info <- get_annotation_info(species)
    kegg_info <- get_kegg_term2gene(orgdb, anno_info$keytype)
    term2gene <- kegg_info$term2gene
    background_ids <- unique(term2gene$gene_id)
    overlap_ids <- intersect(gene_ids, background_ids)
    metrics <- list(mapped = length(overlap_ids), background = length(background_ids), input = length(gene_ids))
    if (length(overlap_ids) == 0) {
      return(list(status = "blocked", result = NULL, metrics = metrics, message = paste0("输入ID与KEGG注释无重叠（keyType=", kegg_info$gene_keytype, "）")))
    }
    background_fraction <- length(overlap_ids) / max(1, length(background_ids))
    metrics$background_fraction <- background_fraction
    if (background_fraction >= 0.95) {
      return(list(status = "blocked", result = NULL, metrics = metrics, message = paste0("输入覆盖KEGG背景", round(background_fraction * 100, 1), "%；请仅输入显著Up/Down基因")))
    }
    result <- clusterProfiler::enricher(
      gene = overlap_ids, TERM2GENE = term2gene, pAdjustMethod = "BH",
      pvalueCutoff = 1, qvalueCutoff = 1
    )
    kegg_df <- if (is.null(result)) NULL else as.data.frame(result)
    if (is.null(kegg_df) || nrow(kegg_df) == 0) {
      return(list(status = "empty", result = NULL, metrics = metrics, message = "未发现KEGG富集结果"))
    }
    kegg_df <- decorate_kegg_result(kegg_df)
    metrics$terms <- nrow(kegg_df)
    metrics$significant <- sum(safe_numeric(kegg_df$p.adjust) <= 0.05, na.rm = TRUE)
    list(status = "success", result = kegg_df, metrics = metrics, message = paste0(nrow(kegg_df), "个富集通路"))
  }

  report_percent <- function(numerator, denominator) {
    numerator <- safe_numeric(numerator)
    denominator <- safe_numeric(denominator)
    if (!is.finite(numerator) || !is.finite(denominator) || denominator <= 0) return(NA_real_)
    100 * numerator / denominator
  }

  format_report_percent <- function(value) {
    if (!is.finite(value)) "—" else paste0(formatC(value, format = "f", digits = 1), "%")
  }

  report_class_distribution <- function(df) {
    if (is.null(df) || nrow(df) == 0) {
      return(data.frame(ClassI = character(), Count = integer(), Percent = numeric(), stringsAsFactors = FALSE))
    }
    class_i <- as.character(df$ClassI %||% rep("Unclassified", nrow(df)))
    class_i[is.na(class_i) | class_i == ""] <- "Unclassified"
    counts <- sort(table(class_i), decreasing = TRUE)
    data.frame(
      ClassI = names(counts),
      Count = as.integer(counts),
      Percent = 100 * as.integer(counts) / sum(counts),
      stringsAsFactors = FALSE
    )
  }

  class_distribution_sentence <- function(distribution) {
    if (is.null(distribution) || nrow(distribution) == 0) return("未检出显著通路")
    paste0(
      distribution$ClassI, " ", distribution$Count, "个（",
      formatC(distribution$Percent, format = "f", digits = 1), "%）",
      collapse = "、"
    )
  }

  build_analysis_report_snapshot <- function(gene_ids, species, go_df, kegg_df,
                                             analysis_status, analysis_messages,
                                             imported) {
    database_total <- tryCatch(length(get_annotation_info(species)$ids), error = function(e) NA_integer_)
    input_total <- safe_numeric(imported$input_unique_count %||% length(gene_ids))
    if (!is.finite(input_total) || input_total <= 0) input_total <- length(gene_ids)
    deg_total <- length(unique(gene_ids))
    direction_available <- isTRUE(imported$direction_filtered)
    up <- if (direction_available) safe_numeric(imported$up_count) else NA_real_
    down <- if (direction_available) safe_numeric(imported$down_count) else NA_real_

    go_sig_df <- if (!is.null(go_df) && nrow(go_df) > 0) {
      go_df[!is.na(safe_numeric(go_df$p.adjust)) & safe_numeric(go_df$p.adjust) <= 0.05, , drop = FALSE]
    } else NULL
    go_sig <- if (is.null(go_sig_df)) 0L else nrow(go_sig_df)
    ontology <- if (!is.null(go_sig_df) && "Ontology" %in% names(go_sig_df)) {
      as.character(go_sig_df$Ontology)
    } else if (!is.null(go_sig_df) && "ONTOLOGY" %in% names(go_sig_df)) {
      as.character(go_sig_df$ONTOLOGY)
    } else character()
    go_counts <- c(
      BP = sum(ontology == "BP", na.rm = TRUE),
      MF = sum(ontology == "MF", na.rm = TRUE),
      CC = sum(ontology == "CC", na.rm = TRUE)
    )
    go_distribution <- data.frame(
      Ontology = names(go_counts),
      Count = as.integer(go_counts),
      Percent = if (go_sig > 0) 100 * as.integer(go_counts) / go_sig else rep(NA_real_, 3),
      stringsAsFactors = FALSE
    )

    plant_state <- NULL
    kegg_sig_raw <- NULL
    kegg_sig_filtered <- NULL
    kegg_raw_distribution <- report_class_distribution(NULL)
    kegg_filtered_distribution <- report_class_distribution(NULL)
    if (!is.null(kegg_df) && nrow(kegg_df) > 0) {
      current_brite <- isolate(values$kegg_class)
      if (is.null(current_brite) || !is.data.frame(current_brite) || nrow(current_brite) == 0) {
        current_brite <- tryCatch(load_kegg_brite_class(), error = function(e) NULL)
        if (!is.null(current_brite)) values$kegg_class <- current_brite
      }
      plant_state <- plant_kegg_filter_state(
        kegg_df, current_brite, pathway2name, legacy_pathway_names
      )
      classified <- plant_state$classified
      significant <- !is.na(safe_numeric(classified$p.adjust)) & safe_numeric(classified$p.adjust) <= 0.05
      kegg_sig_raw <- classified[significant, , drop = FALSE]
      kegg_sig_filtered <- classified[significant & classified$PlantFilterStatus == "Kept", , drop = FALSE]
      kegg_raw_distribution <- report_class_distribution(kegg_sig_raw)
      kegg_filtered_distribution <- report_class_distribution(kegg_sig_filtered)
    }

    kegg_sig <- if (is.null(kegg_sig_raw)) 0L else nrow(kegg_sig_raw)
    kegg_filtered_sig <- if (is.null(kegg_sig_filtered)) 0L else nrow(kegg_sig_filtered)
    warnings <- character()
    go_status <- analysis_status$go %||% "idle"
    kegg_status <- analysis_status$kegg %||% "idle"
    if (identical(go_status, "success") && go_sig == 0) {
      warnings <- c(warnings, "GO没有p.adjust≤0.05的显著富集条目。")
    }
    if (identical(kegg_status, "success") && kegg_sig == 0) {
      warnings <- c(warnings, "KEGG没有p.adjust≤0.05的显著富集通路。")
    }
    if (!is.null(plant_state) && !isTRUE(plant_state$metadata_complete)) {
      warnings <- c(warnings, "KEGG BRITE暂不可用，目前仅执行名称规则的部分植物适用性过滤。")
    }
    for (type in c("go", "kegg")) {
      status <- analysis_status[[type]] %||% "idle"
      if (status %in% c("failed", "blocked", "empty")) {
        warnings <- c(warnings, paste0(toupper(type), "：", analysis_messages[[type]] %||% "分析未完成"))
      }
    }

    database_ratio <- report_percent(input_total, database_total)
    deg_ratio <- report_percent(deg_total, input_total)
    input_sentence <- paste0(
      "基于当前选择的注释数据库（", map_species(species), "），数据库共收录",
      if (is.finite(database_total)) format(database_total, big.mark = ",") else "未知数量",
      "个基因；本次输入", format(input_total, big.mark = ","), "个非重复基因",
      if (is.finite(database_ratio)) paste0("，占数据库基因总数的", format_report_percent(database_ratio)) else "",
      "。"
    )
    deg_sentence <- if (direction_available) {
      paste0(
        "其中", format(deg_total, big.mark = ","), "个基因被判定为差异表达基因，占输入基因的",
        format_report_percent(deg_ratio), "；上调和下调基因分别为", format(up, big.mark = ","),
        "个和", format(down, big.mark = ","), "个。"
      )
    } else {
      paste0(
        "输入数据未提供Regulation或NS背景信息，因此将全部",
        format(deg_total, big.mark = ","), "个输入基因作为富集分析基因集。"
      )
    }
    go_sentence <- if (identical(go_status, "success")) {
      paste0(
        "GO富集分析共鉴定出", go_sig, "个校正后显著条目，其中BP、MF和CC分别为",
        go_counts[["BP"]], "个（", format_report_percent(go_distribution$Percent[go_distribution$Ontology == "BP"]), "）、",
        go_counts[["MF"]], "个（", format_report_percent(go_distribution$Percent[go_distribution$Ontology == "MF"]), "）和",
        go_counts[["CC"]], "个（", format_report_percent(go_distribution$Percent[go_distribution$Ontology == "CC"]), "）。"
      )
    } else {
      paste0("GO富集分析未完成（", status_label("", go_status), "）。")
    }
    kegg_sentence <- if (identical(kegg_status, "success")) {
      paste0(
        "KEGG富集分析共鉴定出", kegg_sig, "个校正后显著通路，其Class I构成为",
        class_distribution_sentence(kegg_raw_distribution), "；经植物适用性智能过滤后保留",
        kegg_filtered_sig, "个显著通路，Class I构成为", class_distribution_sentence(kegg_filtered_distribution), "。"
      )
    } else {
      paste0("KEGG富集分析未完成（", status_label("", kegg_status), "）。")
    }

    list(
      database_total = database_total,
      input_total = as.integer(input_total),
      input_database_percent = database_ratio,
      deg_total = deg_total,
      deg_input_percent = deg_ratio,
      direction_available = direction_available,
      up = up,
      down = down,
      go_sig = go_sig,
      go_distribution = go_distribution,
      kegg_sig = kegg_sig,
      kegg_filtered_sig = kegg_filtered_sig,
      kegg_raw_distribution = kegg_raw_distribution,
      kegg_filtered_distribution = kegg_filtered_distribution,
      kegg_raw_total = if (is.null(kegg_df)) 0L else nrow(kegg_df),
      kegg_plant_total = if (is.null(plant_state)) 0L else nrow(plant_state$filtered),
      kegg_excluded_total = if (is.null(plant_state)) 0L else nrow(plant_state$excluded),
      warnings = unique(warnings),
      conclusion = paste(input_sentence, deg_sentence, go_sentence, kegg_sentence)
    )
  }

  observeEvent(input$run_enrichment, {
    req(values$gene_ids, input$species)
    gene_snapshot <- unique(values$gene_ids)
    species_snapshot <- input$species
    import_snapshot <- isolate(values$import_info) %||% list(
      input_unique_count = length(gene_snapshot),
      direction_filtered = FALSE
    )
    values$go_result <- NULL
    values$kegg_result <- NULL
    values$current_plot <- NULL
    values$current_plot_fonts <- NULL
    values$current_plot_meta <- NULL
    values$current_enhanced_plot <- NULL
    values$analysis_running <- TRUE
    values$analysis_attempted <- TRUE
    values$analysis_status <- list(go = "running", kegg = "running")
    values$analysis_metrics <- list()
    values$analysis_messages <- list(go = NULL, kegg = NULL)
    values$analysis_report <- NULL
    tryCatch(session$sendCustomMessage("toggleRunBtn", list(disabled = TRUE)), error = function(e) NULL)

    tryCatch({
      withProgress(message = "正在运行GO和KEGG富集分析...", value = 0, {
        setProgress(0.05, detail = "正在准备注释数据库与输入数据")
        tryCatch(get_annotation_info(species_snapshot), error = function(e) NULL)
        setProgress(0.10, detail = "正在运行GO富集分析")
        go_out <- tryCatch(
          run_go_enrichment(gene_snapshot, species_snapshot),
          error = function(e) list(status = "failed", result = NULL, metrics = list(input = length(gene_snapshot)), message = e$message)
        )
        values$go_result <- go_out$result
        values$analysis_status$go <- go_out$status
        values$analysis_metrics$go <- go_out$metrics
        values$analysis_messages$go <- go_out$message

        setProgress(0.45, detail = paste0("GO", status_label("", go_out$status), "，正在运行KEGG富集分析"))
        kegg_out <- tryCatch(
          run_kegg_enrichment(gene_snapshot, species_snapshot),
          error = function(e) list(status = "failed", result = NULL, metrics = list(input = length(gene_snapshot)), message = e$message)
        )
        values$kegg_result <- kegg_out$result
        values$analysis_status$kegg <- kegg_out$status
        values$analysis_metrics$kegg <- kegg_out$metrics
        values$analysis_messages$kegg <- kegg_out$message
        if (identical(kegg_out$status, "success")) set_kegg_filter_enabled(TRUE, clear_plots = TRUE)

        setProgress(0.80, detail = "正在生成分析简报：汇总GO/KEGG分类与植物过滤")
        values$analysis_report <- tryCatch(
          build_analysis_report_snapshot(
            gene_snapshot,
            species_snapshot,
            go_out$result,
            kegg_out$result,
            values$analysis_status,
            values$analysis_messages,
            import_snapshot
          ),
          error = function(e) list(
            report_error = paste0("分析简报生成失败：", e$message),
            warnings = paste0("分析简报生成失败：", e$message),
            conclusion = "GO和KEGG分析已经结束，但分析简报未能完成统计。"
          )
        )
        setProgress(0.98, detail = "分析简报已生成，正在完成")
      })
    }, finally = {
      values$analysis_running <- FALSE
      tryCatch(session$sendCustomMessage("toggleRunBtn", list(disabled = FALSE)), error = function(e) NULL)
    })

    completed <- c(
      paste0("GO ", status_label("", values$analysis_status$go)),
      paste0("KEGG ", status_label("", values$analysis_status$kegg))
    )
    notification_type <- if (any(unlist(values$analysis_status) == "success")) "message" else "warning"
    showNotification(paste(completed, collapse = "；"), type = notification_type, duration = 8)
  })

  metric_card <- function(title, value, note = NULL, accent = "#568C87", value_color = "#2C2A26") {
    div(
      class = "kpi-card",
      style = paste0("border-top: 3px solid ", accent, "; height: 100%;"),
      div(class = "kpi-label", title),
      div(class = "kpi-value", style = paste0("color:", value_color, ";"), value),
      if (!is.null(note)) div(class = "kpi-note", note)
    )
  }

  report_distribution_ui <- function(title, distribution, label_column) {
    if (is.null(distribution) || nrow(distribution) == 0) {
      return(div(
        class = "kpi-card",
        style = "height: 100%;",
        tags$strong(title, style = "color:#2C2A26;"),
        p("无显著条目", style = "color:#6B655C; margin:6px 0 0 0; font-size:13px;")
      ))
    }
    rows <- lapply(seq_len(nrow(distribution)), function(i) {
      tags$tr(
        tags$td(as.character(distribution[[label_column]][[i]])),
        tags$td(format(distribution$Count[[i]], big.mark = ","), style = "text-align:right;"),
        tags$td(format_report_percent(distribution$Percent[[i]]), style = "text-align:right;")
      )
    })
    div(
      class = "kpi-card",
      style = "height: 100%;",
      tags$strong(title, style = "color:#2C2A26;"),
      tags$table(
        class = "table table-sm mb-0 mt-2",
        style = "background:#FAF8F4; font-size:13px;",
        tags$thead(tags$tr(
          tags$th("分类", style = "background:#EFECE4; color:#2C2A26;"),
          tags$th("数量", style = "background:#EFECE4; color:#2C2A26; text-align:right;"),
          tags$th("占比", style = "background:#EFECE4; color:#2C2A26; text-align:right;")
        )),
        tags$tbody(rows)
      )
    )
  }

  output$analysis_report_ui <- renderUI({
    report <- values$analysis_report
    if (is.null(report)) {
      return(div(
        if (isTRUE(values$analysis_running)) "正在生成分析结果与简报，请稍候……" else "运行GO和KEGG富集分析后生成简报。",
        style = "color:#6B655C; padding:8px 0;"
      ))
    }
    if (!is.null(report$report_error)) {
      return(div(report$report_error, class = "callout-warn"))
    }
    deg_note <- if (isTRUE(report$direction_available)) {
      paste0("Up ", format(report$up, big.mark = ","), " / Down ", format(report$down, big.mark = ","))
    } else {
      "未提供Regulation/NS背景，全部输入基因作为分析基因集"
    }
    div(
      class = "d-flex flex-column gap-3",
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        metric_card("数据库基因总数", if (is.finite(report$database_total)) format(report$database_total, big.mark = ",") else "—", "当前注释数据库中的唯一基因", "#568C87", "#2C2A26"),
        metric_card("输入基因", format(report$input_total, big.mark = ","), paste0("占数据库基因总数 ", format_report_percent(report$input_database_percent)), "#568C87", "#3F6D68"),
        metric_card("差异基因", format(report$deg_total, big.mark = ","), paste0("占输入基因 ", format_report_percent(report$deg_input_percent), "；", deg_note), "#616C8C", "#616C8C")
      ),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        metric_card("GO显著富集条目", format(report$go_sig, big.mark = ","), "p.adjust ≤ 0.05", "#568C87", "#3F6D68"),
        metric_card("KEGG显著富集通路", format(report$kegg_sig, big.mark = ","), "植物过滤前；p.adjust ≤ 0.05", "#616C8C", "#2C2A26"),
        metric_card("植物过滤后显著通路", format(report$kegg_filtered_sig, big.mark = ","), "p.adjust ≤ 0.05", "#568C87", "#3F6D68")
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        report_distribution_ui("GO显著条目构成", report$go_distribution, "Ontology"),
        div(
          class = "kpi-card",
          style = "height: 100%;",
          tags$strong("KEGG植物适用性过滤摘要", style = "color:#2C2A26;"),
          p(
            paste0(
              "全部富集结果：原始 ", format(report$kegg_raw_total, big.mark = ","),
              "；植物适用 ", format(report$kegg_plant_total, big.mark = ","),
              "；智能排除 ", format(report$kegg_excluded_total, big.mark = ","), "。"
            ),
            style = "margin:8px 0 0 0; font-size:13.5px; color:#2C2A26;"
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        report_distribution_ui("KEGG显著通路Class I（过滤前）", report$kegg_raw_distribution, "ClassI"),
        report_distribution_ui("KEGG显著通路Class I（过滤后）", report$kegg_filtered_distribution, "ClassI")
      ),
      div(
        class = "callout-tip",
        tags$strong("自动结论", class = "d-block mb-1"),
        p(report$conclusion, class = "mb-0", style = "line-height:1.75;")
      ),
      if (length(report$warnings) > 0) div(
        class = "callout-warn",
        tags$strong("质量警告", class = "d-block mb-1"),
        tags$ul(class = "mb-0 ps-3", lapply(report$warnings, tags$li))
      )
    )
  })
  
  # GO结果摘要
  output$go_summary <- renderText({
    req(values$go_result)
    
    total <- nrow(values$go_result)
    
    # 处理Ontology列名的两种可能情况
    ont_col <- if ("ONTOLOGY" %in% colnames(values$go_result)) {
      values$go_result$ONTOLOGY
    } else if ("Ontology" %in% colnames(values$go_result)) {
      values$go_result$Ontology
    } else {
      rep(NA, nrow(values$go_result))
    }
    
    bp_count <- sum(ont_col == "BP", na.rm = TRUE)
    cc_count <- sum(ont_col == "CC", na.rm = TRUE)
    mf_count <- sum(ont_col == "MF", na.rm = TRUE)

    extra <- ""
    if (isTRUE(input$go_filter)) {
      df_filtered <- values$go_result %>% dplyr::filter(pvalue <= input$go_pval_filter, qvalue <= input$go_qval_filter)
      
      # 同样处理筛选后的Ontology统计
      ont_col_f <- if ("ONTOLOGY" %in% colnames(df_filtered)) {
        df_filtered$ONTOLOGY
      } else if ("Ontology" %in% colnames(df_filtered)) {
        df_filtered$Ontology
      } else {
        rep(NA, nrow(df_filtered))
      }
      
      bp_f <- sum(ont_col_f == "BP", na.rm = TRUE)
      cc_f <- sum(ont_col_f == "CC", na.rm = TRUE)
      mf_f <- sum(ont_col_f == "MF", na.rm = TRUE)
      extra <- paste0(
        "\n筛选条件：P≤", input$go_pval_filter, ", Q≤", input$go_qval_filter,
        "\n在该条件下显著富集通路数：", nrow(df_filtered),
        "\n筛后BP：", bp_f, "\n筛后CC：", cc_f, "\n筛后MF：", mf_f
      )
    }

    cp_ver <- as.character(utils::packageVersion("clusterProfiler"))
    paste(
      "GO富集分析摘要\n",
      "GO通路总数：", total, "\n",
      "生物过程(BP)：", bp_count, "\n",
      "细胞组分(CC)：", cc_count, "\n",
      "分子功能(MF)：", mf_count, "\n",
      "使用数据库：", map_species(input$species), "\n",
      "clusterProfiler版本：", cp_ver,
      extra
    )
  })
  
  kegg_plant_state <- reactive({
    req(values$kegg_result)
    kegg_class <- isolate(values$kegg_class)
    if (is.null(kegg_class)) {
      kegg_class <- tryCatch(load_kegg_brite_class(), error = function(e) NULL)
      if (!is.null(kegg_class)) isolate(values$kegg_class <- kegg_class)
    }
    plant_kegg_filter_state(
      values$kegg_result,
      kegg_class,
      pathway2name,
      legacy_pathway_names
    )
  })

  render_kegg_filter_status <- function(compact = FALSE) {
    state <- kegg_plant_state()
    kept <- nrow(state$filtered)
    excluded <- nrow(state$excluded)
    metadata_note <- if (state$metadata_complete) {
      "已使用KEGG BRITE分类与通路名称规则。"
    } else {
      "KEGG BRITE分类暂不可用，当前仅按明确的非植物物种名称进行部分过滤。"
    }
    if (compact) {
      div(
        class = "callout-muted mb-2",
        paste0("植物适用结果：", kept, "；智能排除：", excluded, "。"),
        tags$span(metadata_note, style = "color:#6B655C;")
      )
    } else {
      div(
        class = "callout-tip mb-2",
        paste0("原始通路：", nrow(state$raw), "；植物适用：", kept, "；智能排除：", excluded, "。 "),
        tags$span(metadata_note, style = "color:#5C564E;")
      )
    }
  }

  output$kegg_plant_filter_status <- renderUI(render_kegg_filter_status(FALSE))
  output$basic_kegg_filter_status <- renderUI(render_kegg_filter_status(TRUE))
  output$enhanced_kegg_filter_status <- renderUI(render_kegg_filter_status(TRUE))

  # KEGG结果摘要
  output$kegg_summary <- renderText({
    req(values$kegg_result)
    state <- kegg_plant_state()
    display_df <- if (kegg_plant_filter_enabled()) state$filtered else state$raw
    extra <- ""
    if (isTRUE(input$kegg_filter)) {
      df_filtered <- display_df %>% dplyr::filter(pvalue <= input$kegg_pval_filter, qvalue <= input$kegg_qval_filter)
      extra <- paste0(
        "\n筛选条件：P≤", input$kegg_pval_filter, ", Q≤", input$kegg_qval_filter,
        "\n在该条件下显著富集通路数：", nrow(df_filtered)
      )
    }
    cp_ver <- as.character(utils::packageVersion("clusterProfiler"))
    paste(
      "KEGG富集分析摘要\n",
      "原始富集通路数量：", nrow(state$raw), "\n",
      "植物适用通路数量：", nrow(state$filtered), "\n",
      "智能排除通路数量：", nrow(state$excluded), "\n",
      "当前表格数据：", if (kegg_plant_filter_enabled()) "智能过滤结果" else "原始结果", "\n",
      "使用数据库：", map_species(input$species), "\n",
      "clusterProfiler版本：", cp_ver,
      extra
    )
  })
  
  # GO结果表格
  output$go_table <- DT::renderDataTable({
    req(values$go_result)
    
    df <- values$go_result
    
    # 应用筛选条件
    if (input$go_filter) {
      df <- df %>%
        dplyr::filter(pvalue <= input$go_pval_filter, qvalue <= input$go_qval_filter)
    }
    
    if (nrow(df) > 0) {
      df$pvalue <- formatC(df$pvalue, format = "e", digits = 3)
      df$p.adjust <- formatC(df$p.adjust, format = "e", digits = 3)
      df$qvalue <- formatC(df$qvalue, format = "e", digits = 3)
    }
    
    DT::datatable(df, options = list(scrollX = TRUE, pageLength = 15))
  })
  
  # KEGG结果表格
  output$kegg_table <- DT::renderDataTable({
    req(values$kegg_result)
    state <- kegg_plant_state()
    df <- if (kegg_plant_filter_enabled()) state$filtered else state$raw
    
    # 应用筛选条件
    if (input$kegg_filter) {
      df <- df %>%
        dplyr::filter(pvalue <= input$kegg_pval_filter, qvalue <= input$kegg_qval_filter)
    }
    
    if (nrow(df) > 0) {
      df$pvalue <- formatC(df$pvalue, format = "e", digits = 3)
      df$p.adjust <- formatC(df$p.adjust, format = "e", digits = 3)
      df$qvalue <- formatC(df$qvalue, format = "e", digits = 3)
    }
    
    DT::datatable(df, options = list(scrollX = TRUE, pageLength = 15))
  })

  output$kegg_excluded_table <- DT::renderDataTable({
    state <- kegg_plant_state()
    excluded <- state$excluded %>%
      dplyr::transmute(
        ID = DisplayID,
        Name = DisplayName,
        `Class I` = ClassI,
        `Class II` = Category,
        Reason = PlantFilterReason
      )
    DT::datatable(excluded, options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE)
  })
  
  # 下载GO结果
  output$download_go <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      paste("GO_enrichment_", timestamp, ".csv", sep = "")
    },
    content = function(file) {
      readr::write_csv(values$go_result, file)
    }
  )
  
  # 下载KEGG结果
  output$download_kegg <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      paste("KEGG_enrichment_", timestamp, ".csv", sep = "")
    },
    content = function(file) {
      readr::write_csv(values$kegg_result, file)
    }
  )

  output$download_kegg_plant_filtered <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      paste0("KEGG_enrichment_plant_filtered_", timestamp, ".csv")
    },
    content = function(file) {
      readr::write_csv(kegg_plant_state()$filtered, file)
    }
  )

  output$download_group_template <- downloadHandler(
    filename = function() {
      "enrichment_group_template.csv"
    },
    content = function(file) {
      template <- data.frame(
        gene_id = c("Gene001", "Gene002", "Gene003", "Gene004"),
        group = c("up", "down", "up", "down"),
        stringsAsFactors = FALSE
      )
      readr::write_csv(template, file)
    }
  )

  get_enhanced_group <- function(required = FALSE) {
    if (!is.null(values$auto_group_mapping) && nrow(values$auto_group_mapping) > 0) {
      return(values$auto_group_mapping)
    }
    group_df <- read_group_mapping(input$enhanced_group_file)
    if (required && is.null(group_df)) {
      stop("当前图形需要分组信息：请上传含gene_id/group的分组文件，或重新上传含Regulation列的差异分析CSV")
    }
    group_df
  }

  get_enhanced_source_data <- function(analysis_type) {
    if (analysis_type == "go") {
      req(values$go_result)
      df <- add_enrichment_basics(values$go_result, "go")
      df <- apply_go_level2(df)
    } else {
      req(values$kegg_result)
      state <- kegg_plant_state()
      df <- if (kegg_plant_filter_enabled()) {
        state$classified[state$classified$PlantFilterStatus == "Kept", , drop = FALSE]
      } else {
        state$classified
      }
    }
    df
  }

  get_enhanced_candidate_data <- function(analysis_type, hidden_terms = NULL) {
    df <- get_enhanced_source_data(analysis_type)
    df$TermLabel <- make_enhanced_term_label(df, input$enhanced_label_mode %||% "name")
    filter_enhanced_terms(
      df,
      filter_options = input$enhanced_filter_options %||% character(),
      metric = input$enhanced_metric %||% "qvalue",
      threshold = input$enhanced_threshold %||% 0.05,
      top_n = input$enhanced_top_n %||% 20,
      top_by = input$enhanced_top_by %||% "metric",
      keep_terms = NULL,
      hidden_terms = hidden_terms
    )
  }

  observe({
    analysis_type <- input$enhanced_data_type %||% "go"
    current_hidden_terms <- values$enhanced_hidden_terms %||% character()
    base_key <- paste(
      analysis_type,
      input$enhanced_label_mode %||% "name",
      paste(input$enhanced_filter_options %||% character(), collapse = ","),
      input$enhanced_metric %||% "qvalue",
      input$enhanced_threshold %||% 0.05,
      input$enhanced_top_n %||% 20,
      input$enhanced_top_by %||% "metric",
      if (identical(analysis_type, "kegg") && kegg_plant_filter_enabled()) "plant_filtered" else "raw",
      sep = "::"
    )
    term_state <- tryCatch({
      source_df <- get_enhanced_source_data(analysis_type)
      source_df$TermLabel <- make_enhanced_term_label(source_df, input$enhanced_label_mode %||% "name")
      reset_picker <- !identical(isolate(values$enhanced_filter_key), base_key)
      hidden_terms <- current_hidden_terms
      if (reset_picker) {
        values$enhanced_filter_key <- base_key
        hidden_terms <- character()
        values$enhanced_hidden_terms <- hidden_terms
      }
      enhanced_term_picker_state(
        source_df,
        filter_options = input$enhanced_filter_options %||% character(),
        metric = input$enhanced_metric %||% "qvalue",
        threshold = input$enhanced_threshold %||% 0.05,
        top_n = input$enhanced_top_n %||% 20,
        top_by = input$enhanced_top_by %||% "metric",
        previous_hidden = hidden_terms,
        previous_choices = character(),
        current_selection = NULL,
        reset = FALSE
      )
    }, error = function(e) character())

    if (is.character(term_state)) {
      term_choices <- term_state
      selected_terms <- character()
      if (length(current_hidden_terms) > 0) values$enhanced_hidden_terms <- character()
      values$enhanced_choice_ids <- character()
      values$enhanced_visible_ids <- character()
    } else {
      term_choices <- term_state$choices
      selected_terms <- term_state$selected
      values$enhanced_choice_ids <- term_state$choice_ids
      values$enhanced_visible_ids <- term_state$visible_candidates$ID
    }

    freezeReactiveValue(input, "enhanced_keep_terms")
    values$enhanced_keep_key <- paste(values$enhanced_choice_ids, collapse = "\r")
    shinyWidgets::updatePickerInput(
      session,
      "enhanced_keep_terms",
      choices = term_choices,
      selected = selected_terms
    )
  }, priority = 50)

  observeEvent(input$enhanced_keep_terms, {
    # NULL means that the browser-side picker is not ready yet. An explicit
    # empty character vector is still treated as a real "deselect all" action.
    if (is.null(input$enhanced_keep_terms)) return()
    previous_choices <- isolate(values$enhanced_choice_ids %||% character())
    if (length(previous_choices) == 0) return()
    selected <- as.character(input$enhanced_keep_terms)
    previous_hidden <- isolate(values$enhanced_hidden_terms %||% character())
    newly_hidden <- setdiff(previous_choices, selected)
    restored <- intersect(previous_hidden, selected)
    next_hidden <- setdiff(union(previous_hidden, newly_hidden), restored)
    if (!identical(sort(next_hidden), sort(previous_hidden))) {
      values$enhanced_hidden_terms <- next_hidden
    }
  }, ignoreInit = TRUE, priority = 100)

  observeEvent(input$generate_enhanced_plot, {
    values$current_enhanced_plot <- NULL
    values$last_enhanced_error <- NULL
    withProgress(message = "正在绘图中...", value = 0, {
      tryCatch({
        incProgress(0.12, detail = "正在读取绘图参数")
        analysis_type <- input$enhanced_data_type %||% "go"
        plot_type <- input$enhanced_plot_type %||% "category_bar"
        bar_mode <- input$enhanced_bar_mode %||% "plain"
        circos_mode <- input$enhanced_circos_mode %||% "grouped"
        palette_id <- input$enhanced_palette %||% "nature_classic"
        font_selection <- resolve_plot_font(input$enhanced_font_family %||% "times_simsun")
        enhanced_font_family <- font_selection$family
        if (isTRUE(font_selection$fallback)) {
          showNotification(
            paste0("未检测到", font_selection$expected_latin, "，英文已回退为", font_selection$latin_source, "；中文使用", font_selection$source_family),
            type = "message", duration = 5
          )
        }
        enhanced_font_size <- input$enhanced_font_size %||% 12
        group_required <- plot_type == "difference_bubble" ||
          (plot_type == "circos" && circos_mode == "grouped") ||
          (plot_type == "category_bar" && bar_mode != "plain")

        incProgress(0.18, detail = "正在准备富集结果")
        group_df <- get_enhanced_group(required = group_required)
        plot_data <- get_enhanced_source_data(analysis_type)
        plot_data <- add_group_stats(plot_data, group_df)
        plot_data$TermLabel <- make_enhanced_term_label(plot_data, input$enhanced_label_mode %||% "name")
        selected_metric <- input$enhanced_metric %||% "qvalue"
        metric_values <- if (selected_metric %in% names(plot_data)) {
          safe_numeric(plot_data[[selected_metric]])
        } else if (identical(selected_metric, "qvalue") && "p.adjust" %in% names(plot_data)) {
          safe_numeric(plot_data$p.adjust)
        } else if ("pvalue" %in% names(plot_data)) {
          safe_numeric(plot_data$pvalue)
        } else {
          safe_numeric(plot_data$p.adjust)
        }
        if (all(is.na(metric_values)) && "p.adjust" %in% names(plot_data)) {
          metric_values <- safe_numeric(plot_data$p.adjust)
        }
        plot_data$Significance <- safe_neg_log10(metric_values)
        visible_ids <- isolate(values$enhanced_visible_ids %||% character())
        incProgress(0.25, detail = "正在同步当前选择")
        matched_rows <- match(visible_ids, plot_data$ID)
        plot_data <- plot_data[matched_rows[!is.na(matched_rows)], , drop = FALSE]

        if (nrow(plot_data) == 0) {
          showNotification("当前筛选条件下没有可绘制的增强图数据", type = "warning", duration = 5)
          return()
        }
        requested_top_n <- max(1L, as.integer(input$enhanced_top_n %||% 20))
        if ("top_n" %in% (input$enhanced_filter_options %||% character()) && nrow(plot_data) < requested_top_n) {
          showNotification(
            paste0(
              "指定Top ", requested_top_n, "，经植物适用性过滤、手动隐藏和显著性阈值筛选后仅有",
              nrow(plot_data), "个合格条目，已全部绘制。"
            ),
            type = "warning", duration = 9
          )
        }
        if (identical(analysis_type, "kegg") && identical(plot_type, "category_bar")) {
          class_ii <- as.character(plot_data$Category %||% rep("Unclassified", nrow(plot_data)))
          class_ii[is.na(class_ii) | class_ii == ""] <- "Unclassified"
          showNotification(
            paste0(
              nrow(plot_data), "条KEGG通路参与分类汇总，最终绘制",
              length(unique(class_ii)), "个Class II分类柱。"
            ),
            type = "message", duration = 8
          )
        }
        density_note <- layout_density_warning(
          plot_type,
          nrow(plot_data),
          input$enhanced_plot_width %||% 13,
          input$enhanced_plot_height %||% 10,
          base_size = enhanced_font_size,
          outer_size = input$circos_outer_font_size %||% 12
        )
        if (!is.null(density_note)) {
          showNotification(density_note, type = "warning", duration = 9)
        }

        incProgress(0.35, detail = "正在生成图形")
        if (plot_type == "category_bar") {
          p <- make_category_bar_plot(
            plot_data,
            group_df = group_df,
            mode = bar_mode,
            analysis_type = analysis_type,
            total_genes = length(values$gene_ids),
            label_mode = input$enhanced_label_mode %||% "name",
            palette_id = palette_id,
            plot_width = input$enhanced_plot_width %||% 13,
            plot_height = input$enhanced_plot_height %||% 10,
            font_family = enhanced_font_family,
            base_size = enhanced_font_size,
            fonts = font_selection
          )
          values$current_enhanced_plot <- list(
            kind = "category",
            plot_type = plot_type,
            plot = p,
            data = plot_data,
            group_df = group_df,
            mode = bar_mode,
            analysis_type = analysis_type,
            total_genes = length(values$gene_ids),
            label_mode = input$enhanced_label_mode %||% "name",
            palette_id = palette_id,
            font_family = enhanced_font_family,
            base_size = enhanced_font_size,
            fonts = font_selection,
            built_width = input$enhanced_plot_width %||% 13,
            built_height = input$enhanced_plot_height %||% 10
          )
        } else if (plot_type == "difference_bubble") {
          p <- make_difference_bubble_plot(
            plot_data,
            analysis_type = analysis_type,
            metric = input$enhanced_metric %||% "qvalue",
            top_n = input$enhanced_top_n %||% 20,
            palette_id = palette_id,
            font_family = enhanced_font_family,
            base_size = enhanced_font_size,
            show_table_title = isTRUE(input$enhanced_show_bubble_title),
            plot_width = input$enhanced_plot_width %||% 13,
            plot_height = input$enhanced_plot_height %||% 7.2
          )
          values$current_enhanced_plot <- list(
            kind = "difference",
            plot_type = plot_type,
            plot = p,
            data = plot_data,
            analysis_type = analysis_type,
            metric = input$enhanced_metric %||% "qvalue",
            top_n = input$enhanced_top_n %||% 20,
            palette_id = palette_id,
            font_family = enhanced_font_family,
            base_size = enhanced_font_size,
            show_table_title = isTRUE(input$enhanced_show_bubble_title),
            fonts = font_selection
          )
        } else {
          values$current_enhanced_plot <- list(
            kind = "circos",
            plot_type = plot_type,
            data = plot_data,
            title = if (analysis_type == "go") "GO enrichment circos" else "KEGG enrichment circos",
            top_n = input$enhanced_top_n %||% 20,
            metric = input$enhanced_metric %||% "qvalue",
            grouped = identical(circos_mode, "grouped"),
            palette_id = palette_id,
            font_family = enhanced_font_family,
            fonts = font_selection,
            base_size = enhanced_font_size,
            outer_font_size = input$circos_outer_font_size %||% 12,
            track_font_size = input$circos_track_font_size %||% 9,
            axis_font_size = input$circos_axis_font_size %||% 9,
            legend_font_size = input$circos_legend_font_size %||% 13
          )
        }

        incProgress(0.1, detail = "正在完成")
        showNotification("增强图表生成成功！", type = "message", duration = 3)
      }, error = function(e) {
        values$current_enhanced_plot <- NULL
        values$last_enhanced_error <- e$message
        showNotification(paste("增强图表生成失败：", e$message), type = "error", duration = 8)
      })
    })
  })

  output$enhanced_plot_generated <- reactive({
    !is.null(values$current_enhanced_plot)
  })
  outputOptions(output, "enhanced_plot_generated", suspendWhenHidden = FALSE)

  output$enhanced_plot_ui <- renderUI({
    width <- max(1, safe_numeric(input$enhanced_plot_width %||% 13))
    height <- max(1, safe_numeric(input$enhanced_plot_height %||% 10))
    width_px <- round(width * 96)
    height_px <- round(height * 96)
    div(
      class = "plot-pan-viewport",
      title = "可使用鼠标或触控拖动浏览大图",
      div(
        class = "plot-pan-stage",
        div(
          class = "plot-fixed-canvas",
          style = paste0("width:", width_px, "px;height:", height_px, "px;"),
          plotOutput("enhanced_enrichment_plot", width = paste0(width_px, "px"), height = paste0(height_px, "px"))
        )
      ),
    )
  })

  output$enhanced_enrichment_plot <- renderPlot({
    req(values$current_enhanced_plot)
    withProgress(message = "正在绘图中...", value = 0, {
      incProgress(0.6, detail = "正在渲染图形")
      print_or_draw_enhanced_plot(values$current_enhanced_plot, input$enhanced_plot_width, input$enhanced_plot_height)
      incProgress(0.4, detail = "绘图完成")
    })
  }, width = function() input$enhanced_plot_width * 96, height = function() input$enhanced_plot_height * 96, res = 96)

  output$download_enhanced_pdf <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      req(values$current_enhanced_plot)
      paste0("enhanced_enrichment_", values$current_enhanced_plot$plot_type, "_", timestamp, ".pdf")
    },
    content = function(file) {
      req(values$current_enhanced_plot)
      withProgress(message = "正在导出PDF...", value = 0, {
        incProgress(0.4, detail = "正在写入文件")
        save_enhanced_plot(file, values$current_enhanced_plot, input$enhanced_plot_width, input$enhanced_plot_height, "pdf")
        incProgress(0.6, detail = "导出完成")
      })
    }
  )

  output$download_enhanced_png <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      req(values$current_enhanced_plot)
      paste0("enhanced_enrichment_", values$current_enhanced_plot$plot_type, "_", timestamp, ".png")
    },
    content = function(file) {
      req(values$current_enhanced_plot)
      withProgress(message = "正在导出PNG...", value = 0, {
        incProgress(0.4, detail = "正在写入文件")
        save_enhanced_plot(file, values$current_enhanced_plot, input$enhanced_plot_width, input$enhanced_plot_height, "png")
        incProgress(0.6, detail = "导出完成")
      })
    }
  )

  output$download_enhanced_svg <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      req(values$current_enhanced_plot)
      paste0("enhanced_enrichment_", values$current_enhanced_plot$plot_type, "_", timestamp, ".svg")
    },
    content = function(file) {
      req(values$current_enhanced_plot)
      withProgress(message = "正在导出SVG...", value = 0, {
        incProgress(0.4, detail = "正在写入文件")
        save_enhanced_plot(file, values$current_enhanced_plot, input$enhanced_plot_width, input$enhanced_plot_height, "svg")
        incProgress(0.6, detail = "导出完成")
      })
    }
  )
  
  # 生成图表
  observeEvent(input$generate_plot, {
    values$current_plot <- NULL
    values$current_plot_fonts <- NULL
    values$current_plot_meta <- NULL
    withProgress(message = "正在绘图中...", value = 0, {
      tryCatch({
      incProgress(0.15, detail = "正在准备数据")
      plot_data <- NULL
      font_selection <- resolve_plot_font(input$font_family %||% "times_simsun")
      plot_font_family <- font_selection$family
      if (isTRUE(font_selection$fallback)) {
        showNotification(
          paste0("未检测到", font_selection$expected_latin, "，英文已回退为", font_selection$latin_source, "；中文使用", font_selection$source_family),
          type = "message", duration = 5
        )
      }
      
      if (input$plot_type == "go") {
        req(values$go_result)
        plot_data <- values$go_result
        
        # 标准化Ontology列名以便后续处理
        if ("ONTOLOGY" %in% colnames(plot_data) && !"Ontology" %in% colnames(plot_data)) {
          plot_data$Ontology <- plot_data$ONTOLOGY
        }
        
        # GO分类筛选与分组Top-N
        mode <- input$go_ontology
        if (mode %in% c("BP","MF","CC")) {
          plot_data <- dplyr::filter(plot_data, Ontology == mode)
        }
      } else {
        req(values$kegg_result)
        filter_state <- kegg_plant_state()
        if (kegg_plant_filter_enabled()) {
          plot_data <- filter_state$filtered
          if (!filter_state$metadata_complete) {
            showNotification("KEGG BRITE分类不可用，当前仅按明确的非植物物种名称进行部分过滤", type = "warning", duration = 8)
          }
        } else {
          plot_data <- filter_state$raw
        }
        plot_data <- prepare_kegg_metadata(
          plot_data,
          isolate(values$kegg_class),
          pathway2name,
          legacy_pathway_names
        )
      }
      
      incProgress(0.25, detail = "正在筛选条目")
      # 数据筛选：P值阈值使用pvalue；q值优先使用qvalue，不可用时回退到p.adjust
      p_metric <- if ("pvalue" %in% colnames(plot_data)) {
        suppressWarnings(as.numeric(plot_data$pvalue))
      } else {
        suppressWarnings(as.numeric(plot_data$p.adjust))
      }
      q_metric <- if ("qvalue" %in% colnames(plot_data) && any(!is.na(plot_data$qvalue))) {
        suppressWarnings(as.numeric(plot_data$qvalue))
      } else {
        suppressWarnings(as.numeric(plot_data$p.adjust))
      }
      plot_data <- plot_data %>%
        dplyr::mutate(.plot_p = p_metric, .plot_q = q_metric) %>%
        dplyr::filter(!is.na(.plot_p), !is.na(.plot_q), .plot_p <= input$plot_pval, .plot_q <= input$plot_qval)

      # Top-N策略
      requested_top_n <- max(1L, as.integer(input$top_n %||% 20))
      top_n_shortfall_note <- NULL
      if (input$plot_type == "go" && input$go_ontology == "by_ontology") {
        ontology_levels <- c("BP", "MF", "CC")
        available_by_ontology <- table(factor(as.character(plot_data$Ontology), levels = ontology_levels))
        plot_data <- plot_data %>%
          dplyr::group_by(Ontology) %>%
          dplyr::arrange(p.adjust, .by_group = TRUE) %>%
          dplyr::slice_head(n = requested_top_n) %>%
          dplyr::ungroup()
        underfilled <- ontology_levels[as.integer(available_by_ontology) < requested_top_n]
        if (length(underfilled) > 0) {
          top_n_shortfall_note <- paste0(
            "当前P/Q阈值下部分GO本体不足指定Top ", requested_top_n, "：",
            paste0(underfilled, " ", as.integer(available_by_ontology[underfilled]), "/", requested_top_n, collapse = "；"),
            "。已分别绘制各本体的全部合格条目。"
          )
        }
      } else {
        available_before_top <- nrow(plot_data)
        plot_data <- plot_data %>% dplyr::arrange(p.adjust) %>% dplyr::slice_head(n = requested_top_n)
        if (available_before_top < requested_top_n) {
          filter_scope <- if (identical(input$plot_type, "kegg")) {
            "植物适用性及P/Q阈值筛选"
          } else {
            "GO本体及P/Q阈值筛选"
          }
          top_n_shortfall_note <- paste0(
            "指定Top ", requested_top_n, "，应用当前", filter_scope, "后仅有",
            available_before_top, "个合格条目，已全部绘制。"
          )
        }
      }
      
      if (nrow(plot_data) == 0) {
        showNotification("在当前阈值下没有数据可绘制", type = "warning", duration = 5)
        return()
      }
      if (!is.null(top_n_shortfall_note)) {
        showNotification(top_n_shortfall_note, type = "warning", duration = 9)
      }
      density_note <- layout_density_warning(
        "basic",
        nrow(plot_data),
        input$plot_width %||% 12,
        input$plot_height %||% 8,
        base_size = input$font_size %||% 14
      )
      if (!is.null(density_note)) {
        showNotification(density_note, type = "warning", duration = 9)
      }

      plot_data <- dplyr::select(plot_data, -dplyr::any_of(c(".plot_p", ".plot_q")))
      
      incProgress(0.25, detail = "正在生成图形")
      # 创建图表
      default_title <- if (input$plot_type == "go") {
        if (input$go_ontology == "none") {
          "GO Enrichment Analysis"
        } else if (input$go_ontology == "by_ontology") {
          "GO Enrichment Analysis - BP/MF/CC"
        } else {
          paste("GO Enrichment Analysis -", input$go_ontology)
        }
      } else {
        "KEGG Enrichment Analysis"
      }
      plot_title <- if (isTRUE(input$show_plot_title)) {
        if (!is.null(input$plot_title_text) && trimws(input$plot_title_text) != "") input$plot_title_text else default_title
      } else {
        NULL
      }
      
      # 设置轴标题
      x_title <- if(input$show_axis_titles && !is.null(input$x_axis_title) && input$x_axis_title != "") input$x_axis_title else NULL
      y_title <- if(input$show_axis_titles && !is.null(input$y_axis_title) && input$y_axis_title != "") input$y_axis_title else NULL
  color_legend_title <- if (!is.null(input$color_legend_title) && input$color_legend_title != "") input$color_legend_title else "-log10(p.adjust)"
  size_legend_title <- if (!is.null(input$size_legend_title) && input$size_legend_title != "") input$size_legend_title else "Gene Count"
      
      # 生成左侧标签列
      if (input$plot_type == "go") {
        id_vec <- plot_data$ID
        name_vec <- if (!is.null(plot_data$Description)) plot_data$Description else if (!is.null(plot_data$GO_Description)) plot_data$GO_Description else plot_data$ID
        label_vec <- switch(input$y_label_mode,
                            "id" = id_vec,
                            "name" = name_vec,
                            "id_name" = ifelse(name_vec == id_vec, id_vec, paste0(id_vec, " [", name_vec, "]")),
                            name_vec)
      } else {
        label_vec <- make_enhanced_term_label(plot_data, input$y_label_mode %||% "id_name")
      }
      label_width_pt <- max(90, min(260, safe_numeric(input$plot_width %||% 12) * 72 * 0.32))
      plot_data$Label <- format_bar_axis_label(
        label_vec,
        max_width_pt = label_width_pt,
        label_size = input$font_size %||% 14,
        fonts = font_selection
      )

      if (input$chart_type == "dotplot") {
        p <- ggplot(plot_data, aes(x = Count, y = reorder(Label, Count))) +
          geom_point(aes(size = Count, color = -log10(p.adjust)), alpha = 0.9) +
          scale_color_gradient(low = input$low_color, high = input$high_color, na.value = nature_palette[["neutral_mid"]]) +
          scale_size_continuous(range = c(2.8, 9.5)) +
          scale_y_discrete(labels = identity) +
          labs(
            title = plot_title,
            x = x_title,
            y = y_title,
            color = color_legend_title,
            size = size_legend_title
          )
        if (!isTRUE(input$show_color_legend)) {
          p <- p + guides(color = "none")
        }
        if (!isTRUE(input$show_size_legend)) {
          p <- p + guides(size = "none")
        }
        if (input$plot_type == "go" && input$go_ontology == "by_ontology") {
          p <- p + facet_wrap(~Ontology, scales = "free_y")
        }
      } else {
        p <- ggplot(plot_data, aes(y = reorder(Label, Count), x = Count, fill = -log10(p.adjust))) +
          geom_col(width = 0.7, colour = "white", linewidth = 0.15) +
          scale_fill_gradient(low = input$low_color, high = input$high_color, na.value = nature_palette[["neutral_mid"]]) +
          scale_x_continuous(expand = expansion(mult = c(0, 0.08))) +
          scale_y_discrete(labels = identity) +
          labs(
            title = plot_title,
            x = x_title,
            y = y_title,
            fill = color_legend_title
          )
        if (!isTRUE(input$show_color_legend)) {
          p <- p + guides(fill = "none")
        }
        if (input$plot_type == "go" && input$go_ontology == "by_ontology") {
          p <- p + facet_wrap(~Ontology, scales = "free_y")
        }
      }

      # 主题切换
      p <- p +
        basic_plot_theme(input$gg_theme, base_family = plot_font_family, base_size = input$font_size %||% 14) +
        theme(axis.text = element_text(face = "plain"), axis.text.y = element_text(face = "plain"))
      
      values$current_plot <- p
      values$current_plot_fonts <- font_selection
      values$current_plot_meta <- list(analysis_type = input$plot_type, chart_type = input$chart_type)
      incProgress(0.35, detail = "绘图完成")
      showNotification("图表生成成功！", type = "message", duration = 3)
      
      }, error = function(e) {
        showNotification(paste("图表生成失败：", e$message), type = "error", duration = 5)
      })
    })
  })
  
  # 图表生成状态
  output$plot_generated <- reactive({
    return(!is.null(values$current_plot))
  })
  outputOptions(output, 'plot_generated', suspendWhenHidden = FALSE)
  
  # 显示图表
  output$basic_plot_ui <- renderUI({
    width <- max(1, safe_numeric(input$plot_width %||% 12))
    height <- max(1, safe_numeric(input$plot_height %||% 8))
    width_px <- round(width * 96)
    height_px <- round(height * 96)
    div(
      class = "plot-pan-viewport",
      title = "可使用鼠标或触控拖动浏览大图",
      div(
        class = "plot-pan-stage",
        div(
          class = "plot-fixed-canvas",
          style = paste0("width:", width_px, "px;height:", height_px, "px;"),
          plotOutput("enrichment_plot", width = paste0(width_px, "px"), height = paste0(height_px, "px"))
        )
      ),
    )
  })

  output$enrichment_plot <- renderPlot({
    req(values$current_plot)
    withProgress(message = "正在绘图中...", value = 0, {
      incProgress(0.6, detail = "正在渲染图形")
      draw_plot_with_fonts(values$current_plot, values$current_plot_fonts %||% register_plot_fonts(), dpi = 96)
      incProgress(0.4, detail = "绘图完成")
    })
  }, width = function() input$plot_width * 96, height = function() input$plot_height * 96, res = 96)
  
  # 下载图表 - PDF
  output$download_pdf <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      req(values$current_plot, values$current_plot_meta)
      plot_name <- ifelse(values$current_plot_meta$analysis_type == "go", "GO", "KEGG")
      chart_name <- ifelse(values$current_plot_meta$chart_type == "dotplot", "dotplot", "barplot")
      paste(plot_name, "_", chart_name, "_", timestamp, ".pdf", sep = "")
    },
    content = function(file) {
      req(values$current_plot)
      withProgress(message = "正在导出PDF...", value = 0, {
        incProgress(0.4, detail = "正在写入文件")
        save_ggplot_file(file, values$current_plot, input$plot_width, input$plot_height, "pdf", fonts = values$current_plot_fonts)
        incProgress(0.6, detail = "导出完成")
      })
    }
  )
  # 下载图表 - PNG
  output$download_png <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      req(values$current_plot, values$current_plot_meta)
      plot_name <- ifelse(values$current_plot_meta$analysis_type == "go", "GO", "KEGG")
      chart_name <- ifelse(values$current_plot_meta$chart_type == "dotplot", "dotplot", "barplot")
      paste(plot_name, "_", chart_name, "_", timestamp, ".png", sep = "")
    },
    content = function(file) {
      req(values$current_plot)
      withProgress(message = "正在导出PNG...", value = 0, {
        incProgress(0.4, detail = "正在写入文件")
        save_ggplot_file(file, values$current_plot, input$plot_width, input$plot_height, "png", fonts = values$current_plot_fonts)
        incProgress(0.6, detail = "导出完成")
      })
    }
  )
  # 下载图表 - SVG
  output$download_svg <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      req(values$current_plot, values$current_plot_meta)
      plot_name <- ifelse(values$current_plot_meta$analysis_type == "go", "GO", "KEGG")
      chart_name <- ifelse(values$current_plot_meta$chart_type == "dotplot", "dotplot", "barplot")
      paste(plot_name, "_", chart_name, "_", timestamp, ".svg", sep = "")
    },
    content = function(file) {
      req(values$current_plot)
      withProgress(message = "正在导出SVG...", value = 0, {
        incProgress(0.4, detail = "正在写入文件")
        save_ggplot_file(file, values$current_plot, input$plot_width, input$plot_height, "svg", fonts = values$current_plot_fonts)
        incProgress(0.6, detail = "导出完成")
      })
    }
  )
}

# 运行应用（交互模式默认在系统浏览器中宽屏打开，命令行或无头测试保持默认不弹窗）
app_options <- if (interactive() && !identical(Sys.getenv("SHINY_NO_BROWSER"), "1")) {
  list(launch.browser = utils::browseURL)
} else {
  list()
}
shinyApp(ui = ui, server = server, options = app_options)
