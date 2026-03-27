# 富集分析自助分析平台
# version 1.3.2
# last update: 2026/3/27
# Author: Yuntao Zhu
# 作者：朱云涛

library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(DT)
library(plotly)
library(ggplot2)
library(dplyr)
library(readr)
library(readxl)
library(stringr)
library(GO.db)
library(KEGG.db)
library(clusterProfiler)
library(AnnotationDbi)
library(enrichplot)
library(RColorBrewer)
library(colourpicker)

load_dataset_config <- function(config_path = "dataset.config") {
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

dataset_meta <- load_dataset_config("dataset.config")

for (pkg_name in dataset_meta$package_name) {
  suppressPackageStartupMessages(
    library(pkg_name, character.only = TRUE, quietly = TRUE, warn.conflicts = FALSE)
  )
}

species_choices <- stats::setNames(dataset_meta$package_name, dataset_meta$display_name)
default_species <- dataset_meta$package_name[[1]]

pathway2name <- read_csv("~/Rscripts/enrichment/pathway2name.csv")

ui <- dashboardPage(
  dashboardHeader(title = "富集分析平台"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("数据导入", tabName = "data_import", icon = icon("upload")),
      menuItem("富集分析", tabName = "enrichment", icon = icon("chart-line")),
      menuItem("GO结果", tabName = "go_results", icon = icon("table")),
      menuItem("KEGG结果", tabName = "kegg_results", icon = icon("table")),
      menuItem("结果可视化", tabName = "visualization", icon = icon("chart-bar")),
      menuItem("更新日志", tabName = "changelog", icon = icon("history"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f4f4;
        }
        .box {
          border-top-color: #3c8dbc;
        }
        .btn-download {
          margin-top: 10px;
        }
      "))
    ),
    
    tabItems(
      # 数据导入页面
      tabItem(tabName = "data_import",
        fluidRow(
          box(
            title = "基因ID输入", status = "primary", solidHeader = TRUE, width = 12,
            h4("输入方式选择"),
            radioButtons("input_method", "选择输入方式：",
                        choices = list("上传文件" = "file", "文本输入" = "text"),
                        selected = "text"),
            
            conditionalPanel(
              condition = "input.input_method == 'file'",
              h5("支持格式：CSV, TSV, XLS"),
              fileInput("gene_file", "选择文件：",
                       accept = c(".csv", ".tsv", ".xls", ".xlsx", ".txt")),
              p("注意：程序将自动提取文件第一列作为基因ID", style = "color: #666;")
            ),
            
            conditionalPanel(
              condition = "input.input_method == 'text'",
              h5("直接输入基因ID列表"),
              textAreaInput("gene_text", "基因ID（每行一个）：",
                           placeholder = "例如：\nLily07G02690.1\nLily03G01234.1\n...",
                           rows = 10, width = "100%"),
              p("请每行输入一个基因ID", style = "color: #666;")
            ),
            
            h4("注释数据库选择"),
            selectInput("species", "选择注释数据库：",
                       choices = species_choices,
                       selected = default_species),
            verbatimTextOutput("species_id_hint"),
            
            br(),
            actionButton("confirm_input", "确认输入", class = "btn-primary btn-lg"),
            br(), br(),
            
            conditionalPanel(
              condition = "output.data_loaded",
              div(
                h5("数据概览", style = "color: #3c8dbc;"),
                verbatimTextOutput("data_summary"),
                style = "background-color: #f9f9f9; padding: 15px; border-radius: 5px;"
              )
            )
          )
        )
      ),
      
      # 富集分析页面
      tabItem(tabName = "enrichment",
        fluidRow(
          box(
            title = "运行富集分析", status = "primary", solidHeader = TRUE, width = 12,
            
            conditionalPanel(
              condition = "!output.data_loaded",
              div(
                h4("请先导入基因数据", style = "color: #d9534f;"),
                p("请到数据导入页面上传文件或输入基因ID列表"),
                style = "text-align: center; padding: 20px;"
              )
            ),
            
            conditionalPanel(
              condition = "output.data_loaded",
              fluidRow(
                column(6,
                  actionButton("run_go", "运行GO富集分析", class = "btn-success btn-lg", width = "100%"),
                  br(), br(),
                  conditionalPanel(
                    condition = "output.go_running",
                    div("GO分析进行中...", class = "text-info")
                  )
                ),
                column(6,
                  actionButton("run_kegg", "运行KEGG富集分析", class = "btn-success btn-lg", width = "100%"),
                  br(), br(),
                  conditionalPanel(
                    condition = "output.kegg_running",
                    div("KEGG分析进行中...", class = "text-info")
                  )
                )
              ),
              
              br(),
              
              conditionalPanel(
                condition = "output.go_done || output.kegg_done",
                h4("分析状态", style = "color: #3c8dbc;"),
                fluidRow(
                  column(6,
                    conditionalPanel(
                      condition = "output.go_done",
                      div("GO富集分析完成", class = "text-success", style = "font-weight: bold;")
                    )
                  ),
                  column(6,
                    conditionalPanel(
                      condition = "output.kegg_done",
                      div("KEGG富集分析完成", class = "text-success", style = "font-weight: bold;")
                    )
                  )
                ),
                br(),
                div(
                  h5("分析简报", style = "color: #3c8dbc;"),
                  verbatimTextOutput("analysis_summary"),
                  style = "background-color: #f9f9f9; padding: 15px; border-radius: 5px;"
                )
              )
            )
          )
        )
      ),
      
      # GO结果页面
      tabItem(tabName = "go_results",
        fluidRow(
          box(
            title = "GO富集分析结果", status = "primary", solidHeader = TRUE, width = 12,
            
            conditionalPanel(
              condition = "!output.go_done",
              div(
                h4("暂无GO分析结果", style = "color: #d9534f;"),
                p("请先在富集分析页面运行GO富集分析"),
                style = "text-align: center; padding: 20px;"
              )
            ),
            
            conditionalPanel(
              condition = "output.go_done",
              div(
                h5("结果摘要", style = "color: #3c8dbc;"),
                verbatimTextOutput("go_summary"),
                style = "background-color: #f9f9f9; padding: 15px; border-radius: 5px; margin-bottom: 15px;"
              ),
              
              fluidRow(
                column(4,
                  checkboxInput("go_filter", "启用阈值筛选", value = FALSE)
                ),
                column(4,
                  conditionalPanel(
                    condition = "input.go_filter",
                    numericInput("go_pval_filter", "P值阈值：", value = 0.05, min = 0, max = 1, step = 0.01)
                  )
                ),
                column(4,
                  conditionalPanel(
                    condition = "input.go_filter",
                    numericInput("go_qval_filter", "Q值阈值：", value = 0.2, min = 0, max = 1, step = 0.01)
                  )
                )
              ),
              
              downloadButton("download_go", "下载GO结果", class = "btn-download btn-info"),
              br(), br(),
              
              DT::dataTableOutput("go_table")
            )
          )
        )
      ),
      
      # KEGG结果页面
      tabItem(tabName = "kegg_results",
        fluidRow(
          box(
            title = "KEGG富集分析结果", status = "primary", solidHeader = TRUE, width = 12,
            
            conditionalPanel(
              condition = "!output.kegg_done",
              div(
                h4("暂无KEGG分析结果", style = "color: #d9534f;"),
                p("请先在富集分析页面运行KEGG富集分析"),
                style = "text-align: center; padding: 20px;"
              )
            ),
            
            conditionalPanel(
              condition = "output.kegg_done",
              div(
                h5("结果摘要", style = "color: #3c8dbc;"),
                verbatimTextOutput("kegg_summary"),
                style = "background-color: #f9f9f9; padding: 15px; border-radius: 5px; margin-bottom: 15px;"
              ),
              
              fluidRow(
                column(4,
                  checkboxInput("kegg_filter", "启用阈值筛选", value = FALSE)
                ),
                column(4,
                  conditionalPanel(
                    condition = "input.kegg_filter",
                    numericInput("kegg_pval_filter", "P值阈值：", value = 0.05, min = 0, max = 1, step = 0.01)
                  )
                ),
                column(4,
                  conditionalPanel(
                    condition = "input.kegg_filter",
                    numericInput("kegg_qval_filter", "Q值阈值：", value = 0.2, min = 0, max = 1, step = 0.01)
                  )
                )
              ),
              
              downloadButton("download_kegg", "下载KEGG结果", class = "btn-download btn-info"),
              br(), br(),
              
              DT::dataTableOutput("kegg_table")
            )
          )
        )
      ),
      
      # 更新日志页面
      tabItem(tabName = "changelog",
        fluidRow(
          box(
            title = "版本更新日志", status = "primary", solidHeader = TRUE, width = 12,
            
            div(
              style = "padding: 20px;",
              
              h3("v1.3.2", style = "color: #3c8dbc; border-bottom: 2px solid #3c8dbc; padding-bottom: 10px;"),
              h5("更新日期：2026年3月27日", style = "color: #666; margin-bottom: 15px;"),
              tags$ul(
                style = "font-size: 15px; line-height: 1.8;",
                tags$li("修复绘图模块阈值筛选逻辑：P值阈值改为按pvalue筛选，不再错误使用p.adjust"),
                tags$li("增强绘图筛选兼容性：当qvalue缺失时自动回退使用p.adjust，减少误判“无可绘制数据”")
              ),
              br(),

              h3("v1.3.1", style = "color: #3c8dbc; border-bottom: 2px solid #3c8dbc; padding-bottom: 10px;"),
              h5("更新日期：2026年3月27日", style = "color: #666; margin-bottom: 15px;"),
              tags$ul(
                style = "font-size: 15px; line-height: 1.8;",
                tags$li("修复GO富集分析在基因ID与注释库不匹配时只返回空结果的问题，新增重叠检查与明确提示"),
                tags$li("选择注释数据库后显示该库部分序列ID示例，便于核对输入格式")
              ),
              br(),

              h3("v1.3.0", style = "color: #3c8dbc; border-bottom: 2px solid #3c8dbc; padding-bottom: 10px;"),
              h5("更新日期：2026年3月27日", style = "color: #666; margin-bottom: 15px;"),
              tags$ul(
                style = "font-size: 15px; line-height: 1.8;",
                tags$li("将物种数据库配置从R脚本迁移至dataset.config"),
                tags$li("分析时根据dataset.config动态读取元数据和OrgDb对象"),
                tags$li("新增物种时仅需维护dataset.config即可生效")
              ),
              br(),

              h3("v1.2.7", style = "color: #3c8dbc; border-bottom: 2px solid #3c8dbc; padding-bottom: 10px;"),
              h5("更新日期：2026年1月30日", style = "color: #666; margin-bottom: 15px;"),
              tags$ul(
                style = "font-size: 15px; line-height: 1.8;",
                tags$li("添加了东方百合'索邦'2026版根尖参考转录组的注释数据库")
              ),
              br(),

              h3("v1.2.6", style = "color: #3c8dbc; border-bottom: 2px solid #3c8dbc; padding-bottom: 10px;"),
              h5("更新日期：2025年10月8日", style = "color: #666; margin-bottom: 15px;"),
              tags$ul(
                style = "font-size: 15px; line-height: 1.8;",
                tags$li("添加了东方百合'索邦'2025版参考转录组的注释数据库"),
                tags$li("默认数据输出模式更改为数据框输入"),
                tags$li("修复了偶尔出现的GO/KEGG结果出现NA导致报错的bug")
              ),
              br(),
              
              h3("v1.2.5", style = "color: #3c8dbc; border-bottom: 2px solid #3c8dbc; padding-bottom: 10px;"),
              h5("更新日期：2025年9月16日", style = "color: #666; margin-bottom: 15px;"),
              tags$ul(
                style = "font-size: 15px; line-height: 1.8;",
                tags$li("添加了对岷江百合的支持"),
                tags$li("改进了数据处理性能"),
                tags$li("修复了已知bug")
              ),
              br(),
              
              h3("历史版本", style = "color: #3c8dbc; border-bottom: 2px solid #3c8dbc; padding-bottom: 10px;"),
              tags$ul(
                style = "font-size: 15px; line-height: 1.8;",
                tags$li(tags$strong("v1.2.1-v1.2.4"), " - 添加了KEGG富集分析功能，修复若干bug"),
                tags$li(tags$strong("v1.1.0"), " - 添加了可视化参数自定义功能"),
                tags$li(tags$strong("v1.0.0"), " - 初始测试版本发布")
              ),
              br(),
              
              div(
                style = "background-color: #f0f8ff; padding: 15px; border-left: 4px solid #3c8dbc; margin-top: 20px;",
                h4("关于本平台", style = "color: #3c8dbc; margin-top: 0;"),
                p("本平台是基于R Shiny开发的GO/KEGG富集分析工具，旨在为非模式植物研究提供全自动的数据分析技术支撑。", style = "margin-bottom: 10px;"),
                p(tags$strong("开发者："), "朱云涛", style = "margin-bottom: 5px;"),
                p(tags$strong("单位："), "北京林业大学园林学院", style = "margin-bottom: 5px;"),
                p(tags$strong("技术支持："), "yuntaozhu1997@gmail.com")
              )
            )
          )
        )
      ),
      
      # 结果可视化页面
      tabItem(tabName = "visualization",
        fluidRow(
          box(
            title = "可视化参数设置", status = "primary", solidHeader = TRUE, width = 4,
            
            conditionalPanel(
              condition = "!output.go_done && !output.kegg_done",
              div(
                h5("请先完成富集分析", style = "color: #d9534f;"),
                style = "text-align: center; padding: 20px;"
              )
            ),
            
            conditionalPanel(
              condition = "output.go_done || output.kegg_done",
              h5("选择数据类型"),
              radioButtons("plot_type", "选择要可视化的数据：",
                          choices = list("GO分析结果" = "go", "KEGG分析结果" = "kegg"),
                          selected = "go"),
              
              conditionalPanel(
                condition = "input.plot_type == 'go'",
                h5("GO Ontology"),
                radioButtons("go_ontology", "选择GO Ontology：",
                            choices = list(
                              "不分类" = "none",
                              "按照BP/MF/CC分类" = "by_ontology",
                              "只显示BP" = "BP",
                              "只显示MF" = "MF",
                              "只显示CC" = "CC"
                            ),
                            selected = "none")
              ),

              h5("标题与图例"),
              checkboxInput("show_plot_title", "显示图表标题", TRUE),
              textInput("plot_title_text", "图表标题内容：", value = ""),
              checkboxInput("show_color_legend", "显示显著性图例(-log10(p.adjust))", TRUE),
              textInput("color_legend_title", "显著性图例标题：", value = "-log10(p.adjust)"),
              checkboxInput("show_size_legend", "显示基因数量图例", TRUE),
              textInput("size_legend_title", "基因数量图例标题：", value = "基因数量"),

              h5("图表主题"),
              selectInput(
                "gg_theme", "选择主题：",
                choices = c("bw", "classic", "minimal", "gray", "light", "void"),
                selected = "bw"
              ),
              
              h5("左侧坐标轴标签"),
              radioButtons("y_label_mode", "选择标签显示：",
                          choices = list(
                            "通路ID号" = "id",
                            "通路名称" = "name",
                            "通路ID+名称" = "id_name"
                          ),
                          selected = "name"),
              
              h5("图表类型"),
              selectInput("chart_type", "选择图表类型：",
                         choices = list("点图(Dotplot)" = "dotplot", "柱状图(Barplot)" = "barplot"),
                         selected = "dotplot"),
              
              h5("筛选参数"),
              numericInput("plot_pval", "P值阈值：", value = 0.05, min = 0, max = 1, step = 0.01),
              numericInput("plot_qval", "Q值阈值：", value = 0.2, min = 0, max = 1, step = 0.01),
              numericInput("top_n", "显示前N个条目：", value = 20, min = 1, max = 100, step = 1),
              
              h5("图片设置"),
              fluidRow(
                column(6, numericInput("plot_width", "宽度(英寸)：", value = 12, min = 6, max = 20, step = 1)),
                column(6, numericInput("plot_height", "高度(英寸)：", value = 8, min = 4, max = 16, step = 1))
              ),
              
              h5("颜色设置"),
              fluidRow(
                column(6, colourInput("low_color", "低值颜色：", value = "#3F5EFB")),
                column(6, colourInput("high_color", "高值颜色：", value = "#DD1818"))
              ),
              
              h5("字体设置"),
              selectInput("font_family", "选择字体：",
                         choices = list("Arial" = "Arial", 
                                       "Times New Roman" = "Times New Roman",
                                       "宋体" = "SimSun"),
                         selected = "Arial"),
              
              h5("标题和标签设置"),
              checkboxInput("show_axis_titles", "显示坐标轴标题", value = TRUE),
              conditionalPanel(
                condition = "input.show_axis_titles",
                textInput("x_axis_title", "X轴标题：", value = "基因数量"),
                textInput("y_axis_title", "Y轴标题：", value = "条目")
              ),
              
              br(),
              actionButton("generate_plot", "生成图表", class = "btn-primary btn-lg", width = "100%")
            )
          ),
          
          box(
            title = "可视化结果", status = "primary", solidHeader = TRUE, width = 8,
            
            conditionalPanel(
              condition = "output.plot_generated",
              br(),
              plotOutput("enrichment_plot", width = "100%", height = "600px"),
              br(),
              fluidRow(
                column(4, downloadButton("download_pdf", "下载PDF", class = "btn-download btn-info")),
                column(4, downloadButton("download_png", "下载PNG", class = "btn-download btn-info")),
                column(4, downloadButton("download_svg", "下载SVG", class = "btn-download btn-info"))
              )
            ),
            
            conditionalPanel(
              condition = "!output.plot_generated",
              div(
                h4("请设置参数并生成图表", style = "color: #666;"),
                style = "text-align: center; padding: 50px;"
              )
            )
          )
        )
      )
    ),
    
    # 页脚信息
    tags$footer(
      style = "
        background-color: #2c3e50; 
        color: white; 
        text-align: center; 
        padding: 20px; 
        margin-top: 30px;
        border-top: 3px solid #3498db;
      ",
      div(
        style = "max-width: 1200px; margin: 0 auto;",
        h5("GO/KEGG富集分析平台", style = "margin-bottom: 10px; color: #ecf0f1;"),
        p("版本：1.3.2  | 日期：2026/3/27"),
        p("作者：朱云涛 | 北京林业大学园林学院")
      )
    )
  )
)

server <- function(input, output, session) {
  options(shiny.maxRequestSize = 100*1024^2)
  
  values <- reactiveValues(
    gene_ids = NULL,
    go_result = NULL,
    kegg_result = NULL,
    current_plot = NULL,
    duplicate_info = NULL
  )
  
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
    available_keytypes <- keytypes(orgdb)
    preferred_keytypes <- c("GID", "GENEID", "SYMBOL", "ENSEMBL", "ENTREZID")
    matched <- preferred_keytypes[preferred_keytypes %in% available_keytypes]
    if (length(matched) > 0) {
      return(matched[[1]])
    }
    available_keytypes[[1]]
  }

  annotation_cache <- reactiveValues(ids = list(), keytype = list())

  get_annotation_info <- function(db) {
    if (!is.null(annotation_cache$ids[[db]]) && !is.null(annotation_cache$keytype[[db]])) {
      return(list(
        ids = annotation_cache$ids[[db]],
        keytype = annotation_cache$keytype[[db]]
      ))
    }

    orgdb <- get_orgdb(db)
    selected_keytype <- resolve_go_keytype(orgdb)
    all_ids <- AnnotationDbi::keys(orgdb, keytype = selected_keytype)
    all_ids <- unique(all_ids[!is.na(all_ids) & all_ids != ""])

    annotation_cache$ids[[db]] <- all_ids
    annotation_cache$keytype[[db]] <- selected_keytype

    list(ids = all_ids, keytype = selected_keytype)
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
  
  # 数据导入
  observeEvent(input$confirm_input, {
    tryCatch({
      gene_list <- NULL
      
      if (input$input_method == "file") {
        req(input$gene_file)
        
        file_ext <- tools::file_ext(input$gene_file$datapath)
        
        if (file_ext %in% c("csv", "txt")) {
          df <- read_csv(input$gene_file$datapath, show_col_types = FALSE)
        } else if (file_ext == "tsv") {
          df <- read_tsv(input$gene_file$datapath, show_col_types = FALSE)
        } else if (file_ext %in% c("xls", "xlsx")) {
          df <- read_excel(input$gene_file$datapath)
        } else {
          df <- read.delim(input$gene_file$datapath, sep = "\t")
        }
        
        gene_list <- as.character(df[[1]])
        
      } else if (input$input_method == "text") {
        req(input$gene_text)
        gene_list <- trimws(strsplit(input$gene_text, "\n")[[1]])
        gene_list <- gene_list[gene_list != "" & !is.na(gene_list)]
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
      
      # 构建通知消息
      if (duplicate_count > 0) {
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
  outputOptions(output, 'data_loaded', suspendWhenHidden = FALSE)
  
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
    
    return(summary_text)
  })
  
  # GO分析状态
  output$go_running <- reactive({
    return(FALSE)
  })
  outputOptions(output, 'go_running', suspendWhenHidden = FALSE)
  
  output$go_done <- reactive({
    return(!is.null(values$go_result))
  })
  outputOptions(output, 'go_done', suspendWhenHidden = FALSE)
  
  # KEGG分析状态
  output$kegg_running <- reactive({
    return(FALSE)
  })
  outputOptions(output, 'kegg_running', suspendWhenHidden = FALSE)
  
  output$kegg_done <- reactive({
    return(!is.null(values$kegg_result))
  })
  outputOptions(output, 'kegg_done', suspendWhenHidden = FALSE)
  
  # 分析简报
  output$analysis_summary <- renderText({
    req(values$gene_ids)
    
    summary_text <- paste(
      "注释数据库：", map_species(input$species), "\n",
      "输入基因数量：", length(values$gene_ids), "\n"
    )
    
    if (!is.null(values$go_result)) {
      summary_text <- paste(summary_text, 
        "GO通路数：", nrow(values$go_result), "\n"
      )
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
      summary_text <- paste(summary_text,
        "BP数量：", bp_count, "\n",
        "CC数量：", cc_count, "\n",
        "MF数量：", mf_count, "\n"
      )
    }
    
    if (!is.null(values$kegg_result)) {
      summary_text <- paste(summary_text, 
        "KEGG富集通路数：", nrow(values$kegg_result), "\n"
      )
    }
    
    return(summary_text)
  })
  
  # GO富集分析
  observeEvent(input$run_go, {
    req(values$gene_ids)
    
    withProgress(message = "正在运行GO富集分析...", value = 0, {
      tryCatch({
        incProgress(0.3, detail = "准备分析...")
        
        orgdb <- get_orgdb(input$species)
        anno_info <- get_annotation_info(input$species)
        overlap_ids <- intersect(values$gene_ids, anno_info$ids)

        if (length(overlap_ids) == 0) {
          db_preview <- paste(head(anno_info$ids, 6), collapse = ", ")
          showNotification(
            paste0(
              "GO富集未运行：输入基因ID与所选数据库无重叠（keyType=", anno_info$keytype, "）。",
              "请核对ID格式。数据库示例ID：", db_preview
            ),
            type = "warning",
            duration = 10
          )
          values$go_result <- NULL
          return()
        }
        
        incProgress(0.6, detail = "运行GO富集...")
        
        go_result <- enrichGO(
          gene = overlap_ids,
          OrgDb = orgdb,
          keyType = anno_info$keytype,
          universe = anno_info$ids,
          ont = "ALL",
          pAdjustMethod = "BH",
          pvalueCutoff = 1,
          qvalueCutoff = 1
        )
        
        incProgress(0.9, detail = "处理结果...")
        
        if (is.null(go_result)) {
          showNotification("GO富集分析返回空结果", type = "warning", duration = 8)
          values$go_result <- NULL
        } else {
          # 使用tryCatch安全转换enrichResult对象
          go_df <- tryCatch({
            # 直接访问@result槽位避免转换问题
            temp_df <- data.frame(go_result@result, stringsAsFactors = FALSE, check.names = FALSE)
            rownames(temp_df) <- NULL
            
            # 标准化Ontology列名
            if ("ONTOLOGY" %in% colnames(temp_df) && !"Ontology" %in% colnames(temp_df)) {
              temp_df$Ontology <- temp_df$ONTOLOGY
            }
            
            temp_df
          }, error = function(e) {
            warning("GO结果转换出错: ", e$message)
            NULL
          })
          
          if (is.null(go_df) || nrow(go_df) == 0) {
            showNotification(
              paste0(
                "未发现任何GO富集结果。参与分析基因数：", length(overlap_ids),
                "（与数据库重叠后）。可能原因：可注释GO条目不足或富集信号较弱"
              ),
              type = "warning",
              duration = 8
            )
            values$go_result <- NULL
          } else {
            values$go_result <- go_df
            showNotification(paste("GO分析完成！发现", nrow(go_df), "个富集条目"), type = "message", duration = 3)
          }
        }
        
        incProgress(1, detail = "完成")
        
      }, error = function(e) {
        showNotification(paste("GO分析失败：", e$message), type = "error", duration = 5)
      })
    })
  })
  
  # KEGG富集分析
  observeEvent(input$run_kegg, {
    req(values$gene_ids)
    
    withProgress(message = "正在运行KEGG富集分析...", value = 0, {
      tryCatch({
        incProgress(0.3, detail = "加载物种数据库...")
        
        orgdb <- get_orgdb(input$species)
        
        incProgress(0.5, detail = "提取KEGG注释...")
        
        kegg_anno <- AnnotationDbi::select(orgdb,
                                          keys = keys(orgdb, keytype="GID"),
                                          columns = c("GID", "KEGG_pathway"),
                                          keytype = "GID")
        
        kegg_anno <- kegg_anno[!is.na(kegg_anno$KEGG_pathway), ]
        
        if (nrow(kegg_anno) == 0) {
          showNotification("该物种数据库中无KEGG通路注释信息", type = "error", duration = 5)
          return()
        }
        
        term2gene <- kegg_anno[, c("KEGG_pathway", "GID")]
        
        incProgress(0.7, detail = "运行KEGG富集...")
        
        kegg_result <- enricher(
          gene = values$gene_ids,
          TERM2GENE = term2gene,
          pAdjustMethod = "BH",
          pvalueCutoff = 1,
          qvalueCutoff = 1
        )
        
        incProgress(0.9, detail = "处理结果...")
        
        if (is.null(kegg_result) || nrow(as.data.frame(kegg_result)) == 0) {
          showNotification("未发现任何KEGG富集结果。可能原因：输入基因数量过少、基因ID格式不匹配或该数据库KEGG注释不足", type = "warning", duration = 8)
          values$kegg_result <- NULL
        } else {
          kegg_df <- as.data.frame(kegg_result)
          
          # 过滤掉NA的pathway ID,然后添加pathway名称
          if (!is.null(kegg_df$ID) && any(!is.na(kegg_df$ID))) {
            kegg_df$PathwayName <- pathway2name$Name[match(kegg_df$ID, pathway2name$Pathway)]
          } else {
            kegg_df$PathwayName <- NA
          }
          
          values$kegg_result <- kegg_df
          showNotification(paste("KEGG分析完成！发现", nrow(kegg_df), "个富集通路"), type = "message", duration = 3)
        }
        
        incProgress(1, detail = "完成")
        
      }, error = function(e) {
        showNotification(paste("KEGG分析失败：", e$message), type = "error", duration = 5)
      })
    })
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
  
  # KEGG结果摘要
  output$kegg_summary <- renderText({
    req(values$kegg_result)
    
    extra <- ""
    if (isTRUE(input$kegg_filter)) {
      df_filtered <- values$kegg_result %>% dplyr::filter(pvalue <= input$kegg_pval_filter, qvalue <= input$kegg_qval_filter)
      extra <- paste0(
        "\n筛选条件：P≤", input$kegg_pval_filter, ", Q≤", input$kegg_qval_filter,
        "\n在该条件下显著富集通路数：", nrow(df_filtered)
      )
    }
    cp_ver <- as.character(utils::packageVersion("clusterProfiler"))
    paste(
      "KEGG富集分析摘要\n",
      "富集通路数量：", nrow(values$kegg_result), "\n",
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
        filter(pvalue <= input$go_pval_filter, qvalue <= input$go_qval_filter)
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
    
    df <- values$kegg_result
    
    # 应用筛选条件
    if (input$kegg_filter) {
      df <- df %>%
        filter(pvalue <= input$kegg_pval_filter, qvalue <= input$kegg_qval_filter)
    }
    
    if (nrow(df) > 0) {
      df$pvalue <- formatC(df$pvalue, format = "e", digits = 3)
      df$p.adjust <- formatC(df$p.adjust, format = "e", digits = 3)
      df$qvalue <- formatC(df$qvalue, format = "e", digits = 3)
    }
    
    DT::datatable(df, options = list(scrollX = TRUE, pageLength = 15))
  })
  
  # 下载GO结果
  output$download_go <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      paste("GO_enrichment_", timestamp, ".csv", sep = "")
    },
    content = function(file) {
      write_csv(values$go_result, file)
    }
  )
  
  # 下载KEGG结果
  output$download_kegg <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      paste("KEGG_enrichment_", timestamp, ".csv", sep = "")
    },
    content = function(file) {
      write_csv(values$kegg_result, file)
    }
  )
  
  # 生成图表
  observeEvent(input$generate_plot, {
    tryCatch({
      plot_data <- NULL
      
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
        plot_data <- values$kegg_result
      }
      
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
      if (input$plot_type == "go" && input$go_ontology == "by_ontology") {
        plot_data <- plot_data %>%
          dplyr::group_by(Ontology) %>%
          dplyr::arrange(p.adjust, .by_group = TRUE) %>%
          dplyr::slice_head(n = input$top_n) %>%
          dplyr::ungroup()
      } else {
        plot_data <- plot_data %>% dplyr::arrange(p.adjust) %>% dplyr::slice_head(n = input$top_n)
      }
      
      if (nrow(plot_data) == 0) {
        showNotification("在当前阈值下没有数据可绘制", type = "warning", duration = 5)
        return()
      }

      plot_data <- dplyr::select(plot_data, -dplyr::any_of(c(".plot_p", ".plot_q")))
      
      # 创建图表
      default_title <- if (input$plot_type == "go") {
        if (input$go_ontology == "none") "GO富集分析" else if (input$go_ontology == "by_ontology") "GO富集分析 - BP/MF/CC分类" else paste("GO富集分析 -", input$go_ontology)
      } else {
        "KEGG富集分析"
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
  size_legend_title <- if (!is.null(input$size_legend_title) && input$size_legend_title != "") input$size_legend_title else "基因数量"
      
      # 生成左侧标签列
      if (input$plot_type == "go") {
        id_vec <- plot_data$ID
        name_vec <- if (!is.null(plot_data$Description)) plot_data$Description else if (!is.null(plot_data$GO_Description)) plot_data$GO_Description else plot_data$ID
      } else {
        id_vec <- plot_data$ID
        if (!is.null(plot_data$PathwayName)) {
          name_vec <- ifelse(is.na(plot_data$PathwayName) | plot_data$PathwayName == "", plot_data$Description, plot_data$PathwayName)
        } else {
          name_vec <- plot_data$Description
        }
      }
      label_vec <- switch(input$y_label_mode,
                          "id" = id_vec,
                          "name" = name_vec,
                          "id_name" = paste0(id_vec, " [", name_vec, "]"),
                          name_vec)
      plot_data$Label <- label_vec

      if (input$chart_type == "dotplot") {
        p <- ggplot(plot_data, aes(x = Count, y = reorder(Label, Count))) +
          geom_point(aes(size = Count, color = -log10(p.adjust))) +
          scale_color_gradient(low = input$low_color, high = input$high_color) +
          scale_y_discrete(labels = function(x) str_wrap(x, width = 50)) +
          labs(
            title = plot_title,
            x = x_title,
            y = y_title,
            color = color_legend_title,
            size = size_legend_title
          ) +
          theme_bw(base_family = input$font_family, base_size = 12) +
          theme(axis.text.y = element_text(face = "bold"))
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
          geom_bar(stat = "identity") +
          scale_fill_gradient(low = input$low_color, high = input$high_color) +
          scale_y_discrete(labels = function(x) str_wrap(x, width = 50)) +
          labs(
            title = plot_title,
            x = x_title,
            y = y_title,
            fill = color_legend_title
          ) +
          theme_classic(base_family = input$font_family, base_size = 12) +
          theme(axis.text.y = element_text(face = "bold"))
        if (!isTRUE(input$show_color_legend)) {
          p <- p + guides(fill = "none")
        }
        if (input$plot_type == "go" && input$go_ontology == "by_ontology") {
          p <- p + facet_wrap(~Ontology, scales = "free_y")
        }
      }

      # 主题切换
      p <- p + switch(input$gg_theme,
        "bw" = theme_bw(base_family = input$font_family, base_size = 12),
        "classic" = theme_classic(base_family = input$font_family, base_size = 12),
        "minimal" = theme_minimal(base_family = input$font_family, base_size = 12),
        "gray" = theme_gray(base_family = input$font_family, base_size = 12),
        "light" = theme_light(base_family = input$font_family, base_size = 12),
        "void" = theme_void(base_family = input$font_family, base_size = 12),
        theme_bw(base_family = input$font_family, base_size = 12)
      )
      
      values$current_plot <- p
      showNotification("图表生成成功！", type = "message", duration = 3)
      
    }, error = function(e) {
      showNotification(paste("图表生成失败：", e$message), type = "error", duration = 5)
    })
  })
  
  # 图表生成状态
  output$plot_generated <- reactive({
    return(!is.null(values$current_plot))
  })
  outputOptions(output, 'plot_generated', suspendWhenHidden = FALSE)
  
  # 显示图表
  output$enrichment_plot <- renderPlot({
    req(values$current_plot)
    values$current_plot
  }, width = function() input$plot_width * 72, height = function() input$plot_height * 72)
  
  # 下载图表 - PDF
  output$download_pdf <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      plot_name <- ifelse(input$plot_type == "go", "GO", "KEGG")
      chart_name <- ifelse(input$chart_type == "dotplot", "dotplot", "barplot")
      paste(plot_name, "_", chart_name, "_", timestamp, ".pdf", sep = "")
    },
    content = function(file) {
      req(values$current_plot)
      ggplot2::ggsave(file, plot = values$current_plot,
             width = input$plot_width, height = input$plot_height, dpi = 600, device = grDevices::pdf)
    }
  )
  # 下载图表 - PNG
  output$download_png <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      plot_name <- ifelse(input$plot_type == "go", "GO", "KEGG")
      chart_name <- ifelse(input$chart_type == "dotplot", "dotplot", "barplot")
      paste(plot_name, "_", chart_name, "_", timestamp, ".png", sep = "")
    },
    content = function(file) {
      req(values$current_plot)
      ggplot2::ggsave(file, plot = values$current_plot,
             width = input$plot_width, height = input$plot_height, dpi = 600, device = "png")
    }
  )
  # 下载图表 - SVG
  output$download_svg <- downloadHandler(
    filename = function() {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      plot_name <- ifelse(input$plot_type == "go", "GO", "KEGG")
      chart_name <- ifelse(input$chart_type == "dotplot", "dotplot", "barplot")
      paste(plot_name, "_", chart_name, "_", timestamp, ".svg", sep = "")
    },
    content = function(file) {
      req(values$current_plot)
      ggplot2::ggsave(file, plot = values$current_plot,
             width = input$plot_width, height = input$plot_height, dpi = 600, device = grDevices::svg)
    }
  )
}

# 运行应用
shinyApp(ui = ui, server = server)
