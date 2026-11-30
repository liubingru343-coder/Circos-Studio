# ============================================================
# Circos Studio - Shiny 主程序
# ============================================================

library(shiny)
library(DT)
library(circlize)

source("R/data_import.R")
source("R/data_transform.R")
source("R/data_clean.R")
source("R/circos_plot.R")

mode_titles <- c(
  "样本—物种" = "样本—物种关系弦图",
  "基因—通路" = "基因—通路关系弦图",
  "样本—通路" = "样本—通路关系弦图"
)

ui <- fluidPage(
  tags$head(
    tags$title("Circos Studio"),
    tags$style(HTML("
      body { background:#F3F6FA; font-family:'Microsoft YaHei',sans-serif; }
      .main-header { background:#15365B; color:white; padding:22px 28px;
        border-radius:10px; margin-bottom:20px; }
      .main-header h1 { font-weight:700; margin-top:0; }
      .panel-card,.stat-box { background:white; border:1px solid #DCE5EF;
        border-radius:10px; padding:18px; margin-bottom:16px; }
      .stat-number { font-size:25px; font-weight:700; color:#285B91; }
      .section-title { font-size:18px; font-weight:700; color:#15365B;
        margin-bottom:14px; }
      .btn-primary { background:#347DB7; border-color:#347DB7; }
      .hint { color:#68788A; font-size:12px; }
    "))
  ),
  
  div(class="main-header",
      h1("Circos Studio"),
      p("交互式生物信息学环形关系可视化系统")),
  
  sidebarLayout(
    sidebarPanel(width=3,
                 div(class="panel-card",
                     h4("① 数据导入"),
                     fileInput("upload", "上传 CSV / Excel 文件",
                               accept=c(".csv",".xlsx",".xls")),
                     uiOutput("data_type_info"),
                     hr(),
                     
                     h4("② 关系模式"),
                     selectInput("relationship_mode", "选择关系类型",
                                 choices=c("样本—物种","基因—通路","样本—通路"),
                                 selected="样本—物种"),
                     
                     hr(),
                     h4("③ 图形设置"),
                     selectInput("palette", "配色方案",
                                 choices=c(
                                   "科研蓝"="scientific_blue",
                                   "海洋蓝绿"="ocean",
                                   "酒红暖色"="warm",
                                   "紫色系"="purple",
                                   "自然绿"="green",
                                   "橙色系"="orange",
                                   "Nature 多色"="nature",
                                   "黑白灰"="grayscale"
                                 ),
                                 selected="scientific_blue"),
                     
                     sliderInput("min_weight", "最小连接权重",
                                 min=0, max=100, value=0, step=1),
                     sliderInput("transparency", "连线透明度",
                                 min=0, max=1, value=0.35, step=0.05),
                     checkboxInput("show_labels", "显示节点标签", TRUE),
                     textInput("plot_title", "图表标题",
                               value="样本—物种关系弦图"),
                     actionButton("clear_selection", "取消明细选择",
                                  class="btn-primary"),
                     
                     hr(),
                     h4("④ 图形导出"),
                     downloadButton("download_png", "导出 PNG"),
                     br(), br(),
                     downloadButton("download_csv", "导出清洗后 CSV")
                 )
    ),
    
    mainPanel(width=9,
              fluidRow(
                column(4, div(class="stat-box", h5("有效关系数"),
                              div(class="stat-number", textOutput("relation_count")))),
                column(4, div(class="stat-box", h5("节点总数"),
                              div(class="stat-number", textOutput("node_count")))),
                column(4, div(class="stat-box", h5("权重总和"),
                              div(class="stat-number", textOutput("weight_sum"))))
              ),
              
              div(class="panel-card",
                  div(class="section-title", "关系弦图"),
                  p(class="hint", "请在下方“数据预览与关系明细”表格中选择一条关系，弦图将突出显示对应连线。"),
                  plotOutput("circos_plot", height="650px")
              ),
              
              uiOutput("selection_info"),
              
              div(class="panel-card",
                  div(class="section-title", "数据预览与关系明细"),
                  DTOutput("data_table")
              ),
              
              div(class="panel-card",
                  div(class="section-title", "数据质量报告"),
                  DTOutput("quality_table")
              )
    )
  )
)

server <- function(input, output, session) {
  
  data_state <- reactiveVal(NULL)
  quality_state <- reactiveVal(NULL)
  detected_state <- reactiveVal(NULL)
  selected_relation <- reactiveVal(NULL)
  
  observeEvent(input$upload, {
    req(input$upload)
    
    tryCatch({
      raw_data <- read_source_file(
        input$upload$datapath,
        input$upload$name
      )
      
      detected_type <- detect_data_type(raw_data)
      if (detected_type == "unknown") {
        stop("无法识别数据格式，请检查文件内容。")
      }
      
      converted_data <- process_uploaded_data(
        raw_data,
        data_type=detected_type
      )
      
      cleaned <- clean_relationship_data(converted_data)
      if (nrow(cleaned$data)==0) {
        stop("清洗后没有可用于绘图的数据。")
      }
      
      data_state(cleaned$data)
      quality_state(generate_quality_report(cleaned))
      detected_state(detected_type)
      selected_relation(NULL)
      
      max_value <- max(cleaned$data$Value, na.rm=TRUE)
      updateSliderInput(
        session, "min_weight",
        min=0, max=max(1, ceiling(max_value)),
        value=0, step=max(0.01, max_value/100)
      )
      
      updateTextInput(
        session, "plot_title",
        value=unname(mode_titles[[input$relationship_mode]])
      )
      
      showNotification(
        paste0(
          "上传成功，识别为",
          if (detected_type=="matrix") "矩阵数据" else "关系数据",
          "；清洗后 ", nrow(cleaned$data), " 条关系。"
        ),
        type="message"
      )
      
    }, error=function(e) {
      data_state(NULL)
      quality_state(NULL)
      detected_state(NULL)
      selected_relation(NULL)
      showNotification(
        paste("数据处理失败：", conditionMessage(e)),
        type="error", duration=8
      )
    })
  })
  
  observeEvent(input$relationship_mode, {
    updateTextInput(
      session, "plot_title",
      value=unname(mode_titles[[input$relationship_mode]])
    )
  })
  
  output$data_type_info <- renderUI({
    req(data_state(), detected_state())
    div(
      class="alert alert-success",
      paste0(
        "识别成功：",
        if (detected_state()=="matrix") "矩阵数据" else "关系数据",
        "；有效关系：", nrow(data_state()), " 条"
      )
    )
  })
  
  filtered_data <- reactive({
    req(data_state())
    d <- data_state()
    d[d$Value >= input$min_weight, , drop=FALSE]
  })
  
  # 权重筛选变化后清除旧选择，避免行号错位。
  observeEvent(input$min_weight, {
    selected_relation(NULL)
  }, ignoreInit=TRUE)
  
  observeEvent(input$clear_selection, {
    selected_relation(NULL)
    if (!is.null(input$data_table_rows_selected)) {
      selectRows(proxy, NULL)
    }
  })
  
  # 表格选中行 -> 对应弦带高亮
  observeEvent(input$data_table_rows_selected, {
    rows <- input$data_table_rows_selected
    if (length(rows)==1) {
      selected_relation(as.integer(rows[[1]]))
    } else {
      selected_relation(NULL)
    }
  }, ignoreNULL=FALSE)
  
  output$selection_info <- renderUI({
    idx <- selected_relation()
    d <- filtered_data()
    if (is.null(idx) || length(idx)!=1 || idx<1 || idx>nrow(d)) {
      return(NULL)
    }
    r <- d[idx, , drop=FALSE]
    div(
      class="alert alert-info",
      paste0(
        "当前选择：", r$Source, " → ", r$Target,
        "；连接权重：", r$Value
      )
    )
  })
  
  output$relation_count <- renderText(nrow(filtered_data()))
  
  output$node_count <- renderText({
    d <- filtered_data()
    length(unique(c(d$Source, d$Target)))
  })
  
  output$weight_sum <- renderText(sum(filtered_data()$Value))
  
  output$circos_plot <- renderPlot({
    d <- filtered_data()
    
    validate(
      need(nrow(d)>0, "没有符合当前权重条件的数据。"),
      need(length(unique(c(d$Source,d$Target)))>=2,
           "至少需要两个不同节点才能绘图。")
    )
    
    idx <- selected_relation()
    if (is.null(idx) || length(idx)!=1 || idx<1 || idx>nrow(d)) {
      idx <- NULL
    }
    
    draw_circos_plot(
      df=d,
      title=input$plot_title,
      palette=input$palette,
      transparency=input$transparency,
      min_weight=0,
      highlight_relation=idx,
      show_labels=input$show_labels
    )
  }, res=120)
  
  output$data_table <- renderDT({
    req(data_state())
    datatable(
      filtered_data(),
      selection=list(mode="single", target="row"),
      options=list(pageLength=10, scrollX=TRUE, searching=TRUE),
      rownames=FALSE
    )
  })
  
  proxy <- dataTableProxy("data_table")
  
  output$quality_table <- renderDT({
    req(quality_state())
    datatable(
      quality_state(),
      options=list(paging=FALSE, searching=FALSE, dom="t"),
      rownames=FALSE
    )
  })
  
  output$download_csv <- downloadHandler(
    filename=function() {
      paste0("Circos-Studio-cleaned-", Sys.Date(), ".csv")
    },
    content=function(file) {
      req(data_state())
      write.csv(
        data_state(), file,
        row.names=FALSE,
        fileEncoding="UTF-8"
      )
    }
  )
  
  output$download_png <- downloadHandler(
    filename=function() {
      paste0("Circos-Studio-", Sys.Date(), ".png")
    },
    content=function(file) {
      d <- filtered_data()
      idx <- selected_relation()
      if (is.null(idx) || length(idx)!=1 || idx<1 || idx>nrow(d)) {
        idx <- NULL
      }
      
      png(file, width=2400, height=2400, res=300)
      tryCatch({
        draw_circos_plot(
          df=d,
          title=input$plot_title,
          palette=input$palette,
          transparency=input$transparency,
          min_weight=0,
          highlight_relation=idx,
          show_labels=input$show_labels
        )
      }, finally={
        circlize::circos.clear()
        dev.off()
      })
    }
  )
}

shinyApp(ui=ui, server=server)
