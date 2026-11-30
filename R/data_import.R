
# ============================================================
# Circos Studio
# 智能数据导入模块
# 功能：CSV / XLSX / XLS 文件读取与数据类型识别
# ============================================================

# 1. 读取用户上传的数据
read_source_file <- function(file_path, file_name = NULL) {
  
  if (is.null(file_name)) {
    file_name <- basename(file_path)
  }
  
  ext <- tolower(tools::file_ext(file_name))
  
  if (ext == "csv") {
    
    df <- read.csv(
      file_path,
      check.names = FALSE,
      stringsAsFactors = FALSE,
      fileEncoding = "UTF-8-BOM"
    )
    
  } else if (ext %in% c("xlsx", "xls")) {
    
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("缺少 readxl 包，请先运行 install.packages('readxl')")
    }
    
    df <- as.data.frame(
      readxl::read_excel(file_path)
    )
    
  } else {
    stop("暂不支持该文件格式，请上传 CSV、XLSX 或 XLS 文件。")
  }
  
  if (nrow(df) == 0 || ncol(df) < 2) {
    stop("数据为空或列数不足，无法识别。")
  }
  
  df
}


# 2. 自动识别数据类型
detect_data_type <- function(df) {
  
  column_names <- tolower(trimws(names(df)))
  
  # 识别常见关系表字段
  source_alias <- c("source", "from", "来源节点", "来源")
  target_alias <- c("target", "to", "目标节点", "目标")
  value_alias  <- c("value", "weight", "count", "value", "权重", "数值")
  
  has_source <- any(column_names %in% source_alias)
  has_target <- any(column_names %in% target_alias)
  has_value  <- any(column_names %in% value_alias)
  
  if (has_source && has_target && has_value) {
    return("relationship")
  }
  
  # 判断是否为矩阵：
  # 第一列为实体名称，其余列应当是数值列
  if (ncol(df) >= 2) {
    
    numeric_columns <- vapply(
      df[-1],
      function(x) {
        converted <- suppressWarnings(
          as.numeric(as.character(x))
        )
        
        all(is.na(x) | trimws(as.character(x)) == "" |
              !is.na(converted))
      },
      logical(1)
    )
    
    if (all(numeric_columns)) {
      return("matrix")
    }
  }
  
  "unknown"
}


# 3. 矩阵转换成长格式关系表
matrix_to_relationship <- function(df) {
  
  if (ncol(df) < 2) {
    stop("矩阵至少需要一列名称和一列数值。")
  }
  
  entity_column <- names(df)[1]
  
  sample_columns <- names(df)[-1]
  
  result <- do.call(
    rbind,
    lapply(sample_columns, function(sample_name) {
      
      values <- suppressWarnings(
        as.numeric(as.character(df[[sample_name]]))
      )
      
      data.frame(
        Source = sample_name,
        Target = as.character(df[[entity_column]]),
        Value = values,
        stringsAsFactors = FALSE
      )
    })
  )
  
  # 清理无效数据
  result <- result[
    !is.na(result$Source) &
      trimws(result$Source) != "" &
      !is.na(result$Target) &
      trimws(result$Target) != "" &
      is.finite(result$Value) &
      result$Value > 0,
  ]
  
  rownames(result) <- NULL
  
  if (nrow(result) == 0) {
    stop("矩阵转换后没有有效的正数关系记录。")
  }
  
  result
}


# 4. 统一转换入口
process_uploaded_data <- function(df, data_type = "auto") {
  
  if (data_type == "auto") {
    data_type <- detect_data_type(df)
  }
  
  if (data_type == "relationship") {
    
    names(df) <- trimws(names(df))
    
    column_names <- tolower(names(df))
    
    source_col <- which(
      column_names %in% c("source", "from", "来源节点", "来源")
    )[1]
    
    target_col <- which(
      column_names %in% c("target", "to", "目标节点", "目标")
    )[1]
    
    value_col <- which(
      column_names %in% c("value", "weight", "count", "权重", "数值")
    )[1]
    
    if (any(is.na(c(source_col, target_col, value_col)))) {
      stop("关系表缺少 Source、Target 或 Value 字段。")
    }
    
    result <- data.frame(
      Source = as.character(df[[source_col]]),
      Target = as.character(df[[target_col]]),
      Value = suppressWarnings(
        as.numeric(as.character(df[[value_col]]))
      ),
      stringsAsFactors = FALSE
    )
    
  } else if (data_type == "matrix") {
    
    result <- matrix_to_relationship(df)
    
  } else {
    
    stop("无法自动识别数据格式，请检查表头或选择正确的数据类型。")
  }
  
  result <- result[
    !is.na(result$Source) &
      trimws(result$Source) != "" &
      !is.na(result$Target) &
      trimws(result$Target) != "" &
      is.finite(result$Value) &
      result$Value > 0,
  ]
  
  # 合并重复的 Source-Target 关系
  result <- aggregate(
    Value ~ Source + Target,
    data = result,
    FUN = sum
  )
  
  rownames(result) <- NULL
  
  if (nrow(result) == 0) {
    stop("没有可用于绘图的有效关系数据。")
  }
  
  result
}
