
# ============================================================
# Circos Studio
# 数据转换与预览模块
# ============================================================


# 1. 根据用户选择的方向转换矩阵
transform_matrix_flexible <- function(
    df,
    orientation = "entities_in_rows",
    entity_col = 1
) {
  
  if (ncol(df) < 2 || nrow(df) < 1) {
    stop("数据矩阵的行数或列数不足。")
  }
  
  if (length(entity_col) != 1 ||
      is.na(entity_col) ||
      entity_col < 1 ||
      entity_col > ncol(df)) {
    stop("实体名称列选择无效。")
  }
  
  entity_names <- as.character(df[[entity_col]])
  
  if (orientation == "entities_in_rows") {
    
    sample_columns <- setdiff(
      seq_len(ncol(df)),
      entity_col
    )
    
    if (length(sample_columns) == 0) {
      stop("没有可用的样本数据列。")
    }
    
    result <- do.call(
      rbind,
      lapply(sample_columns, function(i) {
        
        data.frame(
          Source = names(df)[i],
          Target = entity_names,
          Value = suppressWarnings(
            as.numeric(as.character(df[[i]]))
          ),
          stringsAsFactors = FALSE
        )
      })
    )
    
  } else if (orientation == "entities_in_columns") {
    
    sample_rows <- setdiff(
      seq_len(nrow(df)),
      entity_col
    )
    
    if (length(sample_rows) == 0) {
      stop("没有可用的样本数据行。")
    }
    
    result <- do.call(
      rbind,
      lapply(sample_rows, function(i) {
        
        values <- suppressWarnings(
          as.numeric(as.character(unlist(df[i, ])))
        )
        
        data.frame(
          Source = as.character(df[[entity_col]][i]),
          Target = names(df),
          Value = values,
          stringsAsFactors = FALSE
        )
      })
    )
    
  } else {
    stop("未知的数据排列方向。")
  }
  
  result <- result[
    !is.na(result$Source) &
      trimws(result$Source) != "" &
      !is.na(result$Target) &
      trimws(result$Target) != "" &
      is.finite(result$Value) &
      result$Value > 0,
  ]
  
  if (nrow(result) == 0) {
    stop("转换后没有有效数据。")
  }
  
  result <- aggregate(
    Value ~ Source + Target,
    data = result,
    FUN = sum
  )
  
  rownames(result) <- NULL
  
  result
}


# 2. 生成数据预览
get_data_preview <- function(df, n = 10) {
  
  if (is.null(df) || nrow(df) == 0) {
    stop("没有可供预览的数据。")
  }
  
  head(df, n)
}


# 3. 生成转换结果统计
get_data_summary <- function(df) {
  
  if (!all(c("Source", "Target", "Value") %in% names(df))) {
    stop("数据缺少必要字段。")
  }
  
  list(
    total_relations = nrow(df),
    source_count = length(unique(df$Source)),
    target_count = length(unique(df$Target)),
    total_weight = sum(df$Value),
    max_weight = max(df$Value),
    min_weight = min(df$Value)
  )
}


# 4. 自动判断数据结构并生成转换结果
auto_transform_data <- function(
    df,
    orientation = "entities_in_rows"
) {
  
  data_type <- detect_data_type(df)
  
  if (data_type == "relationship") {
    
    result <- process_uploaded_data(
      df,
      data_type = "relationship"
    )
    
  } else if (data_type == "matrix") {
    
    result <- transform_matrix_flexible(
      df,
      orientation = orientation
    )
    
  } else {
    
    stop("无法识别数据格式，请检查数据结构。")
  }
  
  list(
    data_type = data_type,
    result = result,
    preview = get_data_preview(result),
    summary = get_data_summary(result)
  )
}
