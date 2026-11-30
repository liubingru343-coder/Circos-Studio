
# ============================================================
# Circos Studio
# 数据清洗与质量检查模块
# ============================================================


# 1. 数据质量检查
check_data_quality <- function(df) {
  
  required_cols <- c("Source", "Target", "Value")
  
  if (!all(required_cols %in% names(df))) {
    stop("数据必须包含 Source、Target、Value 三列。")
  }
  
  source <- trimws(as.character(df$Source))
  target <- trimws(as.character(df$Target))
  value <- suppressWarnings(
    as.numeric(as.character(df$Value))
  )
  
  list(
    total_rows = nrow(df),
    missing_source = sum(is.na(source) | source == ""),
    missing_target = sum(is.na(target) | target == ""),
    invalid_value = sum(is.na(value) | !is.finite(value)),
    nonpositive_value = sum(
      !is.na(value) & is.finite(value) & value <= 0
    ),
    duplicate_relations = sum(
      duplicated(data.frame(Source = source, Target = target))
    )
  )
}


# 2. 数据清洗
clean_relationship_data <- function(df) {
  
  required_cols <- c("Source", "Target", "Value")
  
  if (!all(required_cols %in% names(df))) {
    stop("数据必须包含 Source、Target、Value 三列。")
  }
  
  # 统一字段类型
  result <- data.frame(
    Source = trimws(as.character(df$Source)),
    Target = trimws(as.character(df$Target)),
    Value = suppressWarnings(
      as.numeric(as.character(df$Value))
    ),
    stringsAsFactors = FALSE
  )
  
  # 记录清洗前数量
  original_rows <- nrow(result)
  
  # 检查缺失节点
  missing_node <- (
    is.na(result$Source) |
      result$Source == "" |
      is.na(result$Target) |
      result$Target == ""
  )
  
  # 检查无效权重
  invalid_weight <- (
    is.na(result$Value) |
      !is.finite(result$Value)
  )
  
  # 检查非正数权重
  nonpositive_weight <- (
    !is.na(result$Value) &
      is.finite(result$Value) &
      result$Value <= 0
  )
  
  # 统计各类问题
  report <- list(
    original_rows = original_rows,
    missing_node = sum(missing_node),
    invalid_weight = sum(invalid_weight),
    nonpositive_weight = sum(nonpositive_weight)
  )
  
  # 删除无效记录
  valid <- result[
    !missing_node &
      !invalid_weight &
      !nonpositive_weight,
  ]
  
  # 合并重复关系
  before_merge <- nrow(valid)
  
  if (before_merge > 0) {
    
    merged <- aggregate(
      Value ~ Source + Target,
      data = valid,
      FUN = sum
    )
    
  } else {
    
    merged <- data.frame(
      Source = character(),
      Target = character(),
      Value = numeric()
    )
  }
  
  report$duplicate_rows_merged <-
    before_merge - nrow(merged)
  
  report$removed_rows <-
    original_rows - before_merge
  
  report$final_rows <- nrow(merged)
  
  report$total_weight <- sum(merged$Value)
  
  report$cleaning_rate <- if (original_rows > 0) {
    round(
      report$removed_rows / original_rows * 100,
      2
    )
  } else {
    0
  }
  
  rownames(merged) <- NULL
  
  if (nrow(merged) == 0) {
    warning("清洗后没有有效关系数据。")
  }
  
  list(
    data = merged,
    report = report
  )
}


# 3. 生成数据质量报告
generate_quality_report <- function(clean_result) {
  
  report <- clean_result$report
  
  data.frame(
    检查项目 = c(
      "原始数据行数",
      "缺失节点记录",
      "无效权重记录",
      "非正数权重记录",
      "合并重复记录数",
      "清洗后有效关系数",
      "最终权重总和",
      "数据清理率（%）"
    ),
    
    检查结果 = c(
      report$original_rows,
      report$missing_node,
      report$invalid_weight,
      report$nonpositive_weight,
      report$duplicate_rows_merged,
      report$final_rows,
      report$total_weight,
      report$cleaning_rate
    ),
    
    stringsAsFactors = FALSE
  )
}
