
# Circos Studio

Interactive Bioinformatics Visualization Platform

## 1. 项目简介

Circos Studio 是一个基于 R 和 Shiny 开发的交互式生物信息学可视化平台，主要用于展示不同生物学实体之间的关联关系。

用户可以上传 CSV 或 Excel 数据，系统对数据进行识别、转换和清洗，并通过 Circos 弦图展示实体之间的连接关系及其权重。

本软件面向生物信息学数据分析、科研数据展示及研究生课程实践等场景。

## 2. 主要功能

### 2.1 数据导入
- 支持 CSV 和 Excel 文件导入。
- 自动识别关系数据和矩阵数据。
- 对上传的数据进行格式转换。

### 2.2 数据处理
- 检查缺失节点和无效记录。
- 识别非正数权重。
- 合并重复关系记录。
- 生成数据质量报告。

### 2.3 关系可视化
支持三种研究场景：
- 样本—物种关系
- 基因—通路关系
- 样本—通路关系

通过 Circos 弦图展示节点之间的关联情况，连线宽度反映关系权重。

### 2.4 图形交互
- 通过下方关系明细表选择具体关系。
- 在弦图中突出显示所选关系。
- 支持取消选择并恢复完整图形。
- 支持调整最小连接权重。
- 支持切换八种配色方案。
- 支持显示或隐藏节点标签。

### 2.5 结果导出
- 导出 PNG 格式图形。
- 导出清洗后的 CSV 数据。

## 3. 项目结构

```text
Circos-Studio/
│
├── R/
│   ├── data_import.R
│   ├── data_transform.R
│   ├── data_clean.R
│   └── circos_plot.R
│
├── docs/
│   ├── Circos-Studio-功能测试报告.docx
│   ├── Circos-Studio-用户操作手册.docx
│   ├── Circos-Studio-算法原理说明.docx
│   └── Circos-Studio-软件设计与实现说明书.docx
│
├── app.R
├── README.md
├── manifest.json
├── gene_pathway.csv
└── sample_species.csv
```

## 4. 软件运行

### 4.1 环境要求

- R
- RStudio
- Shiny
- circlize
- DT

Excel 文件导入还需要安装数据导入模块所使用的 Excel 读取依赖。

### 4.2 运行步骤

1. 下载或克隆本项目。
2. 使用 RStudio 打开项目。
3. 检查并安装所需 R 包。
4. 在项目根目录运行：

```r
shiny::runApp()
```

5. 浏览器打开应用界面。

## 5. 数据格式

关系数据采用三列结构：

| Source | Target | Value |
|---|---|---:|
| Gene_A | Pathway_1 | 10 |
| Gene_B | Pathway_2 | 20 |

其中：

- Source：关系来源节点。
- Target：关系目标节点。
- Value：两个节点之间的连接权重。

矩阵数据由系统的数据导入模块进行识别和转换。

## 6. 项目文档

详细资料请查看 `docs/` 文件夹：

- 功能测试报告
- 用户操作手册
- 算法原理说明
- 软件设计与实现说明书

## 7. 项目说明

Circos Studio 是一个用于生物信息学关系数据整理与可视化的科研辅助工具。

可视化结果用于辅助观察节点之间的关联结构，具体生物学意义仍需结合原始实验数据和研究背景进行解释。
