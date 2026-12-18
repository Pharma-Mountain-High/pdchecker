# pdchecker

[Lifecycle: experimental](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[Apache License 2.0](https://www.apache.org/licenses/LICENSE-2.0)

**pdchecker** (Protocol Deviation Checker) 是一个用于临床试验方案偏离自动检测的 R 包。目前包括数据读取、访视缺失/超窗、检查项缺失/超窗、知情同意检查等功能，并支持将结果导出为 Excel 报告。

## 安装

**方式一：从 GitHub 安装**

```r
# install.packages("devtools")
devtools::install_github("Pharma-Mountain-High/pdchecker", build_vignettes = TRUE, upgrade = "never")
```

**方式二：下载压缩包本地安装**

从以下任一页面下载 `.tar.gz` 源码包：

- GitHub：[Releases](https://github.com/Pharma-Mountain-High/pdchecker/releases)
- GitLab：[Releases](https://gitlab.qilu-pharma.com/mountain-high/hengshan/-/releases)

然后本地安装：

```r
install.packages("pdchecker_1.0.0.tar.gz", repos = NULL, type = "source")
```

> **注意**：通过方式一安装时需要加 `build_vignettes = TRUE` 参数，否则用户手册不会被构建，`vignette("guide")` 将无法使用。`upgrade = "never"` 表示不自动更新已安装的依赖包，避免安装过程中弹出更新提示；如需同时更新依赖可去掉此参数。

## 用户手册

安装包后可查阅完整的用户手册，其中包含每个函数的详细参数说明、返回值描述和使用示例：

```r
vignette("guide", package = "pdchecker")
```

也可以在浏览器中浏览：

```r
browseVignettes("pdchecker")
```

## 快速开始

```r
library(pdchecker)

# 1. 读取临床数据（推荐使用 read_raw_data_with_formats）
data <- read_raw_data_with_formats(
  data_dir     = "path/to/sas/datasets",
  catalog_file = "path/to/formats.sas7bcat"
)

# 2. 读取配置文件
visitcode  <- read_visitcode_file("path/to/visit_schedule.xlsx")
testconfig <- read_testconfig_file("path/to/test_config.xlsx")
testwp     <- read_testconfig_file("path/to/test_wp.xlsx")

# 3. 统一设置数据集和变量名（一次配置，后续函数自动使用）
set_pdchecker_options(
  sv_visit_var    = "VISIT",
  ex_datasets     = c("EX"),
  ex_date_var     = "EXSTDAT",
  ic_dataset      = "IC",
  ic_date_var     = "ICDAT"
)

# 4. 生成计划访视日期（visitcode 自动从环境读取；使用 CYCDAY 列定义各周期间隔）
planned_dates <- generate_planned_visit_dates(data)

# 若所有周期间隔相同，也可显式指定 cycle_days（优先于 CYCDAY）
# planned_dates <- generate_planned_visit_dates(data, cycle_days = 28)

# 5. 准备检查项数据
prepared_lb <- prepare_test_data(data, test_dataset = "LB", config = testwp)

# 6. 生成检查项窗口

lb_window <- generate_test_window_dates(lb_data)

# 7. 执行方案偏离检查
res_1 <- check_screen_without_ic(data)       # 筛查但无知情同意
res_2 <- check_icf_time_deviation(data)      # 知情同意前操作
res_3 <- check_missing_visit(planned_dates)  # 遗漏访视
res_4 <- check_visit_window(planned_dates)   # 访视超窗
res_5 <- check_missing_test(lb_window)     # LB 检查项缺失
res_6 <- check_test_window(lb_window)      # LB 检查项超窗

# 8. 合并所有结果
all_results <- combine_check_results(
  res_1,res_2,res_3,res_4,res_5,res_6
)

# 9. 生成报告
generate_excel_report(all_results, "pd_report.xlsx")
```

## 多数据集检查准备

`prepare_test_data()` 可以一次处理多个检查数据集（如 LB、VSLONG、EGLONG），分别完成变量映射和访视合并后，自动按行合并为一个数据框。推荐使用**命名向量**对齐各数据集的参数，避免顺序错位：

```r
prepared_tests <- prepare_test_data(
  data = data,
  test_dataset = c(LB = "LB", VS = "VSLONG", EG = "EGLONG"),
  test_date_var = c(LB = "LBDAT", VS = "VSDAT", EG = "EGDAT"),
  test_time_var = c(LB = "LBTIM", VS = NA, EG = ""),
  test_yn_var = c(LB = "LBYN", VS = "VSYN", EG = "EGPERF"),
  test_result_var = c(
    LB = "LBORRES", VS = "VSORRES", EG = "EGORRES"
  ),
  test_cat_var = c(LB = "LBCAT", VS = "TNAME", EG = "TNAME"),
  test_de_var = c(LB = "LBTEST", VS = "VSTEST", EG = "EGTEST"),
  tb_name_var = NULL,
  config_cat = list(
    LB = c("血常规", "血生化", "尿常规", "凝血功能"),
    VS = "生命体征",
    EG = "12-导联心电图"
  ),
  filter_cond = "DSRAND|DSRANDYN=='是'",
  config = testconfig
)

# 合并后的结果可直接用于下游检查
missing_tests <- check_missing_test(prepared_tests)
```

其中 `data` 是包含所有原始数据集的列表，`test_dataset` 的**值**必须是列表中的数据集名称。所有数据集共享同一个 `config`，`config_cat` 指定各数据集需要保留的检查类别。若使用 `read_testwp_file()` 的输出作为 `config`，还可以继续调用 `generate_test_window_dates()` 和 `check_test_window()` 进行超窗检查。

**多数据集参数规则：**

| 参数类型 | 用法 |
| --- | --- |
| 7 个变量映射参数：`test_date_var`、`test_time_var`、`test_yn_var`、`test_result_var`、`test_cat_var`、`test_de_var`、`tb_name_var` | 命名向量按 `test_dataset` 的名字对齐；无名单值复用于所有数据集；无名等长向量按顺序对齐 |
| `config_cat` | 命名 list 按名字对齐；无名单值向量复用于所有数据集；无名等长 list 按顺序对齐 |
| `filter_cond` | 命名 list 按名字对齐；无名字符串复用于所有数据集；无名等长 list 按顺序对齐 |
| `config` | 始终为一份共享的数据框，不参与名字或位置对齐 |

- 命名参数的名字集合必须与 `test_dataset` 的名字集合一致，但顺序可以不同。
- 对单个数据集，变量映射参数取 `NULL`、`NA` 或 `""` 均表示“不指定该变量”，对应派生列设为 `NA`，不会因缺少该列产生警告。
- `tb_name_var = NULL`、`NA` 或 `""` 时，`TBNAME` 使用 `test_dataset` 的**值**，例如 `"LB"`、`"VSLONG"`。
- 只传入一个 `test_dataset` 时保持原有单数据集行为；例如 `config_cat = c("血常规", "血生化")` 仍表示同时筛选多个类别。

以下示例展示**无名单值复用**和**按位置对齐**。为了减少顺序错位，实际使用时更推荐上面的命名方式：

```r
# 两个数据集共用结果变量名、检查类别和筛选条件
prepared_tests <- prepare_test_data(
  data = data,
  test_dataset = c(LB = "LB", VS = "VSLONG"),
  test_date_var = c(LB = "LBDAT", VS = "VSDAT"),
  test_cat_var = c(LB = "LBCAT", VS = "TNAME"),
  test_result_var = "ORRES",
  config_cat = c("血常规", "血生化"),
  filter_cond = "DSRAND|DSRANDYN=='是'",
  config = testconfig
)

# test_dataset 无名字时，各参数按位置一一对应
prepared_tests <- prepare_test_data(
  data = data,
  test_dataset = c("LB", "VSLONG"),
  test_date_var = c("LBDAT", "VSDAT"),
  test_cat_var = c("LBCAT", "TNAME"),
  test_result_var = c("LBORRES", "VSORRES"),
  test_yn_var = c("LBYN", "VSYN"),
  test_de_var = c("LBTEST", "VSTEST"),
  config_cat = list(c("血常规", "血生化"), "生命体征"),
  filter_cond = "DSRAND|DSRANDYN=='是'",
  config = testconfig
)
```

## 外部配置文件说明

pdchecker 需要两个外部配置文件：**访视计划文件**和**检查项配置文件**，均支持 Excel（`.xlsx`/`.xls`）和 CSV 格式。

### 访视计划文件

用于 `read_visitcode_file()` 读取，供 `generate_planned_visit_dates()` 生成计划访视日期。

**必需列：**

| 列名       | 说明               | 示例    |
| -------- | ---------------- | ----- |
| VISIT    | 访视名称             | C1D1  |
| VISITNUM | 访视编号（数值）         | 1     |
| WP       | 窗口期              | ±3d   |
| CYCLE    | 周期描述（用于自动识别访视类别） | 治疗周期1 |
| VISITDAY | 访视日（见下方格式说明）     | 8     |

**可选列：**

| 列名     | 说明                                       | 示例   |
| ------ | ---------------------------------------- | ---- |
| CYCDAY | 治疗周期 D1 与上一周期 D1 的间隔天数；仅 D1 行填写，供 `generate_planned_visit_dates()` 在 `cycle_days = NULL` 时使用 | 21   |

**CYCDAY 与 `cycle_days` 参数：**

- 不传 `cycle_days`（默认 `NULL`）：从 visitcode 的 **CYCDAY** 列按周期读取间隔（C2、C3… 各自的 D1 行）
- 传入 `cycle_days = 28` 等正数：**优先使用参数**，所有周期间隔统一为该值，忽略 CYCDAY

**VISITDAY 列支持的格式：**

| 格式                     | 适用访视类别                       | 含义           | 示例                     |
| ---------------------- | ---------------------------- | ------------ | ---------------------- |
| 数字                     | treatment                    | 相对于周期 D1 的天数 | `1`、`8`、`15`           |
| 负数                     | screening                    | 相对于首次给药的天数   | `-28`（筛选期前28天）         |
| `FD` 或 `First Dose`    | pre_treatment                | 首次给药日期       | FD                     |
| `LD+N` 或 `Last Dose+N` | follow_up                    | 末次给药后 N 天    | `LD+28`、`Last Dose+60` |
| `EOT`                  | end_of_treatment             | 治疗结束日期       | EOT                    |
| `EOT+N`                | end_of_treatment / follow_up | 治疗结束后 N 天    | `EOT+7`、`EOT+30`       |
| `EOS`                  | end_of_study                 | 研究结束日期       | EOS                    |

**WP 列支持的格式：**

| 格式              | 含义            | 转换结果 |
| --------------- | ------------- | ---- |
| `±3d` 或 `+/-3d` | 前后 N 天        | ±3 天 |
| `+7d`           | 后 N 天内        | +7 天 |
| `-3d`           | 前 N 天内        | -3 天 |
| `≤3d` 或 `<=3d`  | 不超过 N 天       | ≤3 天 |
| `24h` 或 `24小时`  | 小时（自动 ÷24 转天） | 1 天  |
| `2w` 或 `2周`     | 周（自动 ×7 转天）   | 14 天 |
| 空值              | 无窗口期限制        | —    |

**CYCLE 列自动识别访视类别：**

| CYCLE 关键词               | 识别为              |
| ----------------------- | ---------------- |
| 筛选 / Screening          | screening        |
| 预治疗 / 预激                | pre_treatment    |
| 治疗（不含"治疗结束"）/ Cycle     | treatment        |
| 肿瘤评估 / Tumor assessment | tumor_assessment |
| 治疗结束 / End of Treatment | end_of_treatment |
| 随访 / Follow             | follow_up        |

**示例文件：**

| VISIT | VISITNUM | WP  | CYCLE | VISITDAY | CYCDAY |
| ----- | -------- | --- | ----- | -------- | ------ |
| 筛选访视  | 0        |     | 筛选    | -28      |        |
| C1D1  | 1        | ±1d | 治疗周期1 | 1        |        |
| C1D8  | 2        | ±2d | 治疗周期1 | 8        |        |
| C1D15 | 3        | ±2d | 治疗周期1 | 15       |        |
| C2D1  | 4        | ±3d | 治疗周期2 | 1        | 21     |
| C3D1  | 5        | ±3d | 治疗周期3 | 1        | 35     |
| EOT   | 99       | +7d | 治疗结束  | EOT      |        |
| FU1   | 100      | ±7d | 随访    | LD+28    |        |
| EOS   | 999      |     | 研究结束  | EOS      |        |

```r
visitcode <- read_visitcode_file("visit_schedule.xlsx")
```

### 检查项配置文件

用于 `read_testconfig_file()` 读取，定义每个检查类别需要在哪些访视执行。

> **关于 `prepare_test_data()` 的 `config` 参数**：`config` 既可以传 `read_testconfig_file()` 的输出，也可以传 `read_testwp_file()` 的输出（见下一小节）。两者的关系是**后者的功能包含前者**，区别如下：
>
> | config 来源 | 能否判断检查项缺失（`check_missing_test()`） | 能否判断检查项超窗（`check_test_window()`） | 外部配置文件格式 |
> |-------------|:----:|:----:|------|
> | `read_testconfig_file()` | ✅ | ❌（不衍生窗口期） | 列表式（`TESTCAT` + `VISITNUM` 逗号分隔） |
> | `read_testwp_file()` | ✅ | ✅ | 矩阵式（每访视一行 × 每检查类别一列，单元格填 `REF(WP)`） |
>
> 也就是说，用 `testwp` 作为 `config` 时，`prepare_test_data()` 的输出既能用于检查项缺失，也能在此基础上进一步用于检查项超窗；两者的唯一差别在于**准备的外部配置文件格式不同**。

**必需列：**

| 列名       | 说明            | 示例         |
| -------- | ------------- | ---------- |
| TESTCAT  | 检查类别名称        | 血常规        |
| VISITNUM | 需执行的访视编号，逗号分隔 | 0,1,4,6,99 |

VISITNUM 列支持中英文逗号分隔，函数会自动展开为多行。

**示例文件：**

| TESTCAT | VISITNUM         |
| ------- | ---------------- |
| 血常规     | 0,1,4,6,99       |
| 生化      | 0,1,4,6,99       |
| 尿常规     | 0,1,99           |
| 凝血功能    | 0,1,99           |
| 心电图     | 0,1,4,6,99       |
| 生命体征    | 0,1,2,3,4,5,6,99 |

```r
testconfig <- read_testconfig_file("test_config.xlsx", visitcode = visitcode)
```

#### 检查项窗口配置文件

用于 `read_testwp_file()` 读取，为**检查项超窗检查**（`check_test_window()`）提供窗口规则。`read_testwp_file()` 读取的文件采用**矩阵布局**：第 1 行是表头（第 1 列 `VISIT`、第 2 列 `VISITNUM`，其余列为 `TESTCAT`），之后每行一个访视，非空单元格表示该检查项在该访视需要执行，且单元格内填写窗口规则。

非空单元格的窗口规则格式为 **`REF(WP)`**，其中 `REF` 指定锚点，`WP` 指定窗口范围：

| REF | 锚点日期 |
|-----|----------|
| RD | 随机化日期 |
| SV | 该访视的实际访视日期 |
| EX | 该访视的实际给药日期 |
| FD | 首次给药日期 |

`WP` 语法与访视计划的 `WP` 列一致（`±3d`、`≤24h`、`+3d` 等）；括号内为 `0` 表示必须恰在锚点当天；`PREV`（或 `prev-d` / `prev-h`）表示必须在锚点之前（含锚点当天/时刻），无下界。

**示例文件（test_wp.xlsx）：**

| VISIT | VISITNUM | 血常规 | 血生化 |
|-------|----------|--------|--------|
| C1D1  | 1        | `RD(0)` | `SV(±3d)` |
| C1D8  | 2        | `EX(≤24h)` | `SV(±3d)` |
| EOT   | 99       | `FD(±3d)` | `SV(±3d)` |

```r
testwp <- read_testwp_file("test_wp.xlsx", sheet_name = "QL0911-302")

# 传入 visitcode 以关联访视名称
testwp <- read_testwp_file("test_wp.xlsx", sheet_name = "QL0911-302", visitcode = visitcode)
```

> **提示**：建议将访视计划的读取结果赋值给 `visitcode`，检查项配置的读取结果赋值给 `testconfig`。后续的 `generate_planned_visit_dates()` 和 `prepare_test_data()` 会自动在调用环境中查找这两个变量名，无需手动传参。检查项超窗使用 `testwp`（而非 `testconfig`）作为 `config`。
>
> **示例文件**：包内 `inst/extdata` 目录提供了三个可直接参考的模板文件：`example_visitcode.xlsx`（访视计划，含 CYCDAY 列）、`example_test.xlsx`（检查项配置）和 `example_test_wp.xlsx`（检查项窗口配置）。安装包后可通过以下方式获取路径：
>
> ```r
> system.file("extdata", "example_visitcode.xlsx", package = "pdchecker")
> system.file("extdata", "example_test.xlsx", package = "pdchecker")
> system.file("extdata", "example_test_wp.xlsx", package = "pdchecker")
> ```

## 功能概览

### 数据读取

| 函数                             | 说明                                             |
| ------------------------------ | ---------------------------------------------- |
| `read_raw_data()`              | 批量读取 SAS 数据集，支持 IWRS CSV 和 Excel 编码文件映射        |
| `read_raw_data_with_formats()` | **（推荐）** 使用 SAS 格式目录（`.sas7bcat`）读取数据并自动进行编码映射 |

### 数据准备

| 函数                               | 说明                                     |
| -------------------------------- | -------------------------------------- |
| `read_visitcode_file()`          | 从 Excel 读取访视计划并解析窗口期（如 `+/-3d`、`<=24h`）；保留可选 **CYCDAY** 列 |
| `read_testconfig_file()`         | 从 Excel读取各访视需要进行的检查项                   |
| `read_testwp_file()`             | 从 Excel 读取检查项窗口配置（矩阵布局），解析 `REF(WP)` 规则 |
| `get_first_dose_date()`          | 提取每位受试者的首次给药日期                         |
| `get_last_dose_date()`           | 提取每位受试者的末次给药日期                         |
| `get_eot_date()`                 | 提取治疗结束日期（支持多 EOT 数据集，取最大日期）      |
| `get_eos_date()`                 | 提取研究结束日期                               |
| `generate_planned_visit_dates()` | 根据访视计划和临床数据生成计划访视日期与窗口；默认从 **CYCDAY** 读取各周期间隔 |
| `prepare_test_data()`            | 准备和标准化单个或多个检查数据集，用于检查项缺失和超窗检查 |
| `generate_test_window_dates()`   | 解析检查项锚点日期并推导窗口范围（含小时级窗口），用于检查项超窗检查 |

### 方案偏离检查

| 函数                           | 说明                  |
| ---------------------------- | ------------------- |
| `check_screen_without_ic()`  | 识别有筛选访视但缺少知情同意的受试者  |
| `check_icf_time_deviation()` | 检测在知情同意之前执行的研究程序    |
| `check_missing_visit()`      | 基于计划访视日期和截止标准检查遗漏访视 |
| `check_visit_window()`       | 检查已完成访视是否在规定的访视窗口内  |
| `check_missing_test()`       | 检查每次访视中缺失的检测项目      |
| `check_test_window()`        | 检查每次访视中的检查项是否在规定的窗口期内（检查项超窗） |

### 结果处理与报告

| 函数                           | 说明               |
| ---------------------------- | ---------------- |
| `as_check_df()`              | 将单个检查结果转换为标准化数据框 |
| `combine_check_results()`    | 合并多个检查结果数据框      |
| `generate_excel_report()`    | 生成 Excel 格式报告（汇总与明细工作表） |

### 工具函数

| 函数                                                    | 说明                              |
| ----------------------------------------------------- | ------------------------------- |
| `set_pdchecker_options()` / `get_pdchecker_options()` | 设置/获取Function参数                 |
| `is_sas_na()`                                         | 判断值是否为 SAS 缺失值（`NA`、`"."`、`""`） |

## 注意事项

- 所有Rawdata列名在处理后统一转换为大写
- SAS 缺失值（`NA`、`"."`、`""`）会被自动处理
- 日期变量保持原始格式
- 包含完善的错误处理和信息提示

## 许可证

本项目基于 [Apache License 2.0](https://www.apache.org/licenses/LICENSE-2.0) 发布。详见 [LICENSE](LICENSE) 文件。

## 问题反馈

如有问题或建议，请在以下平台提交 Issue：

- GitLab：[mountain-high/hengshan Issues](https://gitlab.qilu-pharma.com/mountain-high/hengshan/-/issues)
- GitHub：[Pharma-Mountain-High/pdchecker Issues](https://github.com/Pharma-Mountain-High/pdchecker/issues)
