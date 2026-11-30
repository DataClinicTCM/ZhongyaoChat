<div align="center">

<img src="www/ZhongyaoChat_logo.png" alt="ZhongyaoChat" width="320">

# ZhongyaoChat · 《中华药海》知识图谱问答

**把《中华药海（精华本）》做成一个可检索、可视化、可提问的 Shiny 应用。**

![R](https://img.shields.io/badge/R-4.6.2-276DC3)
![Shiny](https://img.shields.io/badge/Shiny-1.14-1B6CA8)
![Graph](https://img.shields.io/badge/知识图谱-56,809%20节点%20%2F%20299,331%20关系-6A5ACD)
![Herbs](https://img.shields.io/badge/中药-751%20味-2E8B57)

</div>

---

《中华药海（精华本）》由冉先德主编，约 480 万字，收录常用中药 751 味、古今选方 7000 余首，每味药分列药物基原、栽培采集、药材鉴别、化学成分、药理作用、加工炮制、性味归经、功效主治、用法用量、宜忌配伍、方剂制剂、名家学说等 13 项。

本项目把全书正文结构化为一套中药知识图谱（34 类实体、43 类关系），并在此之上提供浏览、图谱可视化、数据挖掘、全文搜索与 GraphRAG 问答。问答不依赖外部知识库，答案一律回溯到书中原文（文件 · 章节 · 行号），可逐条核对。

> 当前版本：2026-11-24。更新日志见应用导航栏右上角「更新于 …」。

## 功能

| 页面 | 内容 |
|---|---|
| **浏览** | 按中药类型、药名查看 751 味药的 13 项栏目，长文分节排版，支持类型内跳转 |
| **知识图谱** | 输入药名 / 成分 / 方剂 / 病证，按跳数与关系类型展开关系网络；点节点看档案、可换中心下钻；另有本体总览（实体类型 × 关系类型） |
| **数据挖掘 · 四气五味归经** | 按中药类型绘制四气、五味、归经雷达图 |
| **数据挖掘 · 中药剂量** | 按中药类型绘制剂量区间图 |
| **数据挖掘 · 中药地图** | 省级「收录数量 × 资源密度」双变量地图，地形阴影底图，点击省份展开该省中药清单，药名可跳转详情 |
| **搜索** | 输入即出候选的模糊搜索，支持别名异名（石英 → 白石英）与全拼 / 首字母（renshen、rs → 人参） |
| **Chat** | GraphRAG 问答：检索步骤、检索证据、原文出处、完整名单 CSV 导出、对话导出 |
| **关于** | 书籍简介、收录统计、站点说明 |

## 快速开始

### 1. 环境要求

- R ≥ 4.3（本仓库在 R 4.6.2 上开发与测试）
- 可读写的工作目录，磁盘占用约 45 MB（不含 `renv/library/`）

### 2. 恢复依赖

仓库使用 [renv](https://rstudio.github.io/renv/) 锁定版本，推荐直接还原：

```r
renv::restore()
```

或手动安装：

```r
install.packages(c(
  "shiny", "bslib", "shinychat", "ellmer", "shinyjs", "htmltools",
  "ggplot2", "dplyr", "tidyr", "purrr", "stringr", "readxl",
  "scales", "stringi", "leaflet", "sf", "ggiraph", "fmsb",
  "igraph", "visNetwork", "data.table", "jsonlite", "readr", "httr2", "png"
))
```

### 3. 配置（可选）

Chat 页不配置 Key 也能用，只是退化为「检索式回答」（直接排版图谱与原文证据，不再生成自然语言）。要启用大模型生成与语义召回，设置环境变量：

```powershell
# Windows PowerShell（写入当前用户环境变量）
setx DEEPSEEK_API_KEY "sk-..."
setx EMBED_API_KEY    "sk-..."   # 可选，语义向量召回
```

```bash
# macOS / Linux
export DEEPSEEK_API_KEY="sk-..."
export EMBED_API_KEY="sk-..."
```

### 4. 运行

```r
shiny::runApp(".", port = 8155)
```

或从命令行：

```bash
Rscript -e "shiny::runApp('.', port = 8155)"
```

浏览器打开 http://127.0.0.1:8155 。首次启动会把图库载入内存，需要几秒钟。

## 目录结构

```text
.
├── app.R                      # 入口：页面装配、启动预热、更新日志
├── ZHYH_shinyapp.Rproj        # RStudio 工程文件
├── embeddings.rds             # 15,317 段原文的 BGE-M3 向量（可选，缺失时跳过语义召回）
├── renv.lock                  # 依赖版本快照
├── R/
│   ├── kg_boot.R              # 加载内置图引擎 + kg_store.rds + 实体词典（只读，进程内缓存）
│   ├── kg/                    # zhyhkg 图引擎：属性图存储、Cypher 解析与执行、算法、可视化
│   ├── kg_shiny.R             # 「知识图谱」页
│   ├── map_bivariate.R        # 省份双变量地图（地形阴影 + 3×3 配色）
│   ├── rag.R                  # 公共层：证据 / 引用 / 上下文 / 大模型
│   ├── rag_retrieve.R         # 检索层：实体链接 → 条件解析 → 意图 → 多步查询计划 → RRF 融合
│   ├── rag_vectors.R          # 语义向量召回（无 embeddings.rds 或 Key 时自动跳过）
│   ├── rag_shiny.R            # Chat 页：流式回答、检索链路、证据面板
│   └── ui.R                   # 全站主题与「中药详情」分区排版
├── data/
│   ├── kg_store.rds           # 全量图库：56,809 节点 / 299,331 关系 + 6 个中文全文索引
│   ├── ZHYH.rds               # 751 味 × 16 列的药味表（浏览 / 搜索 / 数据挖掘）
│   ├── province_herbs.rds     # 省份-中药对照表（地图）
│   ├── province_stats.rds     # 省份统计（地图配色与数值）
│   ├── daodi_herbs.rds        # 各省道地药材名录
│   ├── hillshade_meta.rds     # 地形底图的地理配准范围
│   └── geo/                   # GADM 省界与地形瓦片，仅构建脚本使用
├── www/                       # 静态资源：app.css、china.json、地形底图、图片与文案
└── tools/                     # 构建 / 同步 / 评测脚本，运行时不加载
```

## GraphRAG 能问什么

| 类型 | 示例 |
|---|---|
| 单药事实 | 地榆有什么功效？ / 甘草有毒吗？有什么禁忌？ |
| 反查 | 哪些药能治衄血？ / 含槲皮素的药有哪些？ |
| 方剂 | 地榆在哪些方剂里？ / 地榆汤的组成和出处是什么？ |
| 对比 | 地榆和槐花有什么区别？ |
| 统计 | 全书一共有多少味药、多少首方剂？ / 统计全书功效 Top20 |
| 多步 | 地榆的方剂里还用了哪些药？这些药有什么功效？ / 含槲皮素的药中，哪些能止血？ |
| 词表反查 | 温性药有哪些？ / 归肝经的药有多少味？ / 无毒且能止咳化痰的药？ / 孕妇禁忌的药有哪些？ |
| 多条件 + 剂量 | 温性、归肝经、主治头痛、用量不超过 6 克的药 |
| 英文提问 | 四气 / 五味 / 归经 / 常见主治 / 剂量等术语按词表转中文，不依赖大模型 |
| 综合筛选 | 哪些药既能清热解毒又能活血化瘀？ / 归肝经的清热药有哪些？ |

回答方式在 Chat 页侧栏切换：默认「图谱检索 + 平台 Key」，可改为「仅图谱检索」。所有模式都会展示检索步骤与带出处的证据；条件筛选类问题可一键下载完整名单（CSV）。

## 检索流程

```mermaid
flowchart LR
    Q["提问<br/>中文 / 英文"] --> L["实体链接<br/>别名 · 异名 · 拼音"]
    L --> P["条件解析 → 意图识别<br/>→ 多步查询计划"]
    P --> C["Cypher 执行<br/>变长路径 · OPTIONAL MATCH · 聚合"]
    P --> V["向量召回<br/>BGE-M3 · 15,317 段"]
    C --> F["RRF 融合<br/>图证据权重 1.4"]
    V --> F
    F --> A["生成回答<br/>或无 Key 时排版证据"]
    A --> R["回答 + 检索链路<br/>+ 出处（文件 · 章节 · 行号）"]
```

- **Cypher 引擎**：`R/kg/` 是一个不依赖数据库的纯 R 属性图存储，支持变长路径、模式推导、`OPTIONAL MATCH` 与聚合，图库以只读方式常驻内存，由所有会话共享。
- **词表优先**：四气、五味、归经、毒性、配伍禁忌等术语走内置词表映射，中英文提问都能落到同一套条件上，不消耗大模型调用。
- **证据可追溯**：每条证据带文件、章节、行号；图谱证据与文本证据按 RRF 融合后送入上下文。

## 配置项

| 环境变量 | 默认值 | 说明 |
|---|---|---|
| `DEEPSEEK_API_KEY` | 空 | Chat 页生成回答。留空则退化为检索式回答 |
| `LLM_BASE_URL` | 空 | 填写后改用 OpenAI 兼容接口；留空走 DeepSeek 官方 |
| `LLM_MODEL` | `deepseek-chat` | 生成模型名 |
| `EMBED_API_KEY` | 空 | 语义向量召回。留空则自动跳过 |
| `EMBED_BASE_URL` | `https://api.siliconflow.cn/v1` | 向量服务地址 |
| `EMBED_MODEL` | `BAAI/bge-m3` | 必须与 `embeddings.rds` 建库时的模型一致 |
| `EMBED_DIM` | `1024` | 向量维度 |
| `TOP_K_CHUNKS` / `VECTOR_K` / `MAX_EVIDENCE` | `8` / `8` / `20` | 召回条数与证据上限 |
| `KG_STORE_FILE` | `data/kg_store.rds` | 图库路径 |
| `VECTOR_FILE` | `embeddings.rds` | 向量文件路径 |

## 数据文件

| 文件 | 体积 | 内容 |
|---|---|---|
| `data/kg_store.rds` | 29 MB | 图库：56,809 节点 / 299,331 关系，34 类实体、43 类关系，6 个中文全文倒排索引（建库时间 2026-11-14） |
| `data/ZHYH.rds` | 3.8 MB | 751 味中药 × 16 列栏目表，20 个中药大类 |
| `data/province_herbs.rds` | 6 KB | 省份-中药对照，地图点击省份时使用 |
| `data/province_stats.rds` | 4 KB | 省份统计，地图双变量的数值来源 |
| `data/daodi_herbs.rds` | 3 KB | 各省道地药材名录 |
| `data/hillshade_meta.rds` | 124 B | 地形底图范围，缺失时地图不叠加地形 |
| `data/geo/` | 3 MB | GADM 省界与地形 / 气候瓦片，仅 `tools/build_*.R` 使用 |
| `embeddings.rds` | 7.2 MB | 15,317 × 1024 的 `BAAI/bge-m3` 向量（建库时间 2026-11-09） |

缺失 `embeddings.rds` 或 `EMBED_API_KEY` 时，状态栏显示「语义召回未启用」，其余功能不受影响；缺失 `data/kg_store.rds` 时应用会直接报错退出。

## 已知限制

- 整库常驻内存、进程内共享，首次启动需数秒；不支持在线写入图库。
- 覆盖范围即《中华药海（精华本）》收录范围（751 味），不是通用中医药数据库，书中未载的药物或方剂查不到。
- 语义召回是「锦上添花」：`EMBED_MODEL` 若与建库模型不一致（当前为 `BAAI/bge-m3`、1024 维），向量不可比，召回会失效。
- 英文提问依赖术语词表映射，超出词表的自由表达仍可能落到中文原文检索上。
- 大模型生成的内容可能出错，请以「检索证据」里标注出处的原文为准。

## 版权与数据说明

- 本项目代码可自由阅读、修改，用于学习与研究。
- `data/kg_store.rds`、`data/ZHYH.rds`、`embeddings.rds` 由《中华药海（精华本）》正文抽取或编码而来，属该书的衍生内容，**著作权归原作者及出版方**，仅随仓库供学习研究使用，不得商用或二次分发。
- `www/china.json`、`data/geo/` 中的地理数据分别来自 DataV 与 GADM，使用时请遵循各自许可（GADM 限非商业用途）。
- 若你是转载或二次使用者，请自行确认上述合规要求。

## 致谢与联系

原著：冉先德 主编《中华药海（精华本）》。图引擎 `zhyhkg` 与数据抽取流水线为本项目自建。

反馈与建议：mr_xingzz@163.com
