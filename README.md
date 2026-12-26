# KY Draw · 科研绘图

用 Codex 和 R 把 CSV、TSV、Excel 或 RDS 数据绘制成论文图。输入研究问题，`$ky-draw` 会检查数据结构、推荐图型、运行代码，并给出 **600 DPI PNG、矢量 PDF 和可独立运行的 R 脚本**。

**[下载最新版 ky-draw.zip](https://github.com/soso23412/ky-draw/releases/latest/download/ky-draw.zip)**　·　[查看配色卡](assets/palette-preview.png)　·　[图型与字段](references/usage.md)　·　[版本记录](https://github.com/soso23412/ky-draw/releases)

![模拟数据示例，包含云雨图、散点拟合、时间序列、火山图、相关热图和 UpSet 图](assets/examples.png)

## 安装

1. 点击上方下载链接，解压后把整个 `ky-draw` 文件夹放到下表所示的目录。已设置 `CODEX_HOME` 时，放到它的 `skills` 子目录。
2. 安装具备 Cairo 图形支持的 R 和 ggplot2。建议使用 R 4.5 和 ggplot2 4.0 系列，确保 Codex 可以找到 `Rscript`。Windows 下也可以直接告诉 Codex 其安装路径。
3. 打开 Codex 新对话，输入 `$ky-draw` 并附上数据文件和研究目的。

| 系统 | 安装后应当能找到的文件 |
|---|---|
| Windows | `%USERPROFILE%\.codex\skills\ky-draw\SKILL.md` |
| macOS / Linux | `~/.codex/skills/ky-draw/SKILL.md` |

如果下载的是 GitHub 自动生成的源码包，请将解压后的 `ky-draw-main` 重命名为 `ky-draw`，避免多套一层目录。

在 R 控制台检查依赖，已有的包会跳过。

```r
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
print(capabilities("cairo"))
```

Excel 读取另需 `readxl`，NMDS 需 `MASS`，生存曲线需 `survival`。按需安装。中文字体默认使用微软雅黑、苹方或 Noto Sans CJK SC，也可以指定其他已安装的字体。日常绘图无需 Python。

## 第一次使用

可以先试试 [4 组共 152 行的模拟数据](examples/groups.csv)。在新对话中附上这份 CSV，发送下面的请求。

```text
$ky-draw 比较四组独立观测的响应值分布，使用图 38 的分组配色，保留全部原始点。
```

其他常见用法

```text
$ky-draw 分析这份 Excel，按研究目的推荐图型并出图，检查中文标签和图例。
$ky-draw 按图 35 画各组的均值和 SD，叠加原始点。
$ky-draw 用图 49 的下三角样式画 Spearman 相关矩阵，不添加显著性星号。
```

如果只想测试 R 运行环境，在解压后的 `ky-draw` 目录打开终端，运行以下命令。请把实际科研项目的图和组色表保存在自己的项目目录中。

```sh
Rscript --vanilla scripts/ky_draw.R examples/groups.csv --inspect
Rscript --vanilla scripts/ky_draw.R examples/groups.csv demo auto auto 38
Rscript --vanilla demo/reproduce.R replay
```

比较 `demo/preview.png` 和 `replay/preview.png` 即可检查复现效果。`reproduce.R` 内嵌了绘图所用的数据，请在分享前检查隐私。

## 图型与配色

- **31 种绘图模板**涵盖分布、估计、拟合、时序、差异、降维、矩阵、集合及网络。参数和使用限制见[模板接口](references/usage.md)与[特殊图型](references/special.md)。
- **58 条图型和变体笔记**可按中文名、英文名和图号查找。[图型目录](references/chart-catalog.md)区分了参考示例与需额外编程的扩展图型。
- **88 组色板记录**包括分类、连续、发散和强调色。`38a` 保留 18 色及第 7 色的透明度，`43a` 对应 UpSet 图。相同项目的实验组复用 `ky-groups.csv`。[查看色卡](assets/palette-overview.png)或[读取 JSON](references/palettes.json)。
- 可按需输出 SVG、TIFF 或指定尺寸。检查数据缺失和异常时保留原始观测。配对关系、区间定义或检验口径不清楚时，先核对[统计约定](references/statistical-guidelines.md)。

## 范围与来源

Mantel 模板需要已核验的结果表。Circos 模板支持类别连接，精确基因组轨道需单独实现。桑基图支持两个阶段。复杂多轨热图也可能需要补充图层。

图号参照 R语言数据分析指南的[科研绘图文章](https://mp.weixin.qq.com/s/zUGEFWl4HQT_cypXygFqBg)及其中介绍的《R语言学术图表绘制》。公开版提供[52 条编号笔记](references/reference-index.md)、独立实现的绘图代码和模拟数据示例，未打包原文或书页截图。配色元数据标明源码值和图像近似值。绘图不依赖原始文章或截图。

本版本在 Windows、R 4.5.3、ggplot2 4.0.3 下验证。欢迎下载并用于自己的研究绘图。
