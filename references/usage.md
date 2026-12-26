# 运行接口

从项目目录运行 Rscript。定位当前 Skill 根目录，按需使用下列代码。R 入口处理当前进程的用户包目录。需要 ggplot2 和 Cairo，Excel 读取需要 readxl，NMDS 用 MASS，生存曲线用 survival。只有实际需要且未安装时才添加包。环境检测以 `library(ggplot2)` 和 `getNamespaceVersion("ggplot2")` 为准，受限终端可能把可读取的包误报为未安装。

```r
home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE") else path.expand("~")
skill <- file.path(Sys.getenv("CODEX_HOME", unset=file.path(home,".codex")), "skills", "ky-draw")
source(file.path(skill,"scripts","ky_draw.R"),encoding="UTF-8")
d <- ky_read("study.xlsx",sheet=1)
r <- ky_recommend(d,goal="auto")
print(r)
writeLines(ky_report(d,r))
# 确认列及研究含义后
res <- ky_draw(d,"figures/01",title="各组响应",opt=list(ylab="响应值（单位）"))
```

`ky_draw` 接受文件路径或二维数据。`goal` 是研究目的或英文图型名。`chart` 指定模板时优先，`fields` 是完整的列名映射，传入即表示相关角色和设计已核实。`ref` 指布局原图，只有部分图层可自动迁移。`palette` 传整数或完整子编号。`opt` 是列表，常用键 xlab、ylab、caption、reason。标题可用 title、subtitle。项目组色、字体和矢量导出见[视觉规范](visual-style.md)。

## 直接运行的图型

|模板|fields 与 opt|
|---|---|
|raincloud / violin / box|x 类别，y 原始值，facet 可选。box 或 violin 若指定 id 且 paired=TRUE 则画配对连线。雨云用半密度、箱线及点。|
|histogram|x 数值，breaks 默认 FD。|
|error|x 类别，y 估计量，low/high 上下界，或 y 原始值。明确 interval。原始值均值 ± SD 用 SD，独立测量下的 SE 或 95% CI 另需 independent=TRUE。可按 group 着色。|
|bar / stacked / lollipop|x 类别，y 每项一个数值，堆积另传 group。柱图有 group 则并排。棒棒糖横置，颜色默认映射 y，非图16的 P 值。|
|scatter / bubble|x、y 数值，group 和 facet 可选，气泡另给 size 非负量。核实后用 fit="lm" 画描述性拟合，无额外检验。|
|line / area|x 时间或有序变量，y 数值，group 可选。line 可传 id 区分同组轨迹。area 限完整网格可相加的非负量。|
|volcano / multi_volcano|x 有方向 log2FC，y 概率字段，label 可选，分组另给 group。可同时指定 cut_fc、cut_p，严格大于绝对效应界且小于概率界才着方向色。未给阈值只分方向。|
|pca / pcoa / nmds|cols 数值特征列名向量，group、id 可选。PCA 默认 standardize=TRUE，显示得分和解释率。后两者需 distance="bray"、"euclidean" 或 "manhattan"。NMDS 是单一初始解。|
|corr / mantel|cols 数值特征，method 为 spearman、pearson 或 kendall。mantel 的 opt 另传 links 数据框，列为 variable、target、r、p。只渲染真实已核验的外部结果。|
|heatmap / annotated / polar|cols 数值特征，id 行名。annotated 另给 group 和可选 annotation 色板。standardize=TRUE 按列标准化，cluster=TRUE 按行列欧氏距离及完全连接聚类排序。无树或多轨注释，极坐标仅将已提供值映射到环带。|
|upset|cols 为二元成员列，id 可选，每元素一行。top 默认 15，完整组合见 values.csv。|
|manhattan / survival / swimmer / sankey / network / circos / mosaic / rose|专用字段、配套示例及限制详见 [special.md](special.md)。|

## 典型用法

```r
# 按图35。用户已明确原始值和 SD，不能仅凭图号假定 SD。
ky_draw(d,"fig35",chart="error",ref=35,fields=list(x="处理",y="响应"),
        opt=list(interval="SD"),legend="right")
# 图38只指定色板，组色默认在项目内复用
ky_draw(d,"fig38",chart="violin",palette=38,fields=list(x="处理",y="响应"))
# 图49只画真实的相关格
ky_draw(m,"fig49",ref=49,fields=list(cols=c("A","B","C","D")),
        opt=list(method="spearman"),width=6.5,height=5.6,
        formats=c("png","pdf","svg","tiff"))
# 若用户另提供与同一批样本匹配的 Mantel 结果，先核实距离与置换方案
ky_draw(m,"fig49b",chart="mantel",ref=49,fields=list(cols=c("A","B","C","D")),
        opt=list(links=verified_links))
```

输入中含缺失默认停下核实。只有已确认完整记录分析适当时，才对支持的图传 `opt=list(missing="complete")`。时序、游泳、生存、集合成员和无穷值应单独处理。不要用显式字段跳过对实验设计的判断。

## 导出与验证

每张图返回隐式 list，含 plot、values、note、rec、spec、report。`width` 和 `height` 为英寸，dpi 默认 600，formats 默认 png 与 pdf。内置 `ky_export(p,out,width,height,dpi,formats,family)` 另写 preview.png。报告文件为 report.txt、variables.csv、values.csv，存在时还会写 relations.csv、missing-rows.csv 或 mantel-links.csv。注意统计摘要以原始输入为准。

复制 `reproduce.R` 到空目录后 `Rscript --vanilla reproduce.R 重绘目录`。未传目录则输出至当前目录的 reproduced。脚本包含绘图数据和实际色值，不再读取原项目、色库或 Skill。核对最终渲染及数值。自定义代码必须在脚本最后一次 ky_export 前写入，并复跑。需要从更早的原始文件复现时一并附上数据变换代码。
