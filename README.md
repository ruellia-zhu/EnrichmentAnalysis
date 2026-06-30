# Enrichment Analysis shinyApp by yuntao Zhu

这是一个用于非模式物种 GO/KEGG 富集分析的 R Shiny App。

在本地用 makerorgdb 构建物种注释包后，将其配置到 `dataset.config` 中。
仓库只提供公开模板 `dataset.config.example`；请复制为 `dataset.config` 后填写你的本地 OrgDb 包信息。
`dataset.config` 会被 git 忽略，避免公开未发表物种、基因组版本或作者等私有元数据。

之后此 App 可以完成 GO/KEGG 富集分析和图表绘制。

## 最近更新摘要（v1.3.2）

- 修复绘图模块阈值筛选逻辑：绘图参数中的“P值阈值”现在按 `pvalue` 过滤，不再误用 `p.adjust`。
- 增强绘图筛选兼容性：当 `qvalue` 缺失或全 NA 时，自动回退到 `p.adjust`，减少“当前阈值下没有可绘制的图”的误判。

## v1.3.0 更新摘要

- 修复了GO富集分析可能返回空结果的bug

## 历史版本更新摘要

### v1.3.0
- 将物种数据库元数据从主程序 R 脚本迁移到 `dataset.config`，实现集中化配置管理。
- 应用启动后会自动读取 `dataset.config` 并动态加载物种包与元数据。
- 物种选择下拉框由配置文件驱动；新增物种时仅需修改 `dataset.config`。
- GO/KEGG 分析阶段按配置动态获取 OrgDb，移除脚本中硬编码的数据库映射。
- 规范 `dataset.config` section 标题（属名首字母大写，标题不含版本后缀）。
- `anno_version` 从 `V1/V2` 统一为 `1.0/2.0`，并同步调整显示元数据。

## Update log

详细变更记录请见：`update_log.md`
