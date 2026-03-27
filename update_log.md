# EnrichmentAnalysis 更新日志

## v1.3.2 (2026-03-27)
- 修复绘图模块阈值筛选逻辑，`P值阈值` 改为使用 `pvalue` 过滤，避免误用 `p.adjust` 导致“当前阈值下没有可绘制的图”。
- 增强绘图筛选兼容性：当结果中 `qvalue` 缺失或全 NA 时，自动回退使用 `p.adjust` 作为 q 阈值判断依据。

## v1.3.1 (2026-03-27)
- 修复 GO 富集分析中输入基因与注释库 ID 不匹配时仅提示空结果的问题，新增数据库重叠基因检查和更明确的提示信息。
- GO 富集分析自动识别并使用注释库中可用的 keyType（优先 GID/GENEID/SYMBOL/ENSEMBL/ENTREZID），避免 keyType 固定导致的空结果。
- 在选择注释数据库后，新增“序列 ID 示例”提示，展示该库部分 ID 供用户核对输入格式。

## v1.3.0 (2026-03-27)
- 将物种数据库信息从主程序 R 脚本迁移到 `dataset.config`。
- Shiny 启动时自动读取 `dataset.config` 元数据并动态加载对应 OrgDb 包。
- `species` 下拉框改为根据配置动态生成，新增物种时只需修改 `dataset.config`。
- GO/KEGG 分析流程改为通过配置中的 `package_name` 动态获取 OrgDb 对象。
- 规范 `dataset.config` 的 section 标题命名：属名首字母大写，且标题不再包含版本后缀。
- 将 `anno_version` 从 `V1/V2` 统一调整为数值版本号 `1.0/2.0`，并同步更新 `display_name` 的版本展示。
- 主程序文件名去除版本号：`富集分析ShinyAppV1.2.7.r` -> `富集分析ShinyApp.r`。

## v1.2.7 (2026-01-30)
- 添加东方百合“索邦”2026版根尖参考转录组注释数据库。
