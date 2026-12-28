# 数据来源与使用边界

来源：[Sleep Health & Daily Performance Dataset](https://www.kaggle.com/datasets/mohankrishnathalla/sleep-health-and-daily-performance-dataset)，发布者 Mohan Krishna Thalla。来源页面标识许可为 CC0: Public Domain，数据为合成记录。

当前目录起初未包含原始 CSV。本次从同一来源获取指定版本，而非以模拟替代原始数据；下载版本、原始文件名、日期和 SHA-256 见 [source.json](source.json)。使用早期版本是为了核对历史报告的统计摘要，不能仅凭摘要断言与当时未留存的 CSV 逐字节一致。

- [RAW_sleep_health_dataset.csv](RAW_sleep_health_dataset.csv)：100,000 行、32 列完整数据。
- [data_dictionary.csv](data_dictionary.csv)：字段类型与建模角色；单位见字段名（hrs、mins、mg、bpm、celsius）。
- [split.csv](split.csv)：本次训练/测试划分，row_index 为从 0 开始的原始行序号。

认知得分在 0–100 范围内。person_id 是合成记录标识，不进入模型。数据集作者的来源署名保留用于数据归属，项目成员身份不在公开材料中保留。
