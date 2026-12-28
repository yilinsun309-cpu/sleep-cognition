# 复现说明

唯一受支持的完整运行入口：`python repro/run_notebook.py`。

本次已验证 Python 3.13.5，在独立虚拟环境中安装 `python -m pip install -r repro/requirements.txt`。实际执行环境另见 [environment.json](environment.json)。运行脚本不依赖当前工作目录；交互打开 Notebook 时，工作目录应为项目根目录或 notebooks/。

输入为 data/RAW_sleep_health_dataset.csv，程序先校验 SHA-256。执行后的 Notebook 会覆盖自身保存输出；表格、图像和运行摘要直接保存在 Notebook 中，不额外生成报告目录。不自动联网、不自动安装依赖。

R 文件是保留计算细节的参考实现，不承诺与 Python 数值一致。Python 使用训练集筛选与中心化、NumPy 固定种子划分，以及训练集估计的自然样条基函数。WLS 采用对数残差平方对拟合值回归的方差模型，属于独立敏感性检查；不能与历史 WLS fitted² 指标混用。

历史流程先在全数据上选择变量并中心化，后划分训练测试集，其测试指标存在信息泄漏风险。Notebook 区分历史值与新运行值，不能把全数据拟合改善当作测试误差改善。
