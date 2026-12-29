# 测试用标准库

`stdlib/` 固定在 `972d97b` 的 `utils/`，只保留回归和基准需要的 Prelude、直接导入和传递依赖，已清理行尾空白。修改工作区标准库时无需同步这里。只有测试要覆盖新接口时才更新对应样本及其依赖，并单独审查预期输出。

- Hspec 直接读取这里的 `prelude.itr`。
- Python 回归、金标和基准为解释器设置 `INTERP_STDLIB=test/fixtures/stdlib`。这同时指定 Prelude 和按名查找模块的库目录，仍优先查找当前目录。显式路径导入仍相对源文件解析。
- 检查器隔离测试把这份 Prelude 加入执行标记后放到临时目录的 `utils/`，检查静态分析是否错误执行用户代码。
- 要单独验证开发中的库，在项目根目录运行 `interp --check-json utils/Container/Map/Internal.itr` 等命令即可。默认库目录为 `utils/`。

从项目根目录运行 `bash test/check.sh`。仅需重跑金标时用 `bash test/run-golden.sh`。测试通过只说明解释器兼容固定样本，当前开发库需要另行验证。
