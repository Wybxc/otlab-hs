# 从一行 mapE 到一份字体

[返回入口](../README.md) · [手动串接每一层](../examples/Walk.hs) · [整串模 7 的实际轨迹](../demo/number7.txt)

从 `987` 得到 `0`，难点在于建图时还没有这串数字。看清每个阶段知道什么，就能判断函数在哪一步可以拿到整数。

## 1　建图时能拿到什么

```haskell
whole = program $ do
  ds <- inputDigits
  n  <- decimal ds
  r  <- mapE (\x -> x `E.mod` 7) n
  y  <- mapHost (ink . show) r
  pure (results [y])
```

| 绑定 | Haskell 类型 | 此刻的含义 |
| --- | --- | --- |
| `ds` | `Seq s Int` | 在每个输入位置产生一个数字的节点 |
| `n` | `Val s Natural` | 把所有位拼成一个整数的节点 |
| λ 的 `x` | `Term s 'Scalar Natural` | 允许符号运算继续建图的项 |
| `r` | `Val s Natural` | 求余节点，常量 7 已知 |
| `y` | `Val s Ink` | 把余数变成可见符号的节点 |

`Build s` 只管理建图状态。`program` 对图标识 `s` 做全称量化，外部无法把一张图的引用塞进另一张图。图引用的类型参数采用 nominal role。先写的 `do` 语句只有在后面引用它时才成为依赖。把同一个 `n` 传给两个运算会共享这个节点。

`Expr s k a` 同时跟踪图、形状和值类型。`Items` 的每项对应一个原始位置，`Selected` 按筛选后的逻辑位置遍历，`Scalar` 表示整串的一个结果，`Segments` 表示改写片段。`zipE` 要求两侧形状一致且能对齐。要给每一位标出是否等于最大值，先 `broadcast` 把最大值送到所有位置。

## 2　如何让函数拿到具体整数

[Language.hs](../src/OTLab/Language.hs) 的核心可以直接读成下面三步。省略类型约束和无关构造器。

```haskell
newtype Term s k a = Term (Build s (Expr s k a))

mapE f ref = case f (Term (pure ref)) of
  Term build -> build

liftHost f (Term build) = Term (build >>= mapHost f)
mapHost f ref = emit (Map f ref)
```

`mapE (liftHost f) ds` 展开后就是 `mapHost f ds`。建图时，`Map` 存下 `f` 和输入引用。计划生成器在 [Schedule.project](../src/OTLab/Schedule.hs) 取出当前行中对应的值，检查类型，再调用 `f`。对于 `inputDigits`，编译器先枚举输入字符，再得到 `0..9`。此时传入 `f` 的确实是 `Int`，允许使用普通的 `if`、模式匹配和 `Prelude.mod`。字体排版阶段只剩查找表、字形和度量。

如果希望看见有限域上的每个函数值，可以先做表。

```haskell
cert :: Certificate Int Int
cert = certifyOn [0..9] (\x -> x `mod` 7)

-- casesOf cert
-- [(0,0),(1,1),(2,2),(3,3),(4,4),(5,5),(6,6),(7,0),(8,1),(9,2)]
```

`mapE (tableE cert) ds` 产生 `Tabulate` 节点。它保留这张表。每个要被处理的输入都必须查到对应行，筛选丢弃的槽位跳过求值。覆盖检查随计划构造一起做，和代价语料分开。有些抽象输入组合在真实文本中未必出现，检查可能保守拒绝。

**能力边界**　这张表能逐行复核。它无法由十个例子推出函数在 10、11 或其他整数上的行为。要优化整串十进制数，必须保留足够的结构信息。

## 3　图优化如何把无界值变成有限扫描

源图中的 `%2 = Decimal(%1)` 和 `%3 = Mod 7(%2)` 被改写成 `%3 = Fold mod 7(%1)`。因为前缀值可写为 `7q + r`，添一位 `d` 后有

```text
10(7q + r) + d = 70q + (10r + d)
```

下一步只需知道 `r` 和 `d`。保留原先的结果编号 `%3`，删除失去用途的 `%2`，就得到七状态扫描。

| 读入的字符 | 读入前 | 状态更新 | 新余数 |
| --- | ---: | --- | ---: |
| 9 | 0 | `(10×0 + 9) mod 7` | 2 |
| 8 | 2 | `(10×2 + 8) mod 7` | 0 |
| 7 | 0 | `(10×0 + 7) mod 7` | 0 |

[Optimize.hs](../src/OTLab/Optimize.hs) 还会考虑多项需求。若所有消费者只求余，可以独立扫描，或用最小公倍数共享一次扫描。若另一个消费者询问阈值，直接替换公共整数会破坏阈值的含义，因此分别专门化。阈值机跳过前导零，记录有效数字长度和目前的大小关系。移位有直接延迟、展平和复用较短延迟等选择。

## 4　计划如何使用六种原语

调度器从已经就绪的节点中选择下一批。`Serial` 取最早就绪者，`Latest` 取最后就绪者，`Together` 尝试合并同方向的独立扫描。每批之后立即求值所有能做的逐点操作，再丢弃以后用不到的列。

[Table.hs](../src/OTLab/Table.hs) 从初态出发遍历所有输入类和必要的邻域，发现后继状态，直到闭包稳定或触及上限。随后按输出和后继等价类反复细分，合并行为相同的状态。输出行得到局部编号，称为逻辑标签。此后的 [Plan](../src/OTLab/Primitive.hs) 不需要宿主闭包。

| 原语 | 语义 | 例子 |
| --- | --- | --- |
| `Scan` | 沿指定方向传递有限状态 | 累积余数，反向广播 |
| `Local` | 读取更新前的邻域或边界条件 | 判断是否还有下一位 |
| `Rewrite` | 收缩、按列捕获或展开带来源的片段 | `AA → A`，末位追加结果 |
| `Advance` | 给每个最终标签指定前进量 | 普通字符宽 600，隐藏槽宽 0 |
| `Offset` | 改变绘制位置 | 用点的高度画数字图 |
| `Attach` | 通过入口、出口锚点连接相邻字形 | 堆叠标记、连续连接 |

整串模 7 只需要三步。`S0 Scan` 计算前缀余数，`S1 Local` 隐藏有后继的位置，`S2 Advance` 安装静态宽度。逐位模 7 更简单，编译期已经知道每个输入字符应当画什么，只需要静态度量，顶层查找数为零。

## 5　优化器如何从计划得到查找

[Lower.hs](../src/OTLab/Lower.hs) 会分别尝试实现每个阶段和合并相邻阶段。同向扫描的状态可以做笛卡尔积，只保留探索到的状态。允许一次向未读侧看一位。若先前扫描也要为下一位计算预览，就从当前步结束时的状态试算下一位，只取输出，丢掉试算产生的状态。

查找原地更新字形。一个逻辑输出可能对应不同的继续状态。用 `G 标签 变体` 分配多个物理字形，令后续规则从已经写过的一侧恢复状态。下一趟必须接受前一趟产生的所有相关变体。这样，某处合并节省的一次查找也可能增加下游成本。

[Cover.hs](../src/OTLab/Cover.hs) 按真实入口给每条候选边计价，再做全局选路。整串模 7 的默认方案分别使用两次 GSUB6，分数为 `4562 + 2261 = 6823`。合成一次的分数为 `8278`。使用 `--objective passes` 可以观察另一个选择。`Advance` 在这两种方案中都写入 `hmtx`。

## 6　查找 IR 与字体之间的边界

`IR` 仅包含字符到初始字形的映射、字形度量与轮廓名、有序查找。`.otir` 是本原型可读回的文本格式。图节点、计划切分、计价模型和采样语料都不参与 IR 执行。`bindings` 在编译报告中保留从阶段到顶层查找的对应关系。

| 执行形式 | 字体编码 |
| --- | --- |
| `Single`、`Expand`、`Ligate` | GSUB 1、2、4 |
| `Capture`、`Chain`、`Reverse` | GSUB 5、6、8 |
| `Adjust`、`Connect` | GPOS 1、3 |
| `MarkAttach Base`、`MarkAttach Mark` | GPOS 4、6 |

布局写入器把需要的上下文动作分配给共享的辅助查找。一次顶层遍历可能调用多次辅助查找。查找类型和定位语义可对照 [GSUB 规范](https://learn.microsoft.com/en-us/typography/opentype/spec/gsub) 与 [GPOS 规范](https://learn.microsoft.com/en-us/typography/opentype/spec/gpos)。

[Font.hs](../src/OTLab/Font.hs) 写入原生 TrueType 字节，按最终分配的字形顺序生成轮廓、度量和布局表，然后计算校验和。[OpenType 字体文件规范](https://learn.microsoft.com/en-us/typography/opentype/spec/otff) 说明了表目录和校验和的格式。替换轮廓时可用 `compileWith (fontWith myRenderer)` 让自定义轮廓大小参与预算。

此实现限制在上述编码子集。模式匹配从原始输入开始，按照最长优先、同长保持声明顺序处理。锚点模型只覆盖连续连接，标记需零宽，连接字形的入口横坐标需为零，非末位的前进量需与出口横坐标一致。暂未用扩展查找解决 16 位偏移溢出，无法链接的路径会交回选路器。

## 7　如何定位行为差异

1. `observe` 给出原始语义，保留每个结果的来源、偏移和前进量。
2. `G.reference` 能单独运行改写后的图。两张图结果不同，先查图优化。
3. `G.interpret` 对计划做快照式解释。若这一层与源语义不同，查调度、有限化和输出物化。
4. `verify` 在每个实际覆盖边的出口解码字形，比较逻辑磁带和来源，最后比较可见结果。融合掉的内部阶段无需逐一对应物理缓冲区。
5. `make native` 用 HarfBuzz 对照最终字形编号、cluster、两个偏移和两个前进量。如果只有这一步失败，优先检查字体编码、游标和布局引擎行为。

下一篇讲[为什么优化器会主动选择多走一趟](OPTIMIZATION.md)。
