# OTLab · 用 Haskell 写能计算的字体

把 `987` 交给两份字体。第一份对每一位取模，排成 `210`。第二份把整串当作十进制整数，排成 `0`，因为 987 恰好是 7 的倍数。两份字体接收的文本完全一样。

**[离线试用 17 个程序](demo/index.html)**　·　[运行这几个 map](examples/Maps.hs)　·　[逐层串接编译器](examples/Walk.hs)　·　[看实测与选路](docs/OPTIMIZATION.md)

离线页面可直接打开，字体已经内嵌。先选“逐位取模”，把 `987` 改成 `14`，再切换到“整串取模”。前者显示 `14`，后者显示 `0`。网页只把输入原文交给排版器，复制出来仍是原文。

## 先回答一个问题，λ 里的 x 到底是什么

下面几行是可以替换的写法。`ds <- inputDigits` 得到一个图引用，代表未来输入的各位数字。`Digit` 在这一版是 `Int` 的别名。

```haskell
import OTLab
import qualified OTLab.Symbolic as E

-- 具体值。下面两行生成相同的图。
rs <- mapHost (\x -> x `mod` 7) ds
rs <- mapE (liftHost (\x -> x `mod` 7)) ds

-- 显式有限表。可以直接查看 casesOf cert。
let cert = certifyOn [0..9] (\x -> x `mod` 7)
rs <- mapE (tableE cert) ds

-- 符号。优化器能看见 Mod 7 节点。
rs <- mapE (\x -> x `E.mod` 7) ds
```

| 写法 | λ 中的 `x` | 编译器获得的信息 |
| --- | --- | --- |
| `mapHost f` 或 `mapE (liftHost f)` | `Int` | 一个可以调用的 Haskell 函数。构造有限表时会传入具体值 |
| `certifyOn [0..9] f` 后用 `tableE` | `Int` | 十行可读的输入输出关系。计划生成会检查能否覆盖所需的输入 |
| ``mapE (\x -> x `E.mod` 7)`` | `Term s 'Items Int` | 一次取模操作和常数 7。符号表达式在建图时展开 |

只对第一行的宿主函数体使用“黑盒”一词。它可以求值，图优化器无法从任意 Haskell 闭包中读出取模公式。`Prelude.mod` 无法直接用在 `Term` 上。`E.mod` 是库提供的符号运算，写作 `modE x 7` 也可以。

有限表只说明列出的输入对应哪些输出。哪怕代价语料只含 `0000`，去掉第 9 行也会让上面的数字程序编译失败。这里没有关于所有整数的代数证明。对于类型中自带有限域的值，还可以用 `certify`，例如 `certify (\r -> residue r == 0) :: Certificate (Residue 7) Bool`。

[Maps.hs](examples/Maps.hs) 验证了四种逐位写法在相同字体名下会生成逐字节相同的 TTF。离线页面里的不同程序各有自己的字体名。

## 整串取模为什么需要保留表达式

```haskell
import OTLab
import qualified OTLab.Symbolic as E

whole :: Program
whole = program $ do
  ds <- inputDigits
  n  <- decimal ds
  r  <- mapE (\x -> x `E.mod` 7) n
  y  <- mapHost (ink . show) r
  pure (results [y])

main :: IO ()
main = do
  job <- either fail pure (compile defaults whole)
  putStrLn (explain job)
  writeFont "Whole7.ttf" job
```

`n` 可以大到任意位数。图里出现了 `Mod 7 (Decimal ds)`，优化器就能把需求改写成以 0 为初值的扫描，每读一位 `d` 就令 `r' = (10*r + d) mod 7`。读入 `987` 时，余数依次为 `2、0、0`。末尾只保留最后一位结果。七个可能的余数足以表达全部历史。

若换成 ``r <- mapHost (\x -> x `mod` 7) n``，源解释器仍可以对给定文本求值。字体编译器会报告 `unbounded Decimal escapes`，因为任意输入长度下无法枚举整个 `Natural` 域。取模之后的 `mapHost (ink . show)` 则只需要处理七个值。

## 接口到字体的连接

| 层 | 负责的决定 | 对应代码 |
| --- | --- | --- |
| Monad 接口 | `do` 在建图时运行，`<-` 绑定带类型的引用 | [Language](src/OTLab/Language.hs) |
| 类型化计算图 | 保存依赖、形状和值类型，给出独立的整串语义 | [Graph](src/OTLab/Graph.hs) · [Reference](src/OTLab/Reference.hs) |
| 图优化 | 保留多种等价改写，包括独立余数、共享最小公倍数、阈值和延迟复用 | [Optimize](src/OTLab/Optimize.hs) |
| 计划 | 选择遍历顺序，计算哪些列还活着，把闭包求值成有限表 | [Schedule](src/OTLab/Schedule.hs) · [Plan](src/OTLab/Plan.hs) |
| 六种原语 | 区分局部读取、扫描、改写、宽度、偏移与锚点。每个计划阶段持有一个原语 | [Primitive](src/OTLab/Primitive.hs) |
| 查找优化 | 为连续阶段试做查找，根据入口字形、工作量和硬预算选择全局切分 | [Lower](src/OTLab/Lower.hs) · [Cover](src/OTLab/Cover.hs) |
| 查找 IR | 用有序规则、实际游标和字形度量执行。能单独保存与读回 | [Lookup](src/OTLab/Lookup.hs) · [Machine](src/OTLab/Machine.hs) |
| 字体 | 用 Haskell 写入轮廓、度量、GSUB、GPOS 等表，检查偏移和实际字节数 | [Font](src/OTLab/Font.hs) |

[逐层走读](docs/PIPELINE.md) 说明每层获得什么信息、能做哪些优化，以及怎样用 `verify` 定位差异。要直接读代码，可以从 [Walk.hs](examples/Walk.hs) 开始。它只使用公开接口，手动串接一条完整路径，最后和 `compile defaults` 比较字体。

## 运行

核心依赖 GHC 自带的常用包，无需 Python、字体工具或网络。已经用 GHC 9.10.3 和 9.14.1 运行。下列命令从本目录执行。

```sh
runghc -isrc examples/Maps.hs
runghc -isrc examples/Walk.hs
runghc -isrc examples/Checks.hs

make
.build/otlab-hs list
.build/otlab-hs trace number7 987
.build/otlab-hs build preview --objective passes
.build/otlab-hs run-ir build/preview.otir 10110
.build/otlab-hs link build/preview.otir build/again.ttf "OTLab preview"
cmp build/preview.ttf build/again.ttf
```

`build` 生成 `.ttf`、`.otir` 和含执行轨迹的 `.txt`。`trace` 的文本用于执行示例。要控制计价输入，另传 `--input 10110`，可重复指定。`make demo` 重新生成 [demo](demo/) 中的字体、报告和离线页面。

```sh
make test       # 源、计划、查找 IR、计价、链接和既有样例
make reject     # 四个必须被 GHC 拒绝的程序
make stress     # 单独跑 40 步查找优化，内存用量较大
make native     # 另需 HarfBuzz 开发文件、pkg-config 和 hsc2hs
make calibrate  # 可选，在 build/ 生成本机成对计时和系数
make race       # 可选，比较候选的真实排版耗时
```

也可用 Cabal。`cabal build all` 和 `cabal test` 默认只使用纯 Haskell 路径。`cabal test -fharfbuzz` 启用真实排版，`cabal build all -fharfbuzz` 一并生成计时工具。

## 实验范围

- 支持一个共享的非空、可打印 ASCII 输入流，按从左到右的单个排版段处理。过滤会留下不可见、零宽的物理槽位。编辑器或浏览器若把输入拆段，状态随之重置。
- 计划生成会探索有限的抽象输入组合。宿主回调要在这些组合上有定义，`Ord` 和 `Monoid` 实例需满足各自的定律。任意递归、任意大整数消费者、无界栈暂不支持。
- 预置轮廓适合数字、拉丁字母、少量符号和标记。可以通过 `compileWith (fontWith myRenderer)` 替换。后端覆盖的编码和未支持的情形列在[走读](docs/PIPELINE.md)中。
- 优化器只在生成的候选空间内搜索。默认工作量是相对分数，换机器后可重新标定。当前原型有状态数、转换格、融合长度和尝试路径数上限。
- [验证记录](docs/OPTIMIZATION.md) 包含 47 个程序、284 组参考样例、8190 个二进制串和真实引擎复核。样例通过只覆盖这些观察，尚无全语言正确性证明。
