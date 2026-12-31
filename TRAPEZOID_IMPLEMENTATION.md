# Trapezoid SpinalHDL 实现说明

本文档说明当前工程如何对应 Trapezoid 论文中的计算阵列，以及当前 RTL 仿真可以证明什么、不能证明什么。文档中的“周期”均指仿真时钟周期，不等同于论文图表中的归一化性能数字。

**2026-12-22 Unified medium 的内部 Beneš 路径启用折叠 MFIU、32 路分批求解和 4+5+4 交换流水。** 实现、缩比周期与复现命令见 9.11。

**2026-12-21 新增 Unified medium 完整系统配置。** 与已有外部调度 medium datapath 独立，使用 16×128 INT8、maxFibers=4、16-word PE 输入/输出、16-bit 坐标及 1 MiB/512-bit cache，复用四模式共享调度器。候选参数、生成验证与 U250 AXI/DDR/PCIe 接入边界见 9.10；下文先前“Unified 不支持 medium”的表述为历史状态。

**2026-12-07 当前分支为 `optimize/crossbar-distribution`，从 v0.97（`eb43179`）新建。** 默认 PE 改用 A/B 直接多播 crossbar，移除主路径上的 Beneš 求解等待、控制缓存及 switch fabric。`useBenesDistribution=true` / `--distribution=benes` 只作为独立生成的对照配置；一个 PE 不同时实例化两种分发网络。历史 Beneš 结构和周期表仍保留，当前变体的实现、对照方法及测量结果见 9.5。它是面向部署的架构实验，不代表论文 Beneš 结构的等价门级复现。

**2026-12-10 新增外部调度数据通路。** 在 v0.98（`f9d9e9a`）上增加独立 `TrapezoidDatapath`，不改动原完整系统：直接提供 PE 命令/响应、MRN 配置/temporal、buffer 和 cache/refill 接口，调度由外部完成。新生成器默认 **small + DSP 提示 + 完整 Beneš PE**，区别于原 Unified 生成器的默认 Crossbar、DSP=false。硬件边界、生成/综合命令和回放周期见 9.6。

**2026-12-13 新增 medium 外部调度数据通路。** `--scale=medium` 为 **16 PE rows × 128 MAC/row、fiberWidth=128、Crossbar**；INT8/32-bit accumulator、8-bit coordinate、maxFibers=2、local buffer 和 cache 单体配置沿用 small。medium 默认 DSP 提示仍为 true；原 small 默认配置不改。配置差异、FIFO 分片及验证见 9.7。

**2026-12-14 新增 medium external-benes 变体。** 保留 PL 内 MFIU、A/B Beneš 交换网络，将控制字生成移到外部；每行 120 条乘法 lane 提示 DSP、8 条强制 LUT。该变体独立生成，原 medium Crossbar 默认值和发布目录保留。接口与验证边界见 9.8。

**2026-12-15 medium 默认采用静态 MRN 配置。** 新增 `programmableMrn` 编译期开关；medium 默认为 false，直接使用内置 IP/OrderedMerge policy，移除动态 control store。保留原流水和 temporal 节点复用；编程端口维持接口但写入无效。需要动态配置时显式加 `--programmable-mrn=true`。small/其他配置默认仍为 true，详见 9.9；9.7/9.8 的测量及哈希是此前动态版本的历史记录。

2026-12-02 当前工作以 `d28a8bf`（v0.92）为基线，位于 `optimize/v0.92-area` 分支；原 v0.94 保留在 `main`，未改写历史。每行恢复 A/B 两个并行 Beneš 求解器，保留 v0.94 单个求解器内部的常量布局、固定切片和四路简化，没有恢复共享求解器的串行等待。以下历史测试表仍注明各自测量日期；本轮保持周期的面积优化、验证边界和 FPGA 综合入口见 9.2。

## 1. 实现范围和术语

当前工程包含两层：

1. **计算层**：以 `TrapezoidPERow` 为核心，完成多 fiber 交叉、操作数分发、乘法、带坐标的分段归约和结果输出。
2. **系统层**：提供 TrIP/Gustavson 前端、tile/matrix 控制器、banked cache、DMA/CSR 描述符边界和最终 C 写响应。

论文没有公开完整的 ISA、DMA 协议、cache 一致性协议和所有调度器细节。因此，当前工程是“论文数据流和 PE row 结构的可综合实现 + 明确的系统级仿真模型”，不是论文作者内部 RTL 的逐门复刻。

### Mode 与稀疏度

四个 mode 由调用方显式选择：

- `DenseIp`：稠密 inner-product 快速路径；
- `TrIp`：稀疏 inner-product；
- `TrGt`：Gustavson，A 驻留、按 B column 处理；
- `TrGs`：Gustavson，A 广播、按 B cache line 处理。

硬件不会根据稀疏度自动改 mode。论文中的 `HS * HS`、`HS * MS/D`、`MS * MS/D`、`D * D` 是调度策略的推荐场景，而不是硬件的输入限制。本工程测试会故意让所有 mode 运行所有类别，以便观察实现差异；这与论文只选择推荐 mode 比较的图表口径不同。

## 2. Config

### 2.1 `TrapezoidConfig`

配置定义在 `src/main/scala/trapezoid/TrapezoidConfig.scala`。主要参数如下：

| 参数 | 作用 | 当前 paper 配置 |
| --- | --- | ---: |
| `dataWidth` | 输入值和乘法操作数位宽 | 32 |
| `accumulatorWidth` | 乘法结果、部分和及最终和位宽 | 72 |
| `coordinateWidth` | 行列/K 坐标位宽 | 16 |
| `fiberWidth` | 一个 fiber 的最大坐标数 | 128 |
| `maxFibers` | 一个命令最多携带的 A/B fiber 数 | 4 |
| `macLanes` | 一个 PE row 的乘法 lane 数 | 128 |
| `cacheLineWords` | B cache line 或输入 line 的 word 数 | 16 |
| `outputLanes` | 一个响应可携带的结果槽数 | 16 |
| `peRows` | 阵列中的 PE row 数 | 128 |
| `localBanks` | 本地 buffer 的 bank 数 | 4 |
| `localWordsPerBank` | 每个 bank 每条 line 的 word 数 | 4 |
| `localDepthPerBank` | 每个 bank 的 line 深度 | 128 |
| `responseFifoDepth` | PE row 响应 FIFO 深度 | 2 |
| `useBenesDistribution` | elaboration 时选择分发架构；false 为 crossbar，true 为 Beneš 对照 | false |

当前 `TrapezoidConfig.paper` 是 32-bit 整数操作数和 72-bit 整数累加器配置，不是 IEEE FP32 浮点实现。论文规模的“规模”主要指 `128 PE rows x 128 MAC lanes`、128-wide fiber 和 16-word line；数据类型和数值格式仍需要单独与论文实验平台确认。

### 2.2 预定义配置和 benchmark 配置

`TrapezoidConfig.small` 适合快速生成 RTL，但 benchmark 可以为了缩短 Verilator 编译时间使用自己的配置。两者不要混淆：

| 用途 | 规模 | 关键配置 |
| --- | --- | --- |
| `TrapezoidConfig.small` | 通用小配置 | 4 rows，16 MAC/row，16-bit input |
| `EndToEndCycleSimulation` | 小规模完整系统 | 16x16 tile，4 rows，16 MAC/row，8-bit input，4 clusters x 2 banks |
| `EndToEndCycleSimulation --scale=scaled-paper` | 论文宽度单 row 端到端 | 128x128 matrix，1 row，128 MAC/row，32-bit input，4 clusters x 2 banks |
| `PaperSinglePERowCycleSimulation` | 论文规模单 row | 128x128 logical tile，1 row，128 MAC/row，`TrapezoidConfig.paper` |
| full paper array | 论文规模完整阵列 | 128 rows，128 MAC/row，当前生成/编译资源消耗很大 |

`CacheConfig.paper(...)` 和 paper-scale end-to-end profile 的 global cache 参数已对齐论文 Table I 的主要容量结构：4 clusters、每 cluster 32 banks、每 bank 128 sets x 16 ways、每 line 16 x 32-bit words（64 B）。总容量为：

```text
4 clusters x 32 banks x 128 sets x 16 ways x 64 B = 16 MB
```

默认小规模 `EndToEndCycleSimulation` 仍使用 1-way cache，以控制 RTL 和 Verilator 编译规模；它不是 paper cache 的缩容等比例模型。本轮 small profile 额外启用每 bank 2 个 MSHR 和 2 个 refill channel，测试 driver 会按 channel 分发请求并按 channel 接收响应。`scaled-paper` 保留论文的 128 MAC/row、128-wide fiber、32-bit word 和 64 B cache line，但只实例化一个 PE row，并使用 4 clusters x 2 banks、32 KiB、direct-mapped cache。它用于在可承受资源下观察论文宽 PE row 的端到端行为，不等于 128-row/16 MB paper system。

系统级 `EndToEndSystemConfig.writeOutstandingDepth` 控制 C DMA 最多在飞的有序写请求数，默认是 16。当前响应接口按单一 AXI ID 的语义要求 write responses 保持请求顺序。这个参数不改变计算结果，只决定写回能否隐藏 response latency。

### 2.3 派生容量

- `distributionWidth = macLanes`；paper 配置为 128。
- `macLanesPerSubrow = macLanes / localBanks`；paper 配置为 32。
- `mrnReductionLevels = log2(distributionWidth)`；paper 配置为 7。
- `pePipelineStages = 3 + mrnReductionLevels + responseFifoDepth`；paper 参数值为 12。三个固定 stage 对应 compact path 的 descriptor、route 和 MAC；paper-width command 另外使用两级宽 descriptor elasticity。MRN 第 0 级直接捕获 MAC 输出，不再另设 ingress register。这个参数用于基线延迟和计数器容量，不等于 7.2 的首 command 到末 response 总周期。
- `maxFibers` 必须不超过 4，`macLanes` 必须至少为 `maxFibers^2`，并且能被 4 个 local bank 整除。
- `outputLanes` 不等于 MAC lane 数。paper 中它为 16，用于输出槽和 cache-line 结果；128 个 MAC 的中间乘积经过 MRN 后可能输出少于或等于 16 个 segment tail。

## 3. 总体架构

当前系统的逻辑路径如下：

```text
descriptor / CSR
      |
      +-- A/B fiber loader and DMA read requests
      |
      +-- TrIpMatrixController / GustavsonFrontends
                 |
                 +-- mode-specific command Stream
                              |
                       TrapezoidPERow array
                       (MFIU -> distribution -> MAC -> MRN)
                              |
               local buffer / Gustavson accumulator / response FIFO
                              |
                 result arbitration and C write DMA response
```

`UnifiedEndToEndSystem` 在系统级仿真中把描述符接收、CSR 状态、A/B 读 DMA、clustered cache、计算阵列、结果背压和最终 C 写响应串起来。它不是一个真实 AXI/HBM 控制器：DMA 和 cache 延迟是可配置的 RTL 模型，写回只验证 C 写响应边界和数据完整性。

默认 `Unified` profile 只实例化一个 `ModeSharedTileController`。TrIP、TrGT 和 TrGS 前端都把命令送入这一套共享阵列；每个物理 row 只有一个 `TrapezoidPERow` 和一套共享 local SRAM/FIFO storage。mode ownership 在 tile/row 边界切换，不能同时由两种 mode 占用同一 row。`IpOnly`、`TrGtOnly`、`TrGsOnly` profile 仅用于 paper-scale 编译资源受限时的专用测试，不代表统一芯片中复制了三套阵列。

### 3.1 两条前端路径

- `TrIpTileController` / `TrIpMatrixController` 处理 bitmask、compressed values 和多 A/B fiber 的 TrIP 数据流，并生成 `TripCommand`。
- `GustavsonFrontends` / `GustavsonTileEngine` 处理驻留 A 元素和流式 B 元素，并生成 `GustavsonCommand`，分别服务 `TrGt` 和 `TrGs`。

两个前端最终都通过 PE row 的统一命令/响应边界连接到计算层。前端负责 tile 划分、命令数量、缓存访问和跨命令累加；PE row 只负责当前命令能够看到的数据。

### 3.2 PE row 与完整阵列的关系

`GustavsonTileEngine`、`TrIpTileController` 和 `UnifiedEndToEndSystem` 不属于单个 `TrapezoidPERow`。它们是 PE row 上游的调度/封装层：

```text
matrix controller / Gustavson engine
       -> many TrapezoidPERow instances
       -> tile result / matrix writeback
```

因此，单 PE row 测试可以验证真实 `TrapezoidPERow`，但不能代表 128-row 阵列的 inter-row load balance、NoC/广播、全局 cache 冲突和结果合并。

### 3.3 外部调度版本：`TrapezoidDatapath`

新顶层与完整系统并列，small 直接实例化四个完整 `TrapezoidPERow`、四个 `BankedLocalBuffer` 和一个 `ClusteredReadCache`。它不连接 PE、buffer 和 cache 的数据路径，外部负责取数、发命令、分配 bank/address、提交 temporal merge、捕获结果。各模块之间没有隐藏 scheduler 或新增队列。

```text
                 外部 mapper / replay / host（不综合进此顶层）
                  │            │                │
       command / response  LocalBufferBus    cache request / response
                  │            │                │
             4 × PE row    4 × local buffer   clustered cache
                  │                             │
     mrnProgram + temporal MRN          2 × refill request / response
                  │                             │
                 外部控制与数据搬运服务（不在硬件内自动串联）
```

`UnifiedEndToEndSystem` 继续保留 descriptor、CSR/DMA 前端、tile/row scheduler 和写回，作为完整系统基线；新顶层是可综合的部件边界，不是可以直接接 AXI/PCIe 就自行计算矩阵的 kernel。接口含义、外部职责和计时口径见 9.6。

## 4. 重要硬件模块

### 4.1 PEROW：`TrapezoidPERow`

源文件：`src/main/scala/trapezoid/TrapezoidPERow.scala`。

PE row 的主要流水阶段为：

```text
descriptor FIFO
  -> MFIU / dense fast path
  -> request/response Benes control / A-B distribution
  -> multiplier lanes
  -> mode-specific coordinate ordering
  -> N-1-node augmented MRN reduction
  -> response FIFO
```

paper-width command 约 43 Kbit，SpinalHDL 1.7 无法把它压成一个超宽 FIFO RAM word，因此 descriptor FIFO 使用两个串联的 elastic register stage；较小配置继续使用 `StreamFifoLowLatency`。当前 descriptor 在 A/B 路由准备期间保持在 FIFO 头部；两路求解器在各自请求握手时锁存 metadata，PE row 用独立的 sent/result-valid 状态和结果寄存器保存两路控制字。通用路径不再使用旧的 metadata FIFO 和两路 2-entry control FIFO。

12-02 的较小配置使用 `PERowCommandFifo`：公共头独立保留，TrIP/Gustavson operand 用 mode 标识复用同一段 Bits。small 为 `7+max(324,516)=523` bit，旧记录为 847 bit；FIFO 仍深 4、latency 1、异步读，没有在打包/解包处加寄存器。两种 operand 视图在出口组合解包，当前 mode 不使用的视图不应被消费者观察；双 FIFO 与完整 PE 对照测试专门给未使用分支填入随机数据。paper 的两级宽寄存入口保持原样。

输入命令通过 `valid/ready` 进入，输出通过 `valid/ready` 返回。响应包括结果坐标、累加值、结果数量、effectual MAC 数、动态列数和 overflow 状态。

`DenseIp` 且输入恰好是一个完整 A fiber 和一个完整 B fiber 时走固定 lane 的 dense fast path；其它情况走稀疏 TrIP 路径。动态 B-column packing 已移到 `TrIpTileController`：每个活动 PE row 先独立计算可容纳的 B-column prefix，array scheduler 再取所有活动 row 的最小值，也就是由最大 effectual-MAC row 决定本轮全局列数。PE row 不再自行改变 array-level packing 决策。`TrGt`、`TrGs` 使用相同乘法阵列，但采用不同的 A/B 驻留和跨命令 merge 方式。

当前 PE row 没有独立的 clear 端口。跨 workload 测试通过完整 drain 响应来形成边界；完整系统中的 tile 控制器负责在正确的 tile/row 边界开始新的累加。

### 4.2 MFIU：`MultiFiberIntersection`

源文件：`src/main/scala/trapezoid/MultiFiberIntersection.scala`。

MFIU 面向最多 4 个 A fiber 和 4 个 B fiber：

1. 对每一对 A/B bitmask 做 coordinate intersection；
2. 为每个匹配位置生成 effectual multiplication candidate；
3. 计算该值在 compressed values 中的索引；
4. 生成 A/B fiber 号、K coordinate、value index 和 distribution source index；
5. 通过稳定 compaction 将候选送入连续 MAC lane；
6. 独立报告完整 effectual MAC 数和 `overflow`。

候选数量超过一条 PE row 的容量时，当前 PE row 不静默截断结果，而是让上游减少列数或拆分命令。MFIU 的交叉/压缩是功能上的 sparse intersection；它不等于 cache，也不负责跨命令的 C 累加。

### 4.3 Multiplier

当前没有单独名为 `Multiplier` 的顶层 Scala 组件。乘法器阵列在 `TrapezoidPERow` 的 MAC stage 中生成：每个 lane 读取一个 A distribution source 和一个 B distribution source，只有 route valid 时进行乘法，否则送入零值。

因此，乘法器的数量由 `macLanes` 决定。paper 配置每个 PE row 有 128 个并行乘法 lane。乘法结果先扩展到 `accumulatorWidth`，再进入带坐标的 reduction network。

### 4.4 Distribution network

本分支默认使用两份 `OperandDistributionNetwork`，分别处理 A 和 B。MFIU 的 `aSourceIndex/bSourceIndex` 直接控制每个 MAC 输出的平衡选择树：所有输出独立选择，可重复选择同一输入，构成完整多播 crossbar。无须先求解各级开关控制字；路由准备等待为零，仍保留原来的一拍 route FIFO。源有效性错误和 MFIU 容量溢出继续返回 overflow；不再存在 Beneš 多播拓扑无解。下面 Beneš 描述仅适用于显式开启的对照配置，具体命令及验证见 9.5。

PE row 中有独立的 A、B 两个 `OperandDistributionNetwork`。MFIU 输出的是“哪个 source 参与哪个乘法”的索引；distribution network 把 source value 多播到对应 MAC lane。

TrIP 主路径保留独立的 A/B `BenesDistributionFabric`，其物理连线、每个输出独立选择的 multicast 能力和控制字位序没有变化。MFIU 输出 `routeValid + sourceIndex` metadata。small 和 paper-width 的通用路径使用支持回溯的多周期 `BenesRouteControlGenerator`；`PipelinedBenesRouteControlGenerator` 仅保留为宽配置的兼容模块名，不代表固定深度、II=1 的通用 solver。2026-11-26 的性能优化将组合式 `RestrictedBenesRouteControlGenerator` 接入所有宽度：A/B 各自识别广播或 spread pattern，各自选择快路径、控制缓存或通用求解器，不再要求两侧同时属于同一种路径。快路径直接生成驱动真实 Beneš fabric 的控制字；它没有以选择树代替数据网络。旧 `PipelinedRestrictedBenesRouteControlGenerator` 保留供独立流水接口测试，PE row 不再为识别出的规则路由支付其 token pipeline 延迟。

通用控制 RTL 位于 `src/main/resources/rtl/TrapezoidBenesRouteControl.sv`，不再包含运行时递归 task。状态机使用 `log2(macLanes)` 层寄存器栈，按深度优先顺序处理上、下子网：`INITIALIZE -> COLOR_GRAPH -> BUILD_CHILDREN -> PUSH_LOWER -> RETURN_SUCCESS`。每个 frame 保存 valid/source、控制字位置（16-lane 用 3-bit node ID，其他宽度用基址）、base color、component ID/count、component flip、下子网请求及返回阶段。16-lane 的宽度/控制布局按 depth 常量选择，写入固定切片，避免动态控制字位置和全字宽移位。图边仍表示 output pair 的不同源冲突和 input pair 两侧源的冲突；染色过程中发现奇环会返回父 frame。

每次完整搜索以 `actualColor = baseColor XOR componentFlip[componentId]` 生成上下子网。固定第一个连通分量不翻转，枚举其余分量的方向；任意子网失败时进入 `RETRY_ORIENTATION`，只有当前 frame 的所有方向都失败，才向父 frame 返回失败。全局控制字按各 frame 的固定基址写入，成功的上子网控制在下子网求解期间保留。16 路布局仍为 `[15:0] first / [55:16] upper / [95:56] lower / [111:96] last`；128 路仍输出 13 级 fabric 的完整控制字。

通用求解器还做了四项与数据类别无关的优化：空子网直接返回，其未使用的控制位不影响任何有效输出；4 路子网共享 6 条冲突边检查 8 个候选颜色，按原来的最小合法颜色策略选择，再只译码一次三层 switch 控制，不继续入栈，四路全部 mapping/valid mask 由穷举 RTL 测试覆盖；较大子网若只请求同一个源，直接生成广播控制，并只覆盖该子网控制区域；对于不超过 16 lane 的 solver，先检查按输出奇偶分配上下子网的方向是否满足本级冲突约束，合法则直接尝试子网，子网失败后重新进行完整分量染色和方向枚举。播种新分量时同时展开种子的一跳邻居，减少一个遍历周期。以上快路径均没有把失败当成无解，也没有取消回溯；较大 solver 的通用图遍历仍按状态机执行。

`start.valid && start.ready` 锁存请求，求解期间不依赖外部输入继续保持。成功与确认无解都会产生一次 `result`；`result.valid && !result.ready` 时控制字和 routable 保持稳定。全 invalid 请求视为无约束、可路由。求解器不设置会把“尚未搜索完成”误报为“无解”的固定超时；最坏方向搜索可能随分量数指数增长，因此通用路径既不是固定 7 cycle，也不是 II=1。

PE row 用 `aSent/bSent` 分别防止重复发射，用 `aResultValid/bResultValid` 分别保留已完成结果；一侧走快路径或命中缓存时，另一侧可以单独搜索。两路控制可用后才释放命令：任一路 `routable=false` 时，当前命令携带 `overflow=true` 返回、结果数为 0、MAC lane 无效，并消费两路结果，后续命令继续执行。控制缓存保持每侧 4 项，A/B 独立匹配和替换，不再用 A+B 联合 key。若缓存记录覆盖当前全部有效 lane，且这些 lane 的 source index 一致，即可复用，因此长路由也能服务兼容的短前缀；不能将未覆盖的新 lane 误当成 cache hit。只有成功 command 的通用结果会入缓存；`endOfTile` 同时清空两侧。超过 MAC 容量的 MFIU 请求直接返回 overflow。DenseIP 完整单 A/B fiber、空交集和 Gustavson 模式仍旁路通用求解器。

必须区分“有解但没有搜索完成”和“真实无解”：Beneš 支持任意排列，不代表一次传输支持任意多播映射。MFIU 的有效乘法数不超过 `macLanes`，只能保证容量，不能保证 A/B 两侧都可路由。例如 16-lane B 请求 `[4,6,8,12,3,0,2,6,10,14,1,3]`（其余 lane 无效）确实不可路由；求解器应返回失败，由调度器拆批，不能伪造成功控制字。

`TrIpTileController.Collect` 现在先汇总所有 PE 的 `overflow`，再决定是否进入 `Scatter`。任意 PE 失败，本批所有 PE 的响应一起退休且均不写 local buffer，也不更新 `resultValid`；保持当前 K tile、`bBase`、`aOffset` 和原 `groupSize`，按以下顺序重发：

```text
多 A × 多 B 失败 → 原 A group × 单 B
单 B 仍失败      → 逐个 A × 当前单 B
单 A/单 B 仍失败 → done=1、unsupportedMode=1，终止本 tile
```

单 A 重试仅屏蔽其他 A fiber 的 `valid`，保留原 fiber 槽位，因此 `destinationBank` 和输出行标签不变。完成原 A group 的全部单 A 子任务后，才按实际成功的 `batchColumns` 推进 B；不会重置 `bBase`、重算先前已经提交的列，或跳过原失败批次剩余的列。失败前已经成功提交的其他批次不重放。正常可路由批次继续使用多列打包，DenseIP 的 sparse fallback 同样受到保护。

最终失败会关闭 K 累加序列并清除本 tile 的 `resultValid`；现有 matrix controller 的错误路径继续将错误传到 `UnifiedEndToEndSystem.io.error`。调用方必须把 `done && error` 视为失败，不能使用任务可能已写出的其他 tile。这里复用名为 `unsupportedMode` 的旧 tile 错误接口，不表示这次一定是 mode 非法；PS 软件寄存器仍需板级 wrapper 对接。tile 级 `io.routeRetryCount` 统计本 K tile 因 overflow 缩小批次的次数，`start`/`clear` 清零；它不统计成功子任务数，也不是端到端周期计数。

`clear` 中止在途命令时，`AbortDrain` 也等待全部 PE 响应到齐后才统一握手。不能提前消费较快 PE 的响应，否则不同路由延迟下可能永远等不到 `allResponsesValid`。

`BenesPerformanceCounters` 通过 PE row、`ModeSharedTileController` 和 Unified 顶层公开：每侧 fast route、cache hit、search 次数、search cycle、backtrack 次数，以及 route command 和 prepare cycle。search cycle 仅统计 solver 执行，不包含输出响应等待；backtrack 包括快速方向试探失败后恢复完整搜索，以及分量翻转重试。每个成功的非空 route command，在每侧只计入 fast/cache/search 中的一类。`EndToEndCycleSimulation` 输出每个 workload 的计数增量，并跨 PE row 求和；这些 occupancy 总量会包含并行 row 的重叠时间，不能直接相加得到顶层端到端周期。mode-specialized、非 Unified 的顶层暂不提供这组统计，benchmark 不打印其零占位。

回归入口为 `sbt -batch 'testOnly trapezoid.BenesDistributionFabricSpec trapezoid.TrapezoidPERowSpec'`。覆盖四路所有 mapping/valid mask、所有未溢出的 small MFIU mask、16 路回溯反例、不可路由响应及恢复、随机 permutation/由真实 switch controls 构造的 multicast、响应背压、求解中复位、128 路完整 fabric，以及 PE 命令/tag/operand 对齐和单侧失败注入。另验证 16/128 路广播和 masked-spread 快路径的真实 fabric 输出，16/32-lane PE 的单侧搜索、warm cache、短前缀复用及 endOfTile 失效。定向 MFIU 反例为 `A masks=[224,206,18,34]`、`B masks=[160,33,198,1]`，8-wide fiber、16 MAC、14 个有效乘法，最终应产生 9 个坐标结果。Vivado 综合、时序、面积和功耗尚需目标平台工具验证。

### 4.5 Reduction tree 和 MRN

这两个概念需要区分：

- **Reduction tree** 是结构：多级 radix-2 pipeline，把多个乘积合并成较少的部分和。
- **MRN** 是带矩阵坐标语义的 reduction policy：节点比较左右 entry 的 `(row,column)`，坐标相同才相加，否则通过 level 内路由保留两个结果。

PE row 在 MAC 后为不同 mode 组织结果：

- `DenseIp`/`TrIp` 使用 triplet coordinate 顺序；
- `TrGs` 做稳定的 valid compaction，并检查 column/coordinate 顺序；
- `TrGt` 保留四个 local-bank source head 的原始位置，不再通过 `trGtRank/trGtSorted` 做独立的 MAC 后全局排序；状态化 radix-K spatial MRN 在 MRN 边界内选择最小 head、合并同坐标 head，并只推进获胜 source。

之后输入显式的 ready/valid `DualModeMrnTree`。当前空间路径已从 segmented Hillis-Steele prefix scan 改成 `N-1` 个 augmented-tree arithmetic node。第 `l` 级包含 `N / 2^(l+1)` 个节点；每个节点接收两个已压紧、按坐标有序的子树列表，只比较左列表 tail 与右列表 head。坐标相同就用该节点归约一次并删除重复 head；坐标不同则由 level 内路由拼接两个列表。各级节点数之和为 `N/2 + N/4 + ... + 1 = N-1`。默认 16-lane PE row 从旧 prefix scan 的 49 个空间 cell 降为 15 个；paper 128-lane PE row 从 769 个降为 127 个。

2026-11-07 进一步删除了每个输出位置上的 `leftEntries(dynamicIndex)` / `rightEntries(dynamicIndex)` 宽选择树，以及用于寻找 left boundary 的局部平衡 tail selector。每条有效 subtree link 现在显式携带 `{count, head, tail}`；node 直接读取上一层左 child 的 `tail` 和右 child 的 `head`，归约后同步更新新的 head/tail metadata。metadata 接口不再在每一级都保留固定 `macLanes` 个槽位：入口为 `N` 条 link，第 0 级输出 `N/2`，之后依次为 `N/4 ... 1`，每一级的 `Vec` 长度恰好等于该级实际 subtree link 数。每个 arithmetic node 独立生成动态的 `leftCount`、`rightCount`、`reduceBoundary`、`rightShift` 和 `outputCount`。右 child 只经过固定距离为 `1,2,4,...` 的 level-local 2:1 switch stages，每级 switch 只读取 `rightShift` 的一个 bit；相等的 right head 在入口失效，其余 entries 被路由到 left list 之后。这样 boundary value/coordinate 沿规则 node-to-node link 逐级传递，不再从完整 child list 中重新搜索，也不再依赖综合器裁剪每一级无效的 metadata 槽位。

12-02 仅精简可重建的 metadata：保留 head/tail 的坐标、值、destination bank/word；边界 valid 由 `count != 0` 产生，删掉未消费的边界 `segmentStart`，并让 control memory 直接使用 `reduction.mrnProfile`，不再寄存第二份 profile。count 按该 link 的实际 subtree capacity 编码，16-lane 的四级输出分别为 2/3/4/5 bit，入口每叶为 1 bit；求和前显式扩展，根节点仍能表示 0..16。没有关闭 programming port、改变 routeShift、删减 arithmetic node 或增加搜索 head/tail 的逻辑，四级 elastic register 和 temporal 仲裁不变。

12-04 的面积优化将每个 node 的右侧数据路由改为 `MrnRightChildRoute`：宽度为 `2C` 的子树只有 `C` 个不同的 right-child 数据源，先在 `C` 条 lane 上按 shift 低位循环路由，再用共享阈值译码屏蔽越界输出。它实现与原来的 `[C 个零, C 个右数据]` 左移完全相同的结果，包含任意合法 mapper shift；没有限制为自然 compact shift。细节及验证见 9.4，四级/七级 elastic register、`N-1` 算术 node 和 temporal 仲裁保持不变。

空间 node policy 也与数据比较分离。mapper/controller 选择的 `TrapezoidDataflow` 在 MRN 入口先转换成 `SpatialMrnProfile.IpReduction` 或 `OrderedMerge`，并作为 `mrnProfile` 随 `PERowReductionPayload` 穿过共享 MRN，而不是在树入口再次从 mode 猜测。每一级 `SpatialMrnControlMemory` 按 global node ID 为每个物理 node 保存两个 profile word，并输出独立的 `SpatialMrnNodeConfig`。配置字段现在包括 `mode`、`reduceOnEqual`、`checkOrdered`、`subtreeBase/subtreeLength`、`routeMode/routeShift` 和 `temporalEnable/temporalOwner`。`SpatialMrnControlWrite` 提供串行 programming port；该端口已经从 `DualModeMrnTree` 提升到 `TrapezoidPERow`、`ModeSharedTileController` 和 `UnifiedEndToEndSystem`，因此系统控制面可以按 `profile + level + node` 写入 layer 配置。

control store 使用每物理 node、每 profile 一份的分布式配置寄存器，而不是一个带 `N-1` 个异步读口的集中 RAM；执行时所有 node 可同时读取自己的静态 word，编程时每拍更新一个地址。尚未写入的 word 通过 `programmedValid` 选择原来的 IP/ordered-merge 默认配置，因此现有测试和启动流程保持兼容。`nodeMode` 现在实际参与空间节点选择：`IpReduce` 和 `OrderedMerge` 共用同一个 arithmetic node，但只有 `OrderedMerge` 节点执行有序性检查；`reduceOnEqual` 决定是否在相等边界执行一次加法并删除重复 head。编程配置只能启停与该 node 固定物理范围一致的 subtree；`subtreeBase` 不匹配、`subtreeLength` 不是 0 或物理 capacity、route shift 越界、非法 route mode、以及 temporal owner 与物理端口不匹配都会汇入 response `overflow`。这建立了 mapper 配置和硬件拓扑之间的可检查边界，但还不能重新连接任意 child 或把任意 temporal port 动态接到任意 node。坐标是否相同仍必须由 comparator 在运行时判断，因为这是稀疏数据相关事件，不能由 mapper 静态决定。

树仍只有 `log2(macLanes)` 个 `DualModeMrnLevel`，paper 配置正好是 7 级；每级末端保留一个 elastic register，所以 command 可见 latency、II=1 和 ready/valid backpressure 边界不变。第 0 级直接接收 MAC-stage 输出，没有额外全宽 ingress register。最后一级得到压紧且每个坐标唯一的结果列表，再形成响应中的 `(row,column,value)`。8-lane 定向测试使用前 6 项同坐标、后 2 项另一坐标，验证同一 segment 能跨 2-lane/4-lane 子树边界归约为 `21`，第二个 segment 独立归约为 `15`。

IP operation 使用这棵 augmented tree 做坐标归约。四种 mode 在 PE row 中只实例化一个 `DualModeRadixKMrnTree`：`DenseIp`、`TrIp` 和 `TrGs` 直接进入共享的 augmented tree，`TrGt` 则由同一模块内部的 mode policy 保存四个 source head，以平衡 radix-4 comparator tree 每周期选最小坐标，同坐标 source 在同一个 MRN decision 中累加，并在 decision 后清除对应 head。TrGT 的 radix-K head merge 是共享 MRN 的入口策略，不是另一棵独立的 TrGT MRN；所有模式最终使用同一组 `DualModeMrnLevel`、arithmetic node、metadata link 和 temporal port。这样 mode 只改变输入组织与 node policy，不复制 reduction hardware。Gustavson mode 会在每一级检查坐标没有逆序。MRN 从已有空间节点中选择四个节点，分别暴露 ready/valid temporal 端口，对应四个 local accumulator bank。paper 和默认 small 配置的四个端口都映射到 level 0 的不同节点；4-MAC 单元测试配置总共只有 3 个空间节点，其中 port 0/1 复用 level 0，port 2 复用 level 1，port 3 使用一个补充 temporal node。production 16/128-lane 配置不实例化补充 node。每个 temporal response 都经过独立的一级 elastic register，不再是 SRAM read 到 write 的零周期组合旁路。

共享 level 使用显式 temporal-priority 仲裁：只要该 level 存在 temporal request，就通过 `ready=false` 完整保持空间 payload，并允许同 level 的多个 bank request 并行进入各自 response register；temporal request 清空后继续空间流水。必须采用这一仲裁，因为 response FIFO 被空间流填满时，TrGS accumulator 可能正在等待 temporal RMW；若坚持“只有空间 input 无效时才服务 temporal”，两条 ready/valid 路径会形成环形死锁。方案三的 RTL 回归还验证了 programming port 对共享树的实际影响：同一个 TrIP command 在 profile 为 `IpReduction` 时，向 level-0 node 写入 `OrderedMerge + checkOrdered` 会触发该节点的顺序错误 `overflow`，证明控制 word 不只是旁带存储，而是改变了共享 MRN 的运行行为。

`ModeSharedTileController` 在 TrGT 拥有 PE row 时把 streaming ordered merge 接到 port 0；TrGS 拥有 PE row 时把四个 accumulator bank 分别接到四个 temporal port。TrGT 使用同一 comparator/adder/mux 比较旧 partial 与新 PE response；TrGS 从同步 local SRAM 取得 old partial 后，通过对应 MRN cell 完成 `old + delta`。SRAM response 遇到 spatial backpressure 时先锁存，直到 temporal request 真正握手，因此不会丢失单周期 read response。TrIP、DenseIp 和裸 PE array 明确 tie-off 这些端口。

TrGT temporal merge 已把 request decision 和 response commit 解耦：request 握手时推进 `newIndex/oldIndex` 和 `head + lookahead` 旧流，下一拍寄存 response 按序写 inactive SRAM。这样上一项提交与下一项发射可以同拍发生；直接回归验证了旧流和新流同时有效时连续 4 拍接受 4 个 merge decision，即 steady-state request II=1。`temporalOutstanding` 保证最后一个寄存 response 提交后才切换 ping-pong buffer，clear/abort 也会排空旧 response。

坐标 lookahead policy 已从 `StreamingGustavsonTileEngine` 移入独立的 `GustavsonRadixKMrnControl`。该 control 同时接收一个 old partial head 和四个 new stream heads，按 `(row,column)` 选择最小 new head，再通过统一的 `DualModeMrnPolicy` 生成 temporal request、selected source 以及握手限定的 left/right consume；controller 不再复制 `sameCoordinate/oldBeforeNew` comparator。直接单元测试覆盖了候选乱序时的最小 head 选择和同坐标 coalesce。

TrGT 的四个 banked B FIFO 现在把 subrow 身份保留到 PE row 空间 MRN 输出：`destinationBank` 在 TrGT mode 表示原始 B stream。`StreamingGustavsonTileEngine` 在四个 cursor 前分别增加一个跨 response 的 head FIFO；深度为 `max(8, 2 * outputLanes)`，每项只保存 `{row,column,value}`。PE response 握手时按 `destinationBank` 将一批结果并行分发到四个 FIFO，radix-4 control 始终读取四个 FIFO head；只有 temporal MRN request 真正握手并选择该 source 时才移动对应 read pointer。FIFO 空间检查参与 `peResponse.ready`，因此 response 在容量不足时保持原子 backpressure，不会部分入队。

array-level TrGT scheduler 进一步为每个 stationary-A source 保存独立的长期 B stream。cache request ID 编码 `groupId + sourceId + lineId`；每个 source 各有 request cursor、line cursor、line 内 element cursor 和完成位。每个物理 local bank 再划分为 K 个虚拟 source FIFO，使用同步 SRAM body 和独立 elastic head，并按最小 column 选择。四个物理 subrow 的 head 继续按 `(row,column)` 合并，同坐标 subrow 在同一 PE command 中归约。`sourceFinish` 逐 source 关闭短流，因此短 B row 不必等待长 sibling，也不会把下一个 A[k] 的 column 0 接到前一 B row 的末列后触发 epoch。

TrGT merge 期间可以提前接受后续 PE command；其 response 也可在当前 temporal merge 尚未 drain 时入队。这样四个 source head 的生命周期覆盖 tagged command batch，而不再局限于一个 `responseReg`。定向回归覆盖 16 条 dense source、短/长 sibling、跨 subrow 同坐标 reduction 和不均衡 3/5/1-source packed rows，并断言正常 array-level 路径不进入 order-regression drain。engine 仍保留容量 reservation drain，以及面向绕过 scheduler 的无序直接 client 的坐标回退 fallback；真正的 packed-group/tile 结束也仍需一次终止 drain。这些机制不再用于正常 B-row 切换。TrGS 仍保留 slot-valid、bank replay、SRAM read/write 和输出扫描 FSM。`DualModeMrnNode` 类只保留为单 cell 独立测试 wrapper。没有综合数据时不能把物理复用直接宣称为已验证的面积或功耗下降。

这不是一个为每个输出 column 配置的完整 Gustavson accumulator。跨命令、跨 tile 的保留和写回由 Gustavson 前端、local buffer 或系统级结果路径负责。

### 4.6 Buffer

buffer 分为三类：

1. **PE row response FIFO**：吸收 reduction 输出和下游 backpressure，深度由 `responseFifoDepth` 控制。
2. **`BankedLocalBuffer`**：四 bank 本地存储，用于按 K/subrow 组织驻留数据和 partial state；bank 选择与 local subrow 对齐，减少同周期访问冲突。
3. **Gustavson FIFO/accumulator**：保存待处理的 B 元素、row/column 坐标和跨命令部分和。TrGT 使用两个交替的有序流 buffer，并通过 temporal port 0 合并旧 entry 与 PE response；TrGS 的四个 SRAM bank 使用四个 temporal port 并行完成 RMW。旧流读端有 head/lookahead 两项队列和同步 SRAM 返回旁路，能够把一次 old read、一次 merge/write 和下一次 old read 重叠。旧的全关联 compare-all/shift-all 插入网络已不在 streaming 主路径。

`BankedLocalBuffer` 已替换为带 byte mask、同步读延迟的 SRAM BlackBox。它的 bank/line 结构影响 TrGt/TrGs 的访问和命令分组，但它不是 global cache，也不负责完整矩阵的 DMA refill。BlackBox 当前提供可仿真行为模型；映射到具体 ASIC SRAM compiler 或 FPGA BRAM/URAM 仍需后端约束。

TrGT 适配器的 **B-line 预取存储**另由 `TrGtPrefetchLineRam` 实现，不能与上述四 bank local buffer 或 Gustavson partial buffer 混淆。small 原来是两个 group、每组四块 `128-bit × 32` RAM，现在每个适配器合并为一个 `128-bit × 256` 的同步 1R/1W SRAM，使用 `RAM_STYLE=block` 提示。原有 valid 位图、group 生命周期和读完成标记保持独立，切换/清空 group 不清数据 RAM；每拍仍可同时读一条旧 line、写入一条 refill，读延迟一拍，没有新增输出寄存器。

### 4.7 Cache

源文件主要为 `BankedReadCache.scala` 和相关 clustered cache 封装。

当前 cache 是只读、banked、可参数化 set-associative 的 RTL 模型：

- 地址按 cache line 切分；
- bank 选择和 set 选择分开；
- `ways=1` 时为 direct-mapped，paper profile 使用 16-way；
- lookup 并行比较一个 set 中的所有 tag；
- refill 优先选择 invalid way，set 填满后采用 per-set round-robin replacement；
- miss 产生 refill 请求；
- refill 完成后响应等待中的读请求；
- 每个 client 有独立 outstanding credit，默认 4、paper profile 为 8；
- cache 内 request ID 进入 per-client issue-order FIFO，bank/refill 可乱序完成，response FIFO 按该 client 的发出顺序退休；
- 每个 bank 有参数化 MSHR 数量，默认 2、paper profile 为 4；bank 完成同步 lookup 后即可接收下一请求，因此同 bank 可保留多个等待 refill/response 的 miss；
- refill channel 数量参数化，默认 1、paper profile 为 4；不同 channel 可在同周期从不同 bank 发出 refill，并在同周期接收不同 bank 的 response；
- cluster wrapper 另有 per-client ROB，跨 cluster 的 response 也按 client issue order 退休；
- data/tag storage 拆成 `bank x way` 独立同步 SRAM BlackBox，避免推断一块 `lineWidth x ways` 的超宽 memory；
- cluster 将多个 bank 组合起来，系统级模型再将多个 cluster 连接到 DMA 读路径。

cluster wrapper 会先用 global bank bits 选择 cluster，再删除 cluster index bits，将剩余地址交给 local cache 做 bank/set/tag 解码；refill 请求返回系统边界时再插回 cluster bits。这样每个 cluster 都能使用全部 128 sets，避免 cluster bits 固定后只访问部分 sets。

`ClusteredReadCache` 和 `UnifiedEndToEndSystem` 已把额外 refill channels 贯通到顶层 DMA 接口，channel 0 保持原接口兼容。当前仍缺少同地址 miss coalescing、同 set 冲突 replay、跨 channel QoS，以及论文真实 HBM/NoC 时序；每个 bank 的 tag/data lookup 仍是每 cycle 最多一个新请求。replacement state 仍使用 inferred memory。工程也没有 dirty writeback、cache coherence 或完整 AXI burst 控制。

## 5. 四种 mode 的 dataflow

四种 mode 共享“命令接收—乘法—坐标归约—响应”主干，区别在于输入组织、操作数驻留、命令拆分和跨命令状态。

### 5.1 `DenseIp`

```text
完整 A fiber + 完整 B fiber
        -> 固定 K lane 配对
        -> 128 个乘法 lane
        -> coordinate reduction
        -> C(row, column) response
```

当 A/B 都是完整 fiber 时，PE row 旁路 MFIU 和动态 sparse packing，直接把固定 K 位置送入乘法器。非完整输入仍可执行，但会走 sparse fallback。当前单 PE row benchmark 为避免 128-lane 输入 overflow，将 dense B columns 按每条命令一个 column 发送，所以 DenseIp 的命令数在 128x128 测试中为 128；这反映的是当前 command interface，不是理想 dense array 的吞吐上限。

### 5.2 `TrIp`

```text
多个 A fiber + 多个 B fiber
        -> MFIU pairwise intersection
        -> DynamicColumnPacker
        -> A/B distribution multicast
        -> MAC
        -> triplet coordinate MRN
        -> C partial/result
```

`DynamicColumnPacker` 逐列估算 effectual MAC 数，在不超过当前 `macLanes` 的前提下选择最大 B column 前缀。一个命令完成后，调度器继续发送剩余列。A/B 的 values 通过 source index 复用，避免每个 MAC lane 都存一份独立操作数。

packing 的容量判断不是 multicast 可路由性判断。失败批次由 `Collect` 在提交前整体拆分为单 B、必要时单 A/单 B 后重试，见 4.4；未发生失败时不强制改成单 B 分发。`Scatter` 仅消费全部 PE 都成功的响应。

### 5.3 `TrGt`

```text
A 的 K 非零元素驻留到 local subrow/bank
        -> B stream 按 column 进入
        -> B aIndex 选择匹配的 A
        -> MAC
        -> row/column coordinate MRN
        -> Gustavson partial C
```

`TrGt` 以 B column 为主要工作单位。B lane 中的 `aIndex` 选择对应 A nonzero，local bank 和 K 检查保证只使用匹配元素。由于一条命令的 A 侧通常按 local bank/subrow 分组，A 非零数增加时命令数和等待更明显。

TrGt 的 B 输入通过四个物理 subrow、每个 subrow 内 K 个虚拟 source FIFO temporally gather。每条 stationary-A/B-row stream 都有独立 close bit；所有 source 完成且 accepted/issued element 计数相等后，scheduler 发送一条显式空终止命令。终止命令与最后一批有效坐标分离，避免部分 subrow 尚未暴露 head 时过早关闭 temporal merge。

PE command/response 现在携带 4-bit `responseTag`。TrGT engine 内有 4-entry issue-order tag scoreboard，可在当前 temporal merge 进行时继续向共享 PE row 发命令，并按 tag 检查 response retirement。四个 radix-K source 的长期 head queue 已从 payload 寄存器数组改为独立同步 `Mem`，每个 queue 使用 SRAM body、读指针/写指针/count 和一个 elastic head register；response enqueue、同步 head refill 和 MRN consume 可以重叠。

每个已发 command 会为四个 temporal response source 各预留一个可能的 head slot。queue 接近容量时进入 drain epoch：停止发新 command，先退休所有 tagged response、排空当前有序 head stream 并提交 partial，再开始下一 epoch，避免“满 source 等待消费、空 source 等待 response”的环形死锁。正常 array-level 路径在发 PE command 前已经把每个长期 B source 的 head 按 `(row,column)` 合并，因此 B-row 边界不再触发坐标回退 epoch；engine 的回退检测只作为无序直接 client 的正确性 fallback。

当前 cached TrGT scheduler 已按 A-row occupancy 做 subrow packing。CSR command 携带 `aRowLength`，一行需要的 subrow 数为 `ceil(aRowLength / macLanesPerSubrow)`；短行可与后续行共享同一个 PE row 的四个 subrow，长行可连续占用多个 subrow。四个 subrow 填满、下一行放不下或 CSR 输入结束时关闭 packed tile。完成判断使用 packed tile 的 `assignedTiles/completedTiles`，不再把 CSR 非空行数误当成 TrGT tile 数。

TrGT adapter 现在有两个 group descriptor/context、两套 A load cursor 和两套独立 B reorder buffer。`IndexedGustavsonA` 与 `GustavsonStart` 都携带 `groupId`；当前 context 运行时可以写入 inactive context。每个 group 的 B buffer 容量为 `localBanks * localDepthPerBank` 条 cache line。收集 descriptor 时按 A 的实际 `lineCount` 分配可变长度 `lineBase`，不再为每个 A 固定只保留 `bPrefetchDepth` 个槽，因此 background group 可以依次预取所有有效 A 的后续 B windows。每个 `groupId/sourceId` 还独立保存 next-request、current-line、element cursor 和 emit-complete，执行侧在当前最小 output row 内轮转 source，不再把整条 B row 串行发完后才切换 source。

B-window data memory 现在通过 `readSync` 接口访问。refill 写入 valid bitmap 后，当前 line 仍需经过一个 local-buffer SRAM read cycle 才能进入 `EmitLine`；这使 TrGT 的端到端周期包含真实的同步 local-buffer 读延迟，而不是组合 `readAsync` 查表。

共享 cache request 端口使用 `prefetchIssueTurn` 做公平轮转：当 execute group 和 background group 都能发射时交错选择，只有一侧能发射时立即服务该侧；request ID 编码 `groupId + sourceId + lineId`，所以多个 source 和两个 group 的 response 都可乱序返回并写入正确 window。group 按 `Fill -> Ready/A-load -> Execute -> Drain` 交接。该轮转消除了固定 execute 优先可能造成的 background starvation，但端口仍然每周期最多接受一个请求，尚不能等价模拟论文中的多 memory channel 整组带宽。两套 A/B context 的 descriptor、cursor、valid 和完成位目前也仍由寄存器 Vec 表达，尚未绑定成论文式共享物理 SRAM。

### 5.4 `TrGs`

```text
A 的一个驻留 K/nonzero 广播
        -> B cache line（最多 cacheLineWords 个元素）
        -> 每个 B element 与 A 广播值相乘
        -> column coordinate stable compaction
        -> MRN
        -> Gustavson partial C
```

`TrGs` 的关键是 A stationary、B spatial。当前实现要求这类命令的 B `aIndex` 与驻留 A 匹配，并按 column 顺序整理输出。B line 中的多个 column 可以在同一命令中并行，因此在 A 稀疏、B 较密的场景中，单 PE row 的命令数通常比 TrGt 少。

### 5.5 论文推荐场景和当前测试口径

| 输入稀疏度 | 论文常见推荐方向 | 当前工程允许 |
| --- | --- | --- |
| `HS * HS` | `TrGt` | 四种 mode 全部运行 |
| `HS * MS/D` | 通常 `TrGs` | 四种 mode 全部运行 |
| `MS * MS/D` | `TrIp` 或 Gustavson | 四种 mode 全部运行 |
| `D * D` | `DenseIp` | 四种 mode 全部运行 |

这张表只能说明调度选择，不能推导周期排序。周期还受 tile 尺寸、命令边界、缓存 miss、FIFO 背压、PE row 数和 workload 分布影响。

## 6. 系统级模块如何串联

### 6.1 TrIP 路径

`TrIpMatrixController` 读取 descriptor 后生成 tile，`TrIpTileController` 维护 tile 内的 K/row/column 进度，必要时通过 `TrIpMatrixCacheAdapter` 访问 A/B 数据。每个命令进入一个或多个 `TrapezoidPERow`，响应再按 tile 坐标汇总并写回 C。

### 6.2 Gustavson 路径

`GustavsonFrontends` 负责从 CSR/压缩输入构造 A resident 和 B stream。`GustavsonTileEngine` 将其分发到 `TrGt` 或 `TrGs` 的命令队列，并处理 local buffer、partial result 和 output ordering。PE row 只看到已经编码好的 Gustavson command，不直接解析完整 CSR 矩阵。

CSR walker 首先读取 `rowPtr(0)`，随后每次只读取下一个 row pointer；上一行的 `rowEnd` 直接作为下一行的 `rowStart`。这样不会把同一个 `rowPtr(i)` 重复读取为“上一行 end”和“下一行 start”，空行仍被正确跳过，但不再产生多余 cache hit 和控制周期。

### 6.3 Unified end-to-end

`UnifiedEndToEndSystem` 的仿真边界是：

```text
descriptor accepted
  -> CSR/control setup
  -> A/B DMA read and cache refill
  -> command issue
  -> PE row/array computation
  -> response backpressure and result accumulation
  -> final C write request/response
```

`ResultWritebackDma` 在结果和外部 DMA 之间包含 request FIFO 与 completion FIFO。它最多保留 `writeOutstandingDepth` 个有序 outstanding write，可以连续接收并发出 C records；系统只有在所有已接受结果都收到 write response 后才完成。此边界比只测 PE row 更完整，但其中 DMA/cache 延迟仍是本工程的可配置模型，不是论文平台的实测内存时序。

## 7. 两个 RTL 周期测试

版本说明：2026-11-25 至 11-26 已替换通用 Benes 求解器并调整 PE row 控制等待逻辑。7.1 已于 2026-11-26 重新运行；7.2 仍保留 2026-11-10 的历史基线，尤其其中 TrIP 的 cold-route 周期不能直接代表新实现。计时边界和测试入口不变。

### 7.1 `EndToEndCycleSimulation`

源文件：`src/test/scala/trapezoid/UnifiedEndToEndCycleSimulation.scala`。

运行：

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation'
```

默认小规模测试使用 16x16 logical matrix、4 rows x 16 MAC、4 clusters x 2 cache banks，并运行 6 个稀疏度类别、4 个 mode、3 个样本，共 72 个 workload case。命令行可以筛选 scale、mode、category 和 sample：

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=scaled-paper --mode=TrGt --category=HSxHS --samples=1'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=paper --mode=TrGt --category=HSxHS --samples=1'
```

`scaled-paper` 和 `paper` 必须一次只选一个 mode，以便生成 mode-specialized RTL。`scaled-paper` 使用一个真实 128-MAC paper PE row 和缩放 cache；`paper` 才是 128 PE rows 与完整 paper cache。两者首次 Verilator 编译都明显慢于 `small`。

计时起点和终点是：

```text
first descriptor accepted
        ... complete RTL dataflow ...
final C write response consumed
```

因此它包含：

- descriptor/CSR 接收；
- A/B 读 DMA 请求和固定模型延迟；
- clustered cache hit/miss/refill；
- tile/controller 发命令；
- PE row/array 计算；
- response FIFO 和 result backpressure；
- C write request 及最终 write response。

它不包含：

- Verilator 编译时间；
- 软件生成矩阵和 software reference 的时间；
- 真实 AXI/HBM/DDR 传输；
- 论文原始 FPGA/ASIC 的频率、NoC 和功耗；
- 128-row full paper array 的已完成周期结果，除非确实完成对应仿真。

2026-11-26 在可回溯 Benes solver、全宽度独立 A/B 快路径、每侧 4 项独立控制缓存、兼容短路由复用、空/广播/4 路子网简化和带失败回退的快速方向试探上重新完成真实 Verilator 验证。原有共享 MRN、array-level 长期 B stream、K 路虚拟 FIFO、2 个 refill channel 和每 bank 2 个 MSHR 保持启用。24 个 case（6 类 x 4 mode x 1 sample）的结果、write 数和 checksum 全部通过。运行命令为 `sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --samples=1'`；矩阵、稀疏度、DMA 延迟和计时边界均未更改，主机编译/仿真时间不计入硬件周期。新结果如下：

| Category | DenseIp | TrIp | TrGt | TrGs |
| --- | ---: | ---: | ---: | ---: |
| HS x HS | 1072 | 730 | 419 | 350 |
| HS x MS | 1093 | 751 | 461 | 350 |
| HS x D | 1117 | 775 | 585 | 350 |
| MS x MS | 1497 | 1376 | 2163 | 1918 |
| MS x D | 1874 | 1662 | 3867 | 2422 |
| D x D | 1874 | 1938 | 8103 | 7328 |

这些数字来自同一个共享 `ModeSharedTileController`、同一套 PE row/local storage、cluster ROB、双 refill channel 和 cold-cache 模型。相对于本轮优化前的可回溯 solver，TrIP 的 `MS x MS` 从 2326 降至 1376 cycle，减少 950 cycle（40.8%）；`MS x D` 从 1904 降至 1662。MS×MS 中 TrIP 重新快于同配置 DenseIP 的 1497、TrGT 的 2163 和 TrGS 的 1918。DenseIP 不满足“单个完整 A/B fiber”快路径时也进入 Beneš，因此同样受益。TrGT/TrGS 的全部 12 个 case 周期保持不变。`HS x HS` 仍是 TrGS 的 350 cycle 小于 TrGT 的 419 cycle；该小矩阵的 A 只有一个非零，TrGT subrow packing 缺少可并行的活动 row，却仍需支付 CSR、local-buffer 读、radix-K MRN 和 packed-group close 开销。

MS×MS 的计数定位表明，原来的主要成本是普通求解遍历，基线并没有触发实际回溯。下面是相同 sample 0、独立启动 TrIP 测试的 RTL counter delta，按 4 个 PE row 求和；优化后的独立启动总周期同样为 1376，排除了依赖前一个 mode 暖控制缓存的解释。

| 指标 | 优化前 | 优化后 |
| --- | ---: | ---: |
| 非空路由命令 | 86 | 86 |
| A / B fast route | 45 / 45 | 67 / 69 |
| A / B cache hit | 8 / 8 | 5 / 3 |
| A / B 通用搜索次数 | 33 / 33 | 14 / 14 |
| A / B 搜索活动周期 | 2158 / 2168 | 214 / 230 |
| prepareCycles 总量 | 2248 | 376 |
| A / B 回溯次数 | 0 / 0 | 0 / 0 |

cache hit 数没有增加，是因为更多请求直接进入更快的广播/spread 路径，且每侧 fast/cache/search 互斥分类；并不表示需要盲目增大缓存。计数总量包含并行 row 的重叠时间，不能将 2248 或 376 当作顶层等待时长。独立复现命令为 `sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --mode=TrIp --category=MSxMS --samples=1'`。

另用 `--category=MSxMS --samples=3` 完成 3 个样本 × 4 mode 的 12 个 case，平均端到端周期为 DenseIP 1492.7、TrIP 1346.0、TrGT 2167.7、TrGS 1884.3，所有结果和 checksum 一致。该均值仅代表这三个合成 small 样本；不能推断所有 MS 矩阵或完整 paper 阵列必然具有相同排序。控制准备仍主要发生在命令头部，array controller 的 Dispatch/Collect/Scatter 串行批次没有改为跨批预取或多批 outstanding。

TrGT 现在不会因 packed group 内切换 B row 而进入坐标回退 epoch；本轮 `TrGT / MS x D / sample 0` 的完整 RTL 仿真结束于 3867 cycle，未出现 issued B element 永久等待。与旧的组合 rank sorter 相比，TrGT 每条命令现在要经过 radix-K head capture、merge/advance 和 emit，因而在单 PE row 端到端周期中可观察到额外的结构开销；这正是“把排序功能移入 MRN”后的真实代价，不应误解为前置排序器仍然存在。TrGT 在较密场景仍慢于推荐 mode，主要原因变为 command 数、每命令的 K 路 head 决策、单 cache issue point、read DMA 活跃周期和 C writeback 流量，而不是 B-row column 回退。

完整双 group B-window、双 refill channel、cache 计数和最终 C checksum 仍全部通过。benchmark 没有在计时区间内执行 control programming，未写 word 使用默认 profile。调试参数 `--sample=<index>` 和 `--timeout=<cycles>` 可在超时时报告 TrGS assigned/completed/allocated、各 row state、PE in-flight、pending result 和 SRAM merge 状态。本轮另完成 8 个 Benes fabric/solver 测试及 14 个 PE-row 测试，16/128 路 solver 和重新生成的 small 顶层通过 Verilator lint。生成器重新输出了 `generated-unified-small/UnifiedEndToEndSystem.v` 及匹配的 SRAM、Benes SystemVerilog dependency。PE-row 测试初始化显式关闭 `mrnProgram.valid`，避免随机输入意外改写 profile control store。

针对真实不可路由 multicast 的正确性回归位于 `src/test/scala/trapezoid/TrIpRouteRetrySpec.scala`：

```bash
sbt -batch 'testOnly trapezoid.TrIpRouteRetrySpec'
sbt -batch 'testOnly trapezoid.BenesDistributionFabricSpec -- -z sixteen'
```

这些测试不修改 Beneš 数据网络或 MRN 算术。真实 PE 路径使用 `A masks=[0x69,0xA6]`、`B masks=[0xEE,0x37]`，构造两个 8-wide K tile；分别验证 TrIP 和 DenseIP sparse fallback，确保 `C[6,0]=-5+(-9)=-14`，并逐项检查其余坐标。随后用共享四 mode 的 Unified 顶层执行针对该反例构造的完整 16×16 有符号矩阵：从 descriptor、A/B DMA、cache、重试和 K 累加一直验证到最终 C 写响应，所有坐标、写地址、写数量和数值均与软件参考一致。它不是只比 checksum，也不是把软件计算周期拼接进 RTL 周期。

另外使用可控 PE 失败注入验证单 A/单 B 重试、跨 local-buffer word/line 的 bank 和地址保持、已提交列不重放，以及最终失败后关闭累加并可启动新 tile。IpOnly Unified 路径验证不可恢复失败传播到 matrix/top `error`，且该失败任务不产生 C 写请求。独立的 16-lane solver 测试仍要求上述 B 映射返回 `routable=false`，随后继续处理可路由请求；不会为了使矩阵通过而把无解改报成功。

2026-11-26 完成本次数值修复后的验证：`TrIpRouteRetrySpec`、`TrIpTileControllerSpec`、`TrIpMatrixControllerSpec`、`TrIpCachedMatrixSystemSpec`、`UnifiedEndToEndSystemSpec` 共 13 个测试，以及 1 个定向 16-lane solver 测试全部通过。随后重新运行 `--scale=small --samples=1` 的全部 24 个端到端 case，所有结果、写数量和 checksum 通过，周期与上表逐项一致；例如 MS×MS 的 TrIP 仍为 1376 cycle。正常可路由批次没有新增调度周期，真实失败批次则会实际支付求解、失败响应和拆批重发的额外周期。原有合成 benchmark 未触发本次反例，因此不能仅凭其周期表证明任意 multicast 输入的正确性；应同时运行上述定向测试。本轮未重跑 7.2，其历史测量不能用来估计本次失败重试的 paper-width 开销。

修复后的四 mode 共享 small 顶层已重新生成到 `generated-unified-small/UnifiedEndToEndSystem.v`，同时更新同目录的 `TrapezoidSram.v`、`TrapezoidBenesRouteControl.sv`。三者一起通过 `verilator --lint-only -Wno-fatal --top-module UnifiedEndToEndSystem` 检查，无 error；仍有位宽截断/扩展、无符号比较和常量比较 warning，不能将其描述为零 warning 或已经通过 FPGA 时序验证。

### 7.2 `PaperSinglePERowCycleSimulation`

源文件：`src/test/scala/trapezoid/PaperSinglePERowCycleSimulation.scala`。

本节数值仍属于 2026-11-10 旧 solver 的历史测量；本轮只完成 128 路独立 solver/fabric 功能测试，未重新运行整套 paper 单 PE row benchmark。以下 cold prepare 和 mode 趋势不能作为新 solver 的实测结果。

运行：

```bash
scripts/run-paper-single-perow.sh
```

入口现在会自动创建 workspace 内的兼容 `VERILATOR_ROOT` 并启动 16 GiB worker JVM，因此可直接运行 `sbt -batch 'Test/runMain trapezoid.PaperSinglePERowCycleSimulation'`；脚本仍可使用。筛选示例为 `scripts/run-paper-single-perow.sh --mode=TrIp --category='MS x D' --samples=1`。

这个测试使用真实 Verilator RTL，但只实例化一个 `TrapezoidPERow`：

- `TrapezoidConfig.paper.copy(peRows = 1)`；
- logical tile 为 128x128；
- 只有 output row 0 有效，其它 A rows 为零；
- A/B 仍按四种 density category 构造；
- command 和 response 可以并行流动，不能把每条 command 都强制等待 response；
- 计时从第一条 command 被 PE row 接收，到最后一条 response 被消费；
- 不包含 Unified system 的 CSR、DMA、global cache 和 C write response。
- RTL 还暴露四个 lifetime stage counters：`routeCycles`、`macCycles`、`mrnCycles`、`responseCycles`。测试在每个 workload 前取稳定采样点，表中显示的是该 case 的 counter delta，而不是跨 workload 的累计值。

命令拆分体现当前四种 dataflow 的差异：

- `DenseIp`：为了避免一条 dense command 超过 128 MAC capacity，当前按 B column 逐条发送；
- `TrIp`：按不超过 128 effectual MAC 的动态 column prefix 打包；
- `TrGs`：一个 A nonzero 配合最多一个 B cache line；
- `TrGt`：一个 B column 配合 local bank 分组的 A K indices。

真实 RTL 结果于 2026-11-10 在 127 个空间 arithmetic node、按 `128/64/32/16/8/4/2/1` 实际 link 数逐级缩宽的 subtree metadata、254 个分布式 profile control word（127 node x 2 profile）、规则 level-local switch stages、四个寄存 temporal 复用端口、temporal-priority 仲裁、单实例 `DualModeRadixKMrnTree` 和无额外 ingress 的 7-level augmented tree 上重新验证，全部 24 个 mode/category case 的 checksum、command/response 数、output coordinate 数和 useful MAC 数一致。旧 prefix scan 在相同 128-lane 配置需要 769 个空间 cell；新 augmented tree 使用 `64+32+16+8+4+2+1=127` 个。array-level `groupId/sourceId` scheduler、跨 response head FIFO 和长期 temporal source merge 位于裸 `TrapezoidPERow` 外层，因此 7.2 验证的是单 PE row 的共享 radix-K ingress 加 augmented MRN，不包含 array-level temporal scheduler。结果如下，单元为 cycle：

| Category | DenseIp | TrIp | TrGt | TrGs |
| --- | ---: | ---: | ---: | ---: |
| HS x HS | 141 | 14 | 17 | 14 |
| HS x MS | 141 | 34 | 117 | 15 |
| HS x D | 141 | 52 | 525 | 21 |
| MS x MS | 141 | 38 | 741 | 65 |
| MS x D | 141 | 54 | 3597 | 221 |
| D x D | 141 | 148 | 16397 | 1037 |

这里的 DenseIp 141 cycle 主要由 128 个逐列 command 加 descriptor/control、PE row pipeline 和 drain 构成。TrGS 主要由当前命令拆分数量决定；TrGT 还包含共享 MRN 入口内部的四路 source-head radix-K merge。`HS x HS` 只有一个 effectual MAC，TrIP/TrGS 仍是 14 cycle，而 TrGT 由共享入口 policy 的 capture/emit 边界变为 17 cycle。

旧版测量中，受限 Benes pipeline 的 broadcast/spread pattern 对应 `HS x MS` 的 14 prepare cycle，以及 `HS x D`、`D x D` 的 7 prepare cycle。2026-11-10 的 24 个 case 曾全部通过 checksum、命令/响应数、输出坐标数和 useful MAC 数检查；这些值尚未按新 solver 和新增 A/B result register 重新计时。7.2 不实例化 array-level TrGT scheduler 或 `GustavsonTileEngine`，长期 source merge 由 7.1 和独立 scheduler/temporal RTL 回归覆盖。

历史表中的 `MS x MS` 为 38 cycle、18 prepare，`MS x D` 为 54/9。这些数值来自旧的固定深度 metadata endpoint；新通用 solver 已改为显式方向搜索，不能继续假定 cold prepare 为 7 cycle 或 II=1。历史 TrGT 的 741/3597/16397 cycle 则主要随 `182/896/4096` 条 command 和每条 command 的四路 head merge 增长。

`HS x HS` 中 TrIP、TrGS 是 14 cycle，TrGT 是 17 cycle，并不表示论文的 mode selector 应把该类别改选 TrIP。这个 single-row workload 只有一个有效乘法；TrIP/TrGS 退化成一条 command 加相同 PE pipeline，而 TrGT 还显式支付一次共享 radix-K ingress policy 的 capture/emit 边界。阵列级 subrow packing、cache traffic 和跨 row load balance 仍不在 7.2 边界内。

测试还输出 `controlPrepareCycles`、`route`、`MAC`、`MRN`、`response` 五个 counter，以及 `commandCount`、`responseCount`、`usefulMacs`、`laneSlots` 和 checksum。`controlPrepareCycles` 表示 cold route 阻塞；其余四个是各 stage 持有 valid payload 的 occupancy delta，不是互斥阶段延迟，也不包含 CSR/DMA/cache/C write。完整端到端周期仍以 7.1 的最终 C write response 为准。

本轮外层 paper-width Spinal transform/RTL generation 约 319 秒，Verilator 冷编译约 1242 秒，RTL 仿真约 397 秒，完整命令约 1962 秒。运行时间不属于表中的硬件 cycle。生成的 RTL 中正好有 7 个串联的 `DualModeMrnLevel`，没有 tree ingress register，也没有 production 补充 `DualModeMrnNode` 实例；paper 配置的四个 temporal port 都连接 level-0 不同 node。detailed table 中每个 workload 的 `mrnCycles` 仍表示 shared augmented tree 的 valid occupancy；TrGT radix-K merge 的 command-level 状态消耗反映在共享 MRN 入口中，并计入总 E2E 周期。24 个 case 的 checksum、command/response 数、output coordinate 数和 useful MAC 数全部通过；本轮 benchmark 将 programming port 保持无效，因此使用默认 profile，programming latency 不计入 command-to-response 周期。共享 MRN 测试覆盖 TrGT radix-K 和 TrIP direct-ingress 两条 mode policy，并验证二者进入同一棵 paper-width tree。

相对上一轮 306.60/928.11/122.10 秒，分布式双 profile control store 增加了宿主机 RTL/Verilator 编译时间。它避免了集中 `Mem` 在 paper-width 下产生 127 个异步读口，但主机编译耗时不能直接等价为硬件面积或功耗；需要目标工艺综合比较配置寄存器、decoder 和被删除的动态选择逻辑。7.2 不经过 `GustavsonTileEngine` 的跨 response temporal merge。

### 7.3 Full paper array 的状态

旧版 `EndToEndCycleSimulation --scale=paper` 曾在超宽 cache memory inference 阶段失败。当前 cache 已拆成 `bank x way` data/tag SRAM，解决了原先 `lineWidth x ways` 单块 memory 的结构问题，但本轮只按要求重新验证了 7.1 小规模完整系统和 7.2 paper 单 PE row，尚未重新完成 128-row、16 MB cache 的全量 Verilator 编译与仿真。因此当前仍没有可信的 full paper array 周期，不能把 RTL 生成成功或旧失败记录当作结果。

## 8. 为什么当前趋势与论文不符

当前结果可以用来验证功能和 RTL 数据流，但不能直接当作论文性能复现。主要原因如下。

### 8.1 阵列规模不同

小规模端到端测试是 4 rows x 16 MAC；论文单 row 测试是 1 row x 128 MAC；论文的阵列级结果通常还依赖 128-row 并行。单 row 无法表现 row-level load balance、跨 row 广播、全局结果合并和阵列级 cache 并发。

### 8.2 workload 不同

当前 single-row 测试使用可控的合成 128x128 矩阵，并且只有一个 output row 有效。论文趋势通常来自真实矩阵、实际 fiber 长度分布、tile 划分和不同 row 的不均衡。相同平均 density 不代表相同 effectual MAC 数、命令数或 cache miss 数。

### 8.3 mode 的命令拆分还不是论文完整 scheduler

当前测试为了覆盖全部组合，使用明确的、可验证的 command grouping：DenseIp 一列一命令，TrGt 按 B column 和 A bank 分组，TrGs 按 A nonzero 和 B line 分组，TrIp 使用当前动态 packing。论文中的 scheduler 还会联合考虑 subrow、buffer occupancy、跨 row 负载和 memory availability。TrIP 在 tile 内缓存并复用成功的 route controls；cold route 依 pattern 使用广播/受限快路径或可回溯多周期求解器。通用路径的延迟由图着色、子网遍历和方向重试决定。命令拆分、控制准备方式和物理分发结构与论文不同时，周期和面积排序仍会不同。

### 8.4 计时边界不同

`EndToEndCycleSimulation` 包含 DMA/cache/C write；`PaperSinglePERowCycleSimulation` 只包含 PE row command-to-response。一个 mode 在计算层更快，不代表在 cache miss、DMA 等待或写回拥塞后仍然更快。两张表不能直接比较，也不能直接与论文的 kernel-only 或 normalized throughput 图比较。

当前端到端写回支持默认 16 个有序 outstanding requests，消除了逐结果等待 response 的串行瓶颈。cache/DMA 读接口已经可以配置多个 refill stream；本轮 7.1 small profile 使用 2 个 channel，paper profile 配置为 4 个 channel，但仍不是论文 2 TB/s HBM 的 burst、bank timing 和竞争模型。C write 仍是一个有序 request stream。

### 8.5 memory system 和 NoC 仍是模型

paper profile 已配置为论文的 4 clusters、128 banks、16-way、64 B line 和 16 MB 总容量，但替换策略采用当前 RTL 的 round-robin，DMA 仍是固定 latency 模型，也尚未实现论文平台的真实 2 TB/s HBM、32x32 cluster crossbar 时序、NoC 竞争和 multicast routing。因此 TrGt/TrGs 的 memory advantage 或 DenseIp 的带宽瓶颈仍不一定呈现为论文中的比例。

### 8.6 hardware implementation 仍有结构差异

TrIP 的 descriptor elastic FIFO 保持不变；当前通用 Benes control path 使用显式寄存器栈和可回溯状态机，两路结果独立握手并与命令对齐，已移除组合式递归 `solveSubnet` task。广播和大宽度 spread 受限快路径保留，通用路径为 variable-latency、单请求在途。它优先保证完整方向搜索和失败响应能正常退休，尚不具备论文理想化的逐级 II=1 控制吞吐；复杂 repeated-source route 的 cold prepare 可能显著增加。两路数据 fabric 始终保持 Beneš 结构。资源、关键路径和功耗仍需综合后判断，不能用仿真周期推断 PPA。

论文 TrGT 把不同 A rows 映射到一个 PE row 的四个 subrows。当前 scheduler 已实现 occupancy-aware 多行 packing、长行多 subrow 占用、两个 group descriptor/A context，以及按实际 line count 分配的完整 B-window group buffer。cache request/response 使用 `groupId + sourceId + lineId`，每条长期 B stream 有独立 cursor 和完成位；每个 local bank 内又有 K 个 SRAM-backed virtual FIFO head。B-line payload 仍通过 inferred `Mem.readSync` 建模一拍 local-buffer 读，valid bitmap、descriptor、cursor 和 outstanding 状态仍是寄存器控制面。background group 可以连续预取所有有效 A 的 B lines，但当前单 cache request 端口仍只有一个 issue point，尚未达到论文多通道 steady-state 带宽；这些 inferred memory 也尚未绑定目标工艺的同步 SRAM BlackBox。

PE row 已使用精确 `log2(macLanes)` 深度、总计 `macLanes-1` 个空间 arithmetic node 的 `DualModeMrnTree`，没有额外全宽 ingress register；每个 node 包含 coordinate comparator、门控 adder 和结果选择，level 末端有 elastic register。TrGT ordered merge 使用 port 0；TrGS 四 bank SRAM RMW 使用四个 temporal port，shared 主路径不再为 old+delta 复制独立 adder。temporal response 现在有真实 elastic register，level 仲裁可以在空间 pipeline 被 response backpressure 填满时暂停空间 payload 并完成 temporal RMW，避免环形死锁；无 owner 时还会 drain clear 前遗留的 temporal response。

仍有差异：augmented tree 已用逐 node `reduce/rightShift/outputCount` control、固定距离 level-local 2:1 switch stages，以及显式 `{count,head,tail}` subtree links 替代宽动态 Vec 索引和 balanced tail selector；metadata `Vec` 也已经按每级实际 node-link 数缩小。`SpatialMrnControlMemory` 现在是可写的双 profile 分布式 control store，mapper-facing programming port 已提升到 Unified 顶层，可以配置 node mode、物理 subtree 启停、局部 route shift 和 temporal owner，并检查配置与物理 topology 是否一致。但仍没有软件可见的 CSR address map、layer descriptor 到写序列的 loader 或 mapper 生成器；command 仍只携带两个 profile ID。subtree 配置只能选择固定物理 slice，route 只能覆盖本 node 的 right-child shift，temporal owner 也只能选择该 node 已静态连接的端口，不能任意重构 node-to-node topology。分布式寄存器保证所有 node 并行读，但 paper-width 有 254 个 control word；是否应改成紧凑 backing SRAM 加 active shadow register，需要综合后决定。

虽然 arithmetic node 已从 `O(N log N)` 降为严格 `N-1`，增加的 head/tail metadata register 和 control decoder 是否小于删除的 selector/mux、整体面积和关键路径是否改善，仍需综合确认。TrGS 的 slot 管理、bank replay、SRAM 控制和输出扫描保留在外围 FSM，standalone legacy 配置也仍保留本地 accumulator arithmetic；当前 temporal 端口是从已有 tree node 中静态选取，并非论文 RTL 的已知逐级 merge-control 实现。TrGT 已能让 request decision 与上一拍 response commit 重叠；radix-4 control 统一产生 selected source、MRN request 和 consume，四个 response source 前是同步 SRAM + elastic head queue，4-entry response-tag scoreboard 允许多 command 在途，PE response enqueue 可以与 temporal merge 并行。array scheduler 的长期 B stream identity 已消除正常 packed-group 内的 B-row order epoch，但物理 subrow 的全局 `(row,column)` head barrier 仍是组合比较网络，group 终止仍需显式 drain，且只有一个 cache issue point。queue 使用 inferred synchronous `Mem`，尚未绑定目标工艺 SRAM macro；TrGS slot/replay 也尚未统一到同一套长期 merge-control。MRN 复用的真实面积、关键路径和动态功耗仍需综合与 activity-based power analysis。

cache cluster 已有 client credit、cache 内 request ordering、跨 cluster client ROB、每 bank 多个 MSHR（small 为 2、paper 为 4）、多个 refill channels（small 为 2、paper 为 4）以及 bank/way SRAM。它仍缺少同地址 miss coalescing、同 set 冲突 replay、真实 HBM channel mapping 和论文内存网络时序。

### 8.7 数值和验证对象不同

当前 paper config 使用整数 32-bit input 和 72-bit accumulator，论文硬件的具体数值格式、FP/INT 数据路径和综合约束需要逐项对齐。当前测试验证的是 C 结果、坐标、overflow 和 checksum，不是论文 ASIC/FPGA 的 PPA。

### 8.8 当前测试运行了论文不一定会选择的 mode

例如 `D * D` 下测试表仍然运行 TrGt/TrGs；它们会因为大量无效 command、bank 分组和 Gustavson bookkeeping 变慢。这能说明 mode 的适用边界，但不能作为论文推荐策略失效的证据。若要复现论文趋势，应只比较每一类的推荐 mode，并使用相同矩阵和相同阵列规模。

## 9. 如何正确解读结果

建议把结果分成三层：

1. **功能正确性**：所有 mode 的 output coordinates、values、overflow、command/response 数和 checksum 是否正确。
2. **PE row 微架构周期**：使用 `PaperSinglePERowCycleSimulation`，观察 packing、有效 MAC、MRN 和 response backpressure。
3. **系统端到端周期**：使用 `EndToEndCycleSimulation`，观察 descriptor、DMA、cache、阵列计算和 C write response 的总和。

在表格中，最顶层周期是测试打印的 `cycles`，不是 `usefulMacs`、`laneSlots` 或某个理论公式。可以按以下方式理解：

```text
cycles = first boundary acceptance -> last boundary response consumption
utilization = usefulMacs / laneSlots
```

`usefulMacs` 和 `laneSlots` 是解释指标，不是额外的周期。端到端测试的 boundary 是 descriptor 到 C write response；单 PE row 测试的 boundary 是 command 到 response。

## 9.1 UnifiedEndToEndSystem 综合入口

`scripts/scripts_trapezoid` 现在针对生成的 `UnifiedEndToEndSystem.v`，不再使用旧的 `FP_*_Multiplier` 变量。先用真实 Verilator 入口生成 RTL，再调用 Synopsys Design Compiler：

若只需要生成一份包含四种 mode、但共享同一套 PE rows、MRN 和 local SRAM 的可综合 RTL，不需要启动 Verilator：

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small'
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=scaled-paper'
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=paper'
```

输出分别位于 `generated-unified-small`、`generated-unified-scaled-paper` 和 `generated-unified-paper`。顶层 descriptor 的 `mode` 在运行时选择 `DenseIp/TrIp/TrGt/TrGs`；四种模式保留各自的 frontend/scheduler，但通过一个 `ModeSharedTileController` 仲裁到同一个物理 PE array。生成目录还包含综合需要的 SRAM 和 Benes RTL dependency。

```bash
SYNTH_PROFILE=small scripts/scripts_trapezoid/run_dc.sh
```

论文规模同样生成包含四种 mode、共享 128-row array 的统一 paper RTL：

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=paper'
SYNTH_PROFILE=paper CLOCK_PERIOD_NS=2.0 \
  scripts/scripts_trapezoid/run_dc.sh
```

综合结果位于 `dc_output_unified/<profile>_dc_output/`，包括 timing、area、power、QoR、constraint 和 mapped netlist。脚本默认使用顶层端口 `clk`、`reset`，周期为 2 ns；当前容器没有 `dc_shell` 和目标工艺库，因此这里只能完成脚本静态检查，不能在本环境报告真实 PPA。

## 9.2 v0.92 基线上的保持周期面积优化（2026-12-02）

本轮针对实际代码中的冗余存储和已证明互斥的选择实施改动，不引入新状态、FIFO 延迟或额外流水级。用户提供的 routed 总 LUT 171618，以及 MRN 45877、PE 入口 FIFO 重建层次 24666、route FIFO 4056、cache 25841、TrGT prefetch 25139、共享 Beneš 7378，均作为外部热点定位依据。本地没有这些 routed DCP，也没有 Vivado，不能将这些层次数直接相加或作为回退到 v0.92 后的新面积基线。

| 项目 | 已实现的改动 | 周期/功能约束 |
| --- | --- | --- |
| 命令 payload 复用 | `StoredPERowCommand` / `PERowCommandFifo`，small 847→523 bit | 深度 4、latency 1 不变，逐条保存 mode/tag/endOfTile |
| one-hot 选择 | cache 复用 `eligible && !earlierEligible`，请求及响应宽数据改 `MuxOH`；TrIP local read 共享 bank/word 等值译码 | 保留低编号优先和全零默认，未把任意多选优先选择改成 OR |
| 同步 data RAM | `TrapezoidSyncSram` 增加 `RAM_STYLE`，只对 small cache data 指定 `block` | 端口、读使能、一拍同步读、输出保持、同址读写返回旧值不变 |
| MRN metadata | 删重复 profile、从 count 重建边界 valid、删未消费边界 segmentStart、按子树容量缩 count | 保留 head/tail、数值及坐标全宽、四级流水、逐 node 配置和 temporal 复用 |
| payload 复位 | MSHR data、MRN control word 取消初始化 | MSHR state、FIFO 控制、programmedValid 等仍复位；使用前先写入，未编程 word 走默认 profile |
| DSP 映射 | `preferDspMultipliers` 和生成器 `--dsp=true` 为乘积信号加入 `use_dsp=yes` | 仅可选映射提示，不增加 DSP 输入/输出寄存级；默认 false，净收益待综合 |
| Beneš 并行与内部优化 | 每行 A/B 并行，同时保留 small 常量布局、3-bit node ID 固定切片写入、共享 6 条冲突边的 8 候选四路求解 | 保留完整回溯与真实数据交换网络，不增加求解状态，不使用 A/B 共享串行仲裁 |
| 坐标/值截位 | 未应用 8→4、32→20 | 通用 PE 接受任意 8-bit tag、32-bit temporal partial，CSR 路径也未建立“每项最多 16 个乘积”的全接口契约，不能静默截断 |

命令存储每条减少 324 bit（38.25%），四行深度 4 的原始存储位减少 5184 bit；这不是 LUT 实测下降比例，入口 rebuilt 层次仍可能包含相邻组合逻辑。MRN metadata 在 16-lane 四级注册边界合计显式减少 98 bit/row（count 34、head/tail 标志 60、重复 profile 4）；综合器可能已经合并部分旧冗余，所以也不能据此直接预测 FF/LUT 收益。

合法性依据：cache choices 的较高编号项被全部更低编号 eligible 屏蔽，故至多一个有效；cache response 使用相同优先屏蔽。TrIP read 的 PE、bank、word 与不同常量作等值比较，天然至多一个匹配。原来的可能多项 hitWays/invalidWays 优先策略未改为 OR。MRN 边界在入口由单叶有效性初始化，每次合并依 count 选择有效 child，空树/禁用 node 的 count 为零，故 valid 与 `count != 0` 一致；header/profile 沿同一 elastic handshake 传递，无需第二份 profile。取消初始化的 MSHR data 仅在 hit/refill 已写入后进入 Respond，control word 仅在完整 word 已编程且 programmedValid 为真时被选择。

生成部署文件：

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small'
# 可选 DSP 提示版本，单独保存以便比较
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small --dsp=true --output=target/area-small-dsp'
```

默认输出仍是 `generated-unified-small/UnifiedEndToEndSystem.v`，必须同时使用同目录 `TrapezoidSram.v`、`TrapezoidBenesRouteControl.sv`。Beneš 恢复 v0.92 的并行求解结构，但单实例内部沿用 v0.94 的保持周期优化；并非将动态布局和宽控制字写译码也恢复为旧版。入口 RAM 保持原来的异步读，未强制 BRAM。cache tag 和其他小 RAM 保持 `auto`，只对已有同步接口的 cache data 指定 `block`。Verilator 只验证行为，不证明最终使用 BRAM/DSP，也不证明目标频率达标。

本轮验证结果：34 项最终回归全部通过，覆盖命令 FIFO、完整 PE、MRN、cache、SRAM、无解拆批和系统错误传播；另完成 128-lane MRN 功能回归。`PERowCommandFifoSpec` 将新旧 FIFO 并行驱动 6000 cycle，比较每拍 ready/valid、公共头与被 mode 选择的 payload，包含四 mode 随机序列、满队列反压和复位；`PERowStorageEquivalenceSpec` 将旧宽 FIFO PE 与新 union FIFO PE/DSP 提示版并行执行 128 条随机命令，完整有效响应和握手逐拍一致。`SyncSramStyleSpec` 用 2048 个随机读写周期验证 `auto/block` 两种风格的相同一拍读、同址返回旧值和无读使能时保持输出。

接回优化后的单求解器内部 RTL 后，另一次 Beneš/PE-row/无解拆批回归的 27 项测试全部通过，并重新跑完 72 个端到端 case，所有 CSV 字段仍与原始 v0.92 相同。单个新旧 16-lane Beneš solver 的 1024 条逐周期对照也通过，控制字、routable、searchCycles 和 backtrackCount 均一致；没有用“恢复并行”掩盖单求解器本身增加的周期。

`scripts/compare-mrn-rtl.py` 对比新旧部署 RTL 中的完整 `DualModeMrnTree`，本轮执行 12000 cycle，包含空间数据、两个 profile 的合法逐 node 配置写入、node 禁用、routeShift、temporal 请求、随机反压和中途复位。所有 ready/valid、有效空间/temporal 响应逐拍一致，记录到 4332 次空间接受、4327 次空间输出和 3622 次 temporal 输出；输入/输出数量差包括复位丢弃和测试停止时的在途项，不是新旧结果差异。脚本比较有效响应字段，无效周期的 payload 数值不是接口契约，也没有声明形式等价证明：

```bash
python3 scripts/compare-mrn-rtl.py \
  --before target/area-v092-baseline-simulation/UnifiedEndToEndSystem.v \
  --after generated-unified-small/UnifiedEndToEndSystem.v
```

新增 `scripts/synth-unified-fpga.tcl`，在指定器件和固定时钟下生成综合/可选 routed 利用率、重建层次、时序和 DCP：

```bash
FPGA_RTL_DIR=target/area-v092-baseline FPGA_OUT=target/fpga-area-before \
  FPGA_CLOCK_NS=10 FPGA_ROUTE=1 \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
FPGA_RTL_DIR=generated-unified-small FPGA_OUT=target/fpga-area-after \
  FPGA_CLOCK_NS=10 FPGA_ROUTE=1 \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

默认 part 为 `xcu250-figd2104-2L-e`，Zynq 使用 `FPGA_PART=<实际器件>` 覆盖。比较 v0.92、各中间版本和可选 DSP 版本时，需固定 part/Vivado 版本/时钟/XDC/综合与实现选项，并分别保存 reports；脚本是无板级 wrapper 的 out-of-context 对照入口，不能替代完整 PS/PL block design 的时序约束。先对比同口径的 Total LUT、Logic LUT、LUTRAM、FF、BRAM、DSP 和 WNS，再判断是否保留映射提示。

周期验证使用同一 v0.92 workload 和内存模型。基线在独立 worktree 的 `d28a8bf` RTL 上执行，只增加测试侧的 CSV 导出，不修改硬件。`EndToEndCycleSimulation` 新增 `--measurements=<路径>`，导出每个 category/sample/mode 的 total/first-write/DMA 周期、读写数、cache 计数、useful MAC、checksum 和 Beneš 计数，避免仅比较四舍五入的平均值：

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --samples=3 --measurements=target/area-after.csv'
```

两个版本均通过 72 个 case（6 类 × 4 mode × 3 sample）的完整矩阵校验，逐 case 比较全部 25 个 CSV 字段相同，增加周期的 case 为 0。已保存 `target/area-v092-before.csv`、`target/area-v092-after.csv` 和 `target/area-cycle-comparison.json`。该历史 Beneš 版本的 sample 0 周期与 7.1 原表逐项一致，TrIP 的 MS×MS 为 1376、MS×D 为 1662。下表已更新为 **2026-12-07 crossbar 版本**的 small 端到端周期，取 `target/crossbar-after.csv` 中每类三个 sample 的均值；四模式共 72 个 case，计时边界为 descriptor 接受到最终 C 写响应，架构对照见 9.5：

| Category | DenseIp | TrIp | TrGt | TrGs |
| --- | ---: | ---: | ---: | ---: |
| HS x HS | 1050.0 | 730.0 | 419.0 | 350.0 |
| HS x MS | 1063.7 | 743.7 | 447.0 | 350.0 |
| HS x D | 1095.0 | 775.0 | 585.0 | 350.0 |
| MS x MS | 1470.7 | 1148.0 | 2167.7 | 1884.3 |
| MS x D | 1836.0 | 1500.0 | 3855.3 | 2420.3 |
| D x D | 1852.0 | 1916.0 | 8103.0 | 7328.0 |

2026-12-02 历史 Beneš 默认版与 `--dsp=true` 两份部署 RTL 均通过完整顶层 Verilator lint（`-Wno-fatal`），没有 error，仍有位宽/常量比较 warning；Tcl 综合/实现入口只做了静态流程检查。最终结构仍为 8 个 Beneš 求解器、8 个数据 fabric、4 棵共享 MRN、4 个 523-bit command FIFO。默认部署文件的 SHA-256 记录在 `target/area-deployment-manifest.json`，原始 v0.92 的独立部署文件保存在 `target/area-v092-baseline`，可与新部署目录在相同 Vivado 设置下综合比较。

用户提到的 3289/4513 周期属于另一组运行记录；当前仓库默认 small 的矩阵和样本得到的数值见 7.1，不能把不同参数和 workload 的绝对数值混用。保持周期的硬约束应由同一输入、相同反压与时钟下的新旧逐项比较来判断。面积下降、最高频率和布线后的实际收益仍待 FPGA 工具测量。

## 9.3 v0.95 之后的保持周期面积优化（2026-12-03）

本轮从 `optimize/v0.92-area` 的 `90631e5`（v0.95）继续修改，没有回退硬件，也没有重新共享 A/B Beneš solver。用户提供的布线结果为 177171 LUT、84441 FF、88 BRAM、0 DSP，其中 MRN 46260 LUT、cache 25115 LUT、TrGT 预取调度 22489 LUT、八个 Beneš solver 14658 LUT。这些是外部 v0.95 基线，不是本轮测得的面积；不同重建层次可能合并逻辑，不能直接相加估计节省量。

本轮实际修改如下：

| 源码 | 修改 | 等价与周期约束 |
| --- | --- | --- |
| `DualModeMrnNode.scala` | 两个 operand 的加法前门控改为 `same ? resize(left + right) : 0` | 加法和截断保持同一有符号位宽；没有共享不同 node 的算术资源，没有增加寄存级 |
| `DualModeMrnTree.scala` | 将每个输出的 left/boundary/right 控制与宽数据选择分离，互斥选择用按位 AND-OR | 三个选择至多一个有效；全零选择时数据仍为零；有效 outer response 中的无效 lane 字段也保留原值 |
| `DualModeMrnNode.scala`、`DualModeRadixKMrnTree.scala`、`GustavsonRadixKMrnControl.scala` | 复用无符号 `row ## column` 比较 key | 与原 row 优先、column 次之的字典序一致，保留完整坐标范围 |
| `BankedReadCache.scala`、`TrIpTileController.scala` | 将已证明互斥的宽选择明确写成 `MuxOH.or` | cache 仍保留低编号优先；未改动可多选的 hitWays/invalidWays 仲裁 |
| `UnifiedEndToEndSystem.scala` | 新增 `CachedTrGtSourceDescriptor`，合并 A、B 基址、lineCount、lineBase 的寄存与读写译码 | 四字段原本同拍、同地址写入；保持组合读、各字段原初始化、双 group 和 refill reorder；独立更新的 valid/cursor 未打包进去 |
| `UnifiedEndToEndCycleSimulation.scala` | 增加 `--dsp=true` 和 `handshakeTrace` | DSP 仅使用已有 `use_dsp=yes` 提示，单独生成与验证，不更改默认部署或源码流水 |

SpinalHDL **1.7.0 的 `MuxOH(...)` 与 `MuxOH.or(...)` 不能混用**。前者在多路情况下先编码索引，选择全零时会选第 0 项；后者显式对各项 AND 后 OR，全零时得到零。本轮最初的 MRN 改写被逐拍对照发现有无效 lane 字段差异，改成 `.or` 后才通过。v0.95 的 cache/TrIP 已有互斥译码，但调用的是前者；本轮才明确生成 AND-OR 结构，不能把以前的写法再次计作本轮已测得的面积收益。MRN 没有取消中间无效数据清零。

TrGT 描述符仍使用寄存器：这里整理的是访问结构，没有将组合读取改成一拍 BRAM。没有缩小 8-bit 坐标、32-bit 累加或 72-bit paper 累加接口，没有增加控制状态，也没有减小 FIFO。加法后门控的目标是减少宽门控逻辑，不保证动态功耗降低；不同坐标时加法器的内部翻转可能增加，功耗仍需活动数据分析。

验证同时使用独立 v0.95 worktree 的真实 RTL 和本轮 RTL。基线只复制测试侧的 trace/CSV 导出代码，硬件保持 `90631e5`。端到端 CSV 的前 25 列保留，追加第 26 列 `handshakeTrace`：每个时钟沿前记录 descriptor、所有 DMA 读写请求/响应的 valid、ready，valid 时的完整 payload，以及 busy/done/error，生成 SHA-256。它包含 valid 且尚未 ready 的等待周期，因此不只是比较最终握手次数；未记录 valid=0 时的 payload。该方法提供有限仿真输入的逐拍证据，不是形式等价证明。

复现端到端验证与对照：

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --samples=3 --measurements=target/area-v096-after.csv'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --samples=3 --dsp=true --measurements=target/area-v096-dsp.csv'
python3 scripts/compare-cycle-measurements.py \
  --before target/area-v095-before-trace.csv --after target/area-v096-after.csv \
  --output target/area-v096-comparison.json
python3 scripts/compare-cycle-measurements.py \
  --before target/area-v095-before-trace.csv --after target/area-v096-dsp.csv \
  --output target/area-v096-dsp-comparison.json
```

基线 CSV 是本次运行保存在 `target` 下的产物，不是仓库自带 fixture；重新建立基线时，应在 `90631e5` 的独立工作目录仅加入同一份测试侧 trace instrumentation，再以相同参数运行。比较脚本要求 case 集合、字段列表和所有字段完全一致，拒绝空文件、重复 case 和缺失 trace；只比较平均周期不满足本轮验收。

本轮默认版实测：72 个 case（6 类 × 4 mode × 3 sample）全部通过矩阵校验，与 v0.95 的全部 26 列逐项相同，增加周期的 case 为 **0**；两份完整 CSV 的 SHA-256 都为 `72928cfd8b129f75b9d2e6337f4602674685327604d161fbd1dc89815bfe7f28`。当时总周期保持历史 Beneš 基线数值（见 `target/area-v095-before-trace.csv`），未用平均值掩盖单 case 变化；9.2 的表格现已更新为 crossbar 结果。结果保存在 `target/area-v096-comparison.json`。

DSP 提示版另跑 72 个 case，也通过全部矩阵校验，26 列与相同 v0.95 基线完全一致，CSV 校验值同上。对照报告为 `target/area-v096-dsp-comparison.json`。本轮合计 144 个端到端 case；Verilator 忽略物理 DSP 映射提示，因此这些结果证明当前 RTL 行为和握手保持，实际 DSP 使用与物理时序仍须 Vivado 验证。

两批定向回归共 **41 项通过**：`DualModeMrnNodeSpec`、`CachedTrGtPingPongSpec`、`BankedReadCacheSpec`、`TrIpTileControllerSpec`，以及 `TrapezoidPERowSpec`、`TrIpRouteRetrySpec`、`PERowStorageEquivalenceSpec`、`DualModeRadixKMrnSpec`。覆盖随机反压、四模式命令与无效分支、复位恢复、无解路由第二个 K tile 拆批、最终失败传播、双 group 多 outstanding/reorder、mapper 配置、128-lane 共享 radix-K MRN。新增 cell 测试对 32/72-bit 数值各检查 4096 组有效性/坐标/极值/溢出输入，并与软件计算的定宽有符号和、完整无符号坐标顺序比较。

独立 MRN 逐拍对照：

```bash
python3 scripts/compare-mrn-rtl.py \
  --before target/area-v095-before/UnifiedEndToEndSystem.v \
  --after generated-unified-small/UnifiedEndToEndSystem.v \
  --output target/mrn-v096-final
```

该对照执行 12000 周期，空间接受/输出为 4332/4327，temporal 输出为 3622；中途复位和终止时在途项使接受数与输出数不同，新旧记录一致。所有 ready/valid、有效空间响应（包含其中无效 lane 的字段）与有效 temporal 响应均一致。没有把无效字段从原比较中移除来通过测试。

默认部署与 DSP 变体分别生成到不同目录：

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small'
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small --dsp=true --output=target/area-v096-dsp'
```

默认目录三份 RTL 与 `target/area-v096-after` 的已验证文件逐字节相同；DSP 目录只作为独立候选。两版顶层均通过 Verilator `--lint-only -Wno-fatal`，没有 error，仍有位宽/常量比较 warning。默认版没有 DSP 提示，DSP 版每个共享 PE 模块有 16 条乘积 `use_dsp=yes` 声明。实际展开仍为四行 × 16 MAC、八个并行 Beneš solver、八个 A/B fabric 和四棵共享 MRN。Beneš 求解器及 SRAM 依赖文件与 v0.95 逐字节相同。部署文件、修改源码的 SHA-256 和两份周期对照记录在 `target/area-v096-deployment-manifest.json`；生成头中的 Git hash 仍指向当前基线 commit，应以该 manifest 区分尚未提交的优化版本。

实际面积比较仍使用 9.2 的 `scripts/synth-unified-fpga.tcl`，分别令 `FPGA_RTL_DIR` 指向 `target/area-v095-before`、`generated-unified-small`、`target/area-v096-dsp`，并使用三个不同的 `FPGA_OUT`。固定实际部署的器件、Vivado 版本、原时钟周期和其余实现约束；不要直接把脚本默认 10 ns 当作原部署时钟。先比较 Total/Logic LUT、LUTRAM、FF、BRAM、DSP，再检查相同时钟下 routed WNS。本地没有 Vivado、routed DCP 或板卡连接，尚不能报告本轮 LUT 净减少量、DSP 实际映射或上板频率。

## 9.4 v0.96 基线：合并预取 RAM、缩减 MRN 路由（2026-12-04）

基线为 `1112340`（v0.96）。本次保存并校验了上一轮验证的 RTL 和源码 SHA-256，基线 RTL 位于 `target/area-v097-before`。用户提供的 MRN 四行约 44447 LUT 仅用于热点定位，本地没有对应 routed DCP 或 Vivado；以下记录结构改动和行为验证，不能作为新的 LUT/频率实测结果。

**TrGT 预取 RAM 合并。** `CachedTrGtSubrowAdapter` 原来的 `2 × 4` 块预取 RAM，每拍只选中一个读端和一个写端。新增 `TrGtPrefetchLineRam.scala`，将两个 group 共 `2 × localBanks × localDepthPerBank` 条 line 保存在一份同步 1R/1W `TrapezoidSyncSram`，移除八路读数据选择和分 RAM 写使能译码。small 为 `128 × 256`，容量仍是 32768 bit/adapter；不是用缩减容量换面积。32-depth 时地址就是 `{group, slot}`，其中 slot 原有高位表示 bank、低位表示 bank 内 word；非二次幂 depth 则显式使用 `(group * banks + bank) * bankDepth + word`，保持原 bank/word 布局，不把合法地址重新解释成另一个槽。

不改变 `prefetchReadEnable`、`prefetchReadValid`、group/bank/slot ownership、valid 位图、response ID、refill 接受条件、FSM、仲裁或 FIFO。原来的数据读是一拍 `readSync`，新 SRAM 同样一拍读、无读使能时输出保持、同址同时读写返回旧值。读写使用不同端口，可以与下一 group 的 refill 同拍发生。`clear` 和 group 回收仍只清控制与有效位，不清数据 RAM。

**MRN 半宽数据路由。** 设 right child 有 `C` 条 entry，父 subtree 有 `2C` 条 lane，shift 为 `s`。旧路由在 `[0…0, right[0]…right[C-1]]` 上执行零填充左移，因此位置 `p` 对应的源为：

```text
r = p + s - C
0 <= r < C：使用 right[r] 的数据与 valid
其他情况：输出零
```

新的 `MrnRightChildRoute.scala` 使用 `C` 条 lane 的循环路由：第 `j` 层在当前项与 `(index + 2^j) mod C` 项间选择，使用 `s[j]` 控制。得到 `right[(p+s) mod C]` 后，用完整的 `0 <= p+s-C < C` 条件屏蔽回绕项。该条件转换为对同一个 shift 的常数阈值比较，跨输出复用，不引入每个输出位置的动态地址加法器。相等 head 仍只清 valid，数据字段保持原值；最后输出选择仍按原规则清零越界项。

所以所有 `s=0…2C-1` 都保持定义，包括 mapper 自定义 shift、空 child、禁用 node、反压时的 payload 和有效响应中的无效 lane 字段。该改动不改变 count/head/tail、programming port、reduction/temporal node 或流水级。例如根 subtree 宽 16 时，循环数据网络只处理 8 项、3 层；旧源码路由处理 16 项、4 层。这个比较只说明源码网络的结构规模，新增边界屏蔽和旧综合器对常量分支的裁剪都必须计入实际 PPA，不能据此给出 LUT 节省百分比。

**small 位宽暂不收缩。** 数学上，规范的 16×16 INT8 矩阵若每个 K 只出现一次，最多 16 个乘积之和位于 `[-260096, 262144]`，20-bit signed 足够，坐标 0…15 也只需 4 bit。但现有外部 CSR 数据记录允许完整 8-bit K/column，尚未在所有入口拒绝重复 K、重复坐标及超范围字段；temporal MRN 接口仍接受任意 32-bit partial，mapper 可编程配置也属于当前接口契约。tile 尺寸限制不是这些数据范围的证明。因此本轮保留完整 8/32/72-bit 接口和内部数值，不直接修改全局 `accumulatorWidth`。若下一轮启用 bounded-small 变体，需要独立且可检查的输入契约、边界适配，并证明 retry 只提交一次、跨 K-tile 总项数和 temporal partial 的来源；不能靠截位让越界数据静默回绕。

验证入口：

```bash
sbt -batch 'testOnly trapezoid.PrefetchAndMrnRouteEquivalenceSpec trapezoid.CachedTrGtPingPongSpec trapezoid.TrIpRouteRetrySpec trapezoid.DualModeMrnNodeSpec trapezoid.TrapezoidPERowSpec trapezoid.DualModeRadixKMrnSpec'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --samples=3 --measurements=target/area-v097-after.csv'
python3 scripts/compare-cycle-measurements.py \
  --before target/area-v096-after.csv --after target/area-v097-after.csv \
  --output target/area-v097-comparison.json
python3 scripts/compare-mrn-rtl.py \
  --before target/area-v097-before/UnifiedEndToEndSystem.v \
  --after generated-unified-small/UnifiedEndToEndSystem.v \
  --output target/mrn-v097-comparison
```

`PrefetchAndMrnRouteEquivalenceSpec` 是本轮新增测试。RAM 对照同时驱动旧八块 `readSync` 模型、新合并 SRAM 和软件 scoreboard，先写满所有槽位，再执行 4096 拍读写，覆盖两个 group、所有 bank、无读保持、同址冲突和跨 group 同拍读写；另外以 depth=6 验证非二次幂 bank 地址映射。路由测试使用 C=1/2/4/8/64，穷举全部 shift 和 dropHead，给输入任意 valid、坐标、目的地和值，逐项对照零填充模型，包含无效项的数据字段。

本轮还修正 `CachedTrGtPingPongSpec` dense-stream 用例的启动时序：先等待复位完成，再提交和采集 stream。原测试偶尔在复位前将随机初始化的 `result.valid` 记为额外结果；修复仅增加测试开始时的等待，不修改硬件复位，不过滤已开始测试的结果，不放宽原有 256 个结果的顺序、数值或完成条件断言。

本轮定向回归的 31 个不同用例全部通过：其中初轮有 30 项通过，修正上述测试启动问题后重跑 RAM/route/双 group 的 4 项并全部通过。包含 128-lane 共享 radix-K MRN、32/72-bit 极值、四 mode、随机反压、PE 流水延迟、无解 B 多播拆批及第二个 K tile 的完整结果。`target/mrn-v097-comparison/simulation.log` 记录 12000 周期的新旧 MRN 对照通过：4332 次空间接受、4327 次空间输出和 3622 次 temporal 输出；复位/结束时在途项也按相同规则处理，所有有效响应字段和握手逐拍一致。

small 端到端实测完成 **72 个 case（6 类 × 4 mode × 3 sample）**，全部矩阵校验通过。相对 v0.96 的 26 个 CSV 字段逐项相同，包括 `handshakeTrace`，增加周期的 case 为 **0**；两份 CSV 的 SHA-256 均为 `72928cfd8b129f75b9d2e6337f4602674685327604d161fbd1dc89815bfe7f28`。当时周期均值保持历史 Beneš 基线（见 `target/area-v096-after.csv`），没有减少 FIFO 或改变计时边界；9.2 的表格现已更新为 crossbar 结果。原始记录和对照报告为 `target/area-v096-after.csv`、`target/area-v097-after.csv`、`target/area-v097-comparison.json`。

部署已重新生成至 `generated-unified-small`，与 `target/area-v097-after` 的已验证 RTL 逐字节相同；Beneš 求解器和 SRAM dependency 文件与 v0.96 相同。顶层 Verilator lint 无 error，保留 70 条位宽/常量比较 warning（`-Wno-fatal`）。生成代码确认四个适配器分别使用一块 `WIDTH=128/DEPTH=256/RAM_STYLE=block` SRAM，四行共享 PE、八个并行 Beneš solver 和各 FIFO 深度保持。部署与源码校验值、周期对照和结构参数记录于 `target/area-v097-deployment-manifest.json`；这是当前工作区候选版本，没有新建 v0.97 Git tag 或提交。

默认部署生成命令仍是 `sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small'`，综合须同时读取同目录的顶层 `.v`、`TrapezoidSram.v` 和 `TrapezoidBenesRouteControl.sv`。面积对照使用 `scripts/synth-unified-fpga.tcl`，分别将 `FPGA_RTL_DIR` 指向 `target/area-v097-before` 和 `generated-unified-small`；固定原器件、时钟、Vivado 版本和完整部署约束，再比较 LUT/FF/BRAM/WNS。BRAM 提示不是实际映射结果，功能仿真周期不变也不等于布线频率已通过。

## 9.5 Crossbar 分发实验分支（2026-12-07）

从提交 `eb43179` 新建 `optimize/crossbar-distribution`，不改写原分支历史。基线部署 RTL 保存在 `target/crossbar-before`，保留上一轮 small 的矩阵、内存延迟、四模式、四 PE row、16 个 INT8 MAC/row、32-bit 累加、FIFO 容量、MRN 和同步 SRAM。此分支的目标是用直接 crossbar 替代整个 Beneš 控制及数据分发路径，测量求解等待和拆批的代价。

**物理结构。** `TrapezoidConfig.useBenesDistribution` 默认 false；在 `TrapezoidPERow` elaboration 时只选择一个分支：

```text
TrIP / sparse DenseIP：MFIU routes + packed A/B sources
                     → A crossbar / B crossbar
                     → 原 route FIFO → MAC → 共享 MRN → response FIFO

DenseIP full-fiber：原固定 lane 快路径 → MAC → 共享 MRN
TrGT / TrGS：原 Gustavson operand 选择 → MAC → 共享 MRN
```

每个 crossbar 输出以 MFIU 的源索引选择一个输入；输入重复出现不会争用路径。例如原先确认为 Beneš UNSAT 的 B 源映射 `[4,6,8,12,3,0,2,6,10,14,1,3]` 在 crossbar 中只需独立选择这些源，源 6/3 的多播与其他 lane 同拍完成。A/B 的任意有效映射不再触发 solver 搜索、backtrack 或路由无解拆批。MFIU 容量 overflow、非法源、MRN overflow 及其 controller 重试/失败处理仍保留，不能用 crossbar 把真正的失败变成成功。

默认生成的 PE 没有 A/B Beneš solver、restricted controller、route metadata/control cache、结果保存寄存器和 Beneš switch fabric；`benesPerformance` 外部端口及 CSV 列保留以兼容工具，在 crossbar 配置中为零，不是 crossbar 操作计数。`controlPrepareCycles` 为零，route/MAC/MRN/response occupancy counters 继续计数。响应 tag、mode、目的地和反压仍经原 FIFO/elastic pipeline，未缩减缓冲，也未增加额外流水级。

**为什么可能降低面积。** 删除了 small 四行共八份通用求解器，以及快速控制、控制缓存和控制字分发逻辑。另一方面，完整 crossbar 的数据选择规模约为 `O(N² × dataWidth)`，Beneš fabric 为 `O(N log N × dataWidth)`；数据网络本体可能变大，尤其 128 路。能否抵消控制器节省必须以同条件 routed LUT/FF/BRAM/DSP/WNS 测量，不能把删掉求解器的层次 LUT 直接当作最终净下降。无求解等待也不保证固定频率布线通过；当前保留原寄存边界，没有隐藏新增 DSP/网络 pipeline。

分别生成两种互斥硬件，默认部署采用 crossbar：

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small'
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small --distribution=benes --output=target/crossbar-benes-reference'
```

第一个输出为 `generated-unified-small/UnifiedEndToEndSystem.v`。生成器暂继续复制 `TrapezoidBenesRouteControl.sv` 以兼容现有 DC/Vivado 文件列表，但 crossbar 顶层不引用该模块，未实例化的文件不会变成八个硬件求解器。综合继续使用完整同目录文件集；不要将旧 `simWorkspace` 的 Beneš 版本与新依赖混用。Scala 中还保留 solver/fabric 源码和测试，便于独立对照，并不表示默认硬件仍包含它们。

真实 Verilator 端到端对照：

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --samples=3 --distribution=crossbar --measurements=target/crossbar-after.csv'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --samples=3 --distribution=benes --measurements=target/crossbar-benes-reference.csv'
python3 scripts/compare-distribution-measurements.py \
  --benes target/crossbar-benes-reference.csv --crossbar target/crossbar-after.csv \
  --output target/crossbar-comparison.json
```

每版运行 6 类稀疏度 × 4 mode × 3 sample = 72 个 case，均从 descriptor 接受到最终 C 写响应计时。各版独立与软件矩阵乘法校验，再比较相同 case 的 checksum、useful MAC 和周期。架构改变允许命令次数、缓存访问及 trace 变化，因此不要求 TrIP 的所有 26 列与旧版完全相等；对未改动路径仍检查周期及接口 trace。原 `scripts/compare-cycle-measurements.py` 是保持周期的全列等价工具，应仅用于确认显式 Beneš 对照仍复现 v0.97，不能拿它要求 crossbar 与旧求解器的等待时序相同。

测试新增 `CrossbarDistributionSpec`，覆盖 4/16/128 路任意多播、源/lane 有效位、INT8 极值及非法源错误；4 路枚举全部 256 个索引映射和 16 个 lane mask。`CrossbarPERowSpec` 复用 PE 的数值、四模式、tag、反压、溢出和延迟测试；其中两项显式 Beneš fault/cache 用例仍以 `true` 生成参考硬件，不冒充 crossbar 测试。`CrossbarRouteRetrySpec` 同时检查旧 UNSAT 反例直接成功且 retry=0、第二个 K tile 不丢失，以及注入不可恢复错误时仍向顶层报告失败。原 Beneš PE suite 保留；测试初始化先等待复位、在驱动后等待组合信号稳定，避免启动时的未初始化 valid/ready 被误采样，不过滤任何已提交响应或放宽结果断言。

本轮 35 项定向回归全部通过，运行入口为：

```bash
sbt -batch 'testOnly trapezoid.CrossbarDistributionSpec trapezoid.CrossbarPERowSpec trapezoid.CrossbarRouteRetrySpec trapezoid.TrapezoidPERowSpec trapezoid.PERowStorageEquivalenceSpec'
```

crossbar 的 72 个 small end-to-end case 均完成软件矩阵校验；相对 v0.97 同 workload 的 72 个记录，checksum/useful MAC 均保持，逐 case 周期增加数为 0。TrGT/TrGS 的 total/first-write 周期、读写次数及逐拍握手 payload trace 均与原版相同。TrIP 均值如下：

| Category | Beneš 周期 | Crossbar 周期 | 周期减少 |
| --- | ---: | ---: | ---: |
| HS x HS | 730.0 | 730.0 | 0% |
| HS x MS | 743.7 | 743.7 | 0% |
| HS x D | 775.0 | 775.0 | 0% |
| MS x MS | 1346.0 | 1148.0 | 14.71% |
| MS x D | 1636.0 | 1500.0 | 8.31% |
| D x D | 1938.0 | 1916.0 | 1.14% |

HS 类 TrIP 原本就主要走受限快路径，删除求解器没有减少原本不存在的等待。MS 类节省来自通用求解等待消失，以及真正不可路由批次不再需要因拓扑而拆分。DenseIp 在这组 workload 的各类别也均减少 22 cycle；稀疏 DenseIp 的兼容分发路径同样移除了通用求解等待，不能把 DenseIp 都解释成全 dense fast path。TrGT/TrGS 不使用 A/B 分发网络，周期保持。对照 JSON 记录每个 sample，不只比较均值；这些是 RTL 时钟周期，尚不是固定板级频率下测得的运行时间或能效。

显式 Beneš 对照也已重新运行 72 个 case，全部 26 列与 v0.97 相同，CSV SHA-256 保持 `72928cfd8b129f75b9d2e6337f4602674685327604d161fbd1dc89815bfe7f28`；报告位于 `target/crossbar-benes-reference-comparison.json`。两版共 144 个 end-to-end case 均通过矩阵校验。新 `scripts/compare-distribution-measurements.py` 的最终报告 `target/crossbar-comparison.json` 记录 27 个 case 周期下降、45 个保持、0 个增加；TrGT/TrGS 全部 CSV 字段相同，crossbar 全部 Beneš counter 列为零。没有将保持周期工具的失败记录当成架构加速证据。

默认 `generated-unified-small` 已更新，与已验证的 `target/crossbar-after` 三份 RTL 逐字节相同；公开顶层端口与 v0.97/Beneš 对照相同。生成层次确认四行共享 PE，每行两份 `OperandDistributionNetwork`，没有任何 Beneš solver/restricted controller/fabric 模块；参考版本则保留每行两份 solver 和 fabric、不实例化 crossbar。Verilator 顶层 lint 无 error，仍有 69 条位宽/常量比较 warning（`-Wno-fatal`）。结构、源码/部署 SHA-256 和对照结果记录在 `target/crossbar-deployment-manifest.json`。当前更改保存在新分支的工作区，没有创建新提交或 tag。

资源对照入口仍是 `scripts/synth-unified-fpga.tcl`。固定实际器件、时钟、Vivado 版本和 XDC，令 `FPGA_RTL_DIR` 分别指向 `target/crossbar-benes-reference` 和 `generated-unified-small`，`FPGA_OUT` 使用两个目录。本地没有 Vivado/目标板连接，未测得最终面积、最高频率或上板加速比。

## 9.6 外部调度数据通路、资源边界与回放（2026-12-10）

本轮基于回退后的 `f9d9e9a` v0.98，新增 `TrapezoidDatapath.scala` 和 `TrapezoidDatapathRtlGenerator.scala`。没有恢复 v0.99 的 cache 槽号队列修改，也没有修改完整系统的调度算法。`TrapezoidDatapathConfig` 只复用 `UnifiedEndToEndRtlConfig` 的 sizing；构造这些 Scala 配置不会实例化矩阵/CSR/调度硬件。

**保留的硬件。** 默认 small 为四行、每行 16 个 INT8 multiplier、32-bit accumulator、8-bit coordinate、完整 MFIU、A/B Beneš 路由求解/fast path/control cache/fabric、四级共享 MRN（包括 temporal 端口）、原 command/route/response FIFO 和各 PE occupancy counter。每行独立 buffer 为四 bank × 32 line × 4 word × 32-bit，共 2 KiB/row、8 KiB/四行。cache 保留原 small 的 14 client、4 cluster × 2 bank、每 bank 2 MSHR、64 set、128-bit line、两个 refill channel，总 data 容量 8 KiB，data RAM 的 BRAM 提示和响应 FIFO 保持原样。

cache 内部的 bank 仲裁、credit、MSHR、refill 响应匹配、顺序队列与 response FIFO 属于 cache 的必要控制，仍保留。PE 内部 Beneš solver 和 MRN 的状态/握手也保留。这里移除的是系统级任务调度，不是删掉部件运行所需的控制逻辑。

**不实例化的硬件。** 新顶层不含 `ModeSharedTileController`、`TrIpTileController`、`TrIpMatrixController`、`CsrGustavsonDescriptorFrontend`、`CachedTrGtSubrowAdapter` / array scheduler、`TrGtSubrowScheduler`、`TrGsSpatialRowScheduler`、`TrGsSpatialEngine`、`StreamingGustavsonTileEngine` 或 C DMA writeback。也不包含它们的 descriptor/cursor/partial accumulator/预取 RAM。外部负责矩阵分块、MFIU 容量预检查、B-column packing、行分配、buffer 地址与掩码、跨命令/跨 row 累加、refill 延迟服务和最终 C 组织。没有硬件将 cache response 自动送进 PE。

**公开接口。**

| 接口 | 协议与用途 |
| --- | --- |
| `commands(row)` / `responses(row)` | 逐行 ready/valid，原 `PERowCommand/PERowResponse`；保留 mode、responseTag、命令 endOfTile 及结果中的 endOfTile、overflow、目的 bank/word |
| `mrnProgram(row)` | 原 mapper programming Flow，无 ready；外部按 level/node/profile 提交合法控制 word |
| `temporalMrnInputs(row)(bank)` / `temporalMrnOutputs(row)(bank)` | 每行每 bank 独立 ready/valid；通过原共享 arithmetic node 执行 IP reduction / Gustavson merge；调用方维护旧 partial 的生命周期 |
| `localBuffers(row)` | `LocalBufferBus`；每 bank 一路带 byte mask 的写 Flow、一路读命令 Flow和下一拍读响应 Flow；没有 ready，回放器必须在 valid 拍捕获，不能用下游阻塞要求 buffer 保持该响应 |
| `cacheRequests(client)` / `cacheResponses(client)` | 原 cache 请求/响应 Stream，保留 requestId、wasHit、error；client 不再绑定某个内部 scheduler |
| `refillRequests(channel)` / `refillResponses(channel)` | small 为两路 Stream；外部提供地址对应的 line 数据，可乱序返回不同 bank，遵守 valid 保持及 ready 握手 |
| `cacheClear` | 只清 cache 的在途请求、有效位与统计；不是全阵列 abort；外部必须协调丢弃/取消的 refill |
| `controlPrepareCycles/routeCycles/macCycles/mrnCycles/responseCycles` | 原 PE 统计按行导出；为 occupancy，可相互重叠，不应相加当总延迟 |
| `benesPerformance` / cache busy、outstanding、hit/miss/refill | 原控制与存储统计，导出以便回放及资源对照 |

PE FIFO/MRN reset 使用顶层 `reset`；单独 `cacheClear` 不会清 PE 命令或 buffer。SRAM 无内容 reset，使用 buffer 数据前必须先写；更换 mode 不会自动清 partial 或重排结果。正常切换配置/任务时，由外部 drain 或显式协调 reset/programming，而不是假设一个全局 clear 会中止所有部件。

**Beneš 计量边界。** 第一版保留完整 `TrapezoidPERow`，所以 Beneš 模式仍包含 MFIU、源 packing、route-control/cache/solver 及真实 fabric，命令输入和原 PE 相同。没有实现纯 fabric 外部 switch-control 端口，也不能将当前数据通路面积当作“只有 Beneš 交换开关”。要测纯 fabric，应另建一个不实例化 MFIU/solver 的版本，并由外部同时提供 A/B 源、switch control、lane valid、坐标、destination、tag 和正确的 stall 对齐；该改动不属于本轮。

**生成及同配置对照。**

```bash
# 新数据通路：默认 small + DSP hint=true + Beneš；三份 RTL 在 generated-datapath-small
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=small'
# 原完整系统的同配置基线，另存，避免覆盖原 Crossbar 部署
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small --dsp=true --distribution=benes --output=target/datapath-full-baseline'
# 可选 Crossbar 数据通路，对应另一种资源边界
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=small --dsp=true --distribution=crossbar --output=target/datapath-crossbar'
```

新顶层为 `TrapezoidDatapath`，综合需读取同目录 `TrapezoidDatapath.v`、`TrapezoidSram.v`、`TrapezoidBenesRouteControl.sv`。`--dsp=true` 是原乘法信号的 `use_dsp=yes` 提示，不增加源码 DSP 寄存级，也不是实际 DSP 数的保证。原 `GenerateUnifiedEndToEndSystem` 默认仍为 Crossbar + DSP=false，与新数据通路默认配置不同，不应把原 `f9d9e9a-crossbar` 板测面积直接减去新 Beneš 数据通路面积来计算 scheduler 开销。

Beneš 容量够不代表任意多播都可路由：`response.overflow` 仍可能表示真实路由失败。新顶层不自动拆批或重试，外部必须先检查 overflow，失败批次不提交部分结果，再按 A/B fiber 拆分或明确报错。回放器的固定 24 个 workload 全部无 overflow，不代表已实现任意输入的外部 retry scheduler。

`--scale=scaled-paper`（一个 128-MAC PE）和 `--scale=paper`（128 行）也可用于新生成器；本轮实际生成/仿真的范围是 small，未声称完整 paper array 已通过生成、综合或实现。

Vivado out-of-context 入口新增 `FPGA_TOP`，旧默认值保持 `UnifiedEndToEndSystem`：

```bash
FPGA_TOP=TrapezoidDatapath FPGA_RTL_DIR=generated-datapath-small \
  FPGA_OUT=target/fpga-datapath-benes FPGA_PART=<实际器件> \
  FPGA_CLOCK_NS=<原PL周期ns> FPGA_ROUTE=1 \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
FPGA_TOP=UnifiedEndToEndSystem FPGA_RTL_DIR=target/datapath-full-baseline \
  FPGA_OUT=target/fpga-full-benes FPGA_PART=<同一器件> \
  FPGA_CLOCK_NS=<同一周期ns> FPGA_ROUTE=1 \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

DC 脚本也支持 `TOP_NAME=TrapezoidDatapath SYNTH_PROFILE=small scripts/scripts_trapezoid/run_dc.sh`，默认读取 `generated-datapath-small/TrapezoidDatapath.v`，输出到 `dc_output_datapath`。实际使用时仍需设置可用工艺库和时钟，不要把脚本默认 2 ns / 10 ns 当作已通过的目标频率。数据通路的公开端口很宽；这是内部硬件边界，真实上板还需要外部控制/存储/AXI wrapper，OOC 报告不包含这些 wrapper 或 host 调度资源。

**外部软件回放。** 新 `DatapathReplayCycleSimulation` 编译真实四行数据通路，所有调度仅在 Scala/宿主机执行，不会综合进 RTL。默认 Beneš + DSP、16×16，测试 HS×HS、HS×MS、HS×D、MS×MS、MS×D、D×D，HS 为 1/256≈0.39% 非零，MS 为 25%，每类各跑四 mode，共 24 个 workload。它使用独立于原 7.1 的确定性合成矩阵、单个样本和 host 调度，不能用绝对周期直接比较原表的三个样本均值。

每个 workload 分阶段执行：

1. 清 cache，将 A/B 的实际矩阵数据打包成 32 条 128-bit line；通过 14 个公开 client 冷读一遍、热读一遍，外部双 refill driver 提供延迟/反压，验证 32 miss + 32 hit。PE 命令使用返回的 cache 数据生成，不是只旁路喂 golden 数组。
2. 宿主机将命令分配到四个 PE：DenseIP 对单 A/B fiber 发 dense 命令；TrIP 尝试 2×2 fiber 打包，超过 16 有效乘法时由 host 拆成单 pair；TrGT 按四 subrow 组织 A 索引和 B head；TrGS 按单 A 与有序 B column 组织输入。命令保持 tag/endOfTile，独立行响应在随机反压下收集。
3. 外部为每个返回 product 显式发 temporal MRN 请求，选择相应 bank，把旧 partial 与新 product 送入同坐标归约/merge，验证返回值和 consume。宿主机保存并反馈 old partial，不实例化 Gustavson accumulator。
4. 各行 partial matrix 写入对应 local buffer：每条 line 分两次 byte-mask 写覆盖上下半字节，之后连续读回，验证每 bank 下一拍 Flow valid 和完整 line 数据。最后由软件将四行 partial 相加，与完整矩阵乘法 golden 比较；跨 PE 最终求和及 C DMA 不属于该 RTL。

```bash
sbt -batch 'Test/runMain trapezoid.DatapathReplayCycleSimulation --measurements=target/datapath-replay.csv'
sbt -batch 'Test/runMain trapezoid.DatapathReplayCycleSimulation --distribution=crossbar --measurements=target/datapath-replay-crossbar.csv'
sbt -batch 'testOnly trapezoid.TrapezoidDatapathSpec'
```

导出字段及含义：

| 字段 | 计时范围 |
| --- | --- |
| `cacheCycles` | cold/warm 两次 cache request/response 回放，包含外部 refill 延迟与反压 |
| `pePhaseCycles` | host 开始提交该批 PE 命令，到最后一条响应被接受，包含发射空闲和 backpressure |
| `peWindowCycles` | 第一条 PE command 的 fire，到最后 PE response 的 fire，含首尾两拍；允许多行/多命令在途，不是单命令裸延迟 |
| `temporalCycles` | host 逐批反馈旧 partial 并接受 temporal 响应的阶段，包括注入的反压 |
| `bufferCycles` | 所有行/bank 的掩码写及同步读回；当前回放固定 49 cycle |
| `replayCycles` | 从 cacheClear 开始，到最后 buffer Flow 读响应；阶段刻意串行，因此等于 1 clear cycle + cache + PE phase + temporal + buffer |
| `commandCount/refillTransfers` | host 实际提交的总命令及外部 refill 握手数，不由公式代替仿真计时 |

这些计数均来自 Verilator 时钟边沿；software 生成命令的 CPU 耗时没有转成硬件 cycle。`replayCycles` 包含所定义 host 回放策略的空闲时间，但不包含 host 计算耗时、AXI/PCIe/PS 通信、描述符/CSR 扫描、矩阵 tiling 的硬件状态机、全局 scheduler、跨行最终求和或最终 C 写响应。它既不是理想全重叠吞吐，也不是 `EndToEndCycleSimulation.totalCycles`。不应把 replay 总数与完整系统总数直接相减，宣称差值都是 scheduler 周期。

原完整系统验证仍用：

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --dsp=true --distribution=benes --samples=3 --measurements=target/datapath-full-baseline.csv'
```

该结果包含原完整系统的所有调度与最终 C 写响应，应与相同系统/输入基线比较；新数据通路不再提供“接收矩阵 descriptor 就自动 done”的接口。

**本轮实测。** 默认 Beneš + DSP 和可选 Crossbar + DSP 两份数据通路各通过 24 个 RTL 回放 case，共 48 个；cache 数据、PE mode/tag/endOfTile、temporal 值和 consume、所有行/bank 的掩码写/一拍读回及软件矩阵 golden 均通过。默认 Beneš 的 `peWindowCycles`（单样本、host 固定调度，四行合计批次）为：

| Category | DenseIp | TrIp | TrGt | TrGs |
| --- | ---: | ---: | ---: | ---: |
| HSxHS | 217 | 61 | 14 | 13 |
| HSxMS | 216 | 60 | 16 | 10 |
| HSxD | 213 | 59 | 16 | 13 |
| MSxMS | 217 | 219 | 141 | 45 |
| MSxD | 213 | 445 | 458 | 110 |
| DxD | 217 | 217 | 1801 | 425 |

同一回放的 `replayCycles`（含 cache、temporal、buffer 和回放反压）为：

| Category | DenseIp | TrIp | TrGt | TrGs |
| --- | ---: | ---: | ---: | ---: |
| HSxHS | 320 | 166 | 119 | 115 |
| HSxMS | 326 | 164 | 130 | 121 |
| HSxD | 336 | 173 | 128 | 124 |
| MSxMS | 450 | 462 | 401 | 308 |
| MSxD | 593 | 793 | 1158 | 812 |
| DxD | 613 | 612 | 4291 | 2919 |

原始记录为 `target/datapath-replay.csv`、`target/datapath-replay-crossbar.csv`。DenseIP 固定遍历 512 个 pair/K-tile 命令，TrIP 尝试 2×2 打包且可能等待 Beneš 控制，TrGT 通过逐 head 入口、TrGS 使用直接入口，所以不能从本表推导“移除 scheduler 后恢复论文模式排序”。表中的调度、访存重叠和反压均由回放器选择，实际外部 scheduler 改动会改变周期。

`TrapezoidDatapathSpec` 将新顶层的 PE/temporal/program/buffer 接口与独立原 PE/buffer 同拍驱动 6000 cycle，含随机四 mode、输入保持、输出阻塞、配置写入、中途复位、并发 temporal 请求、掩码写和同步读。逐拍 ready/valid 及有效响应字段相同，记录 2551 个 command 接受、2534 个 PE response 接受、1412 个 temporal 输出接受；差值包含中途复位及测试结束在途项，两个实现一致。测试先初始化 SRAM，未比较未写数据的随机初值。该证据针对接口连接没有额外寄存/等待，不是任意输入的形式证明。

同配置的完整系统也完成 72 个 case，其全部 26 个 CSV 字段与既有 Beneš 基线相同（包括 interface trace），对照报告为 `target/datapath-full-baseline-comparison.json`；没有改动完整系统控制器来制造数据通路的加速。生成的 Beneš/Crossbar 数据通路均需在目标工具综合后才能给出 LUT/FF/BRAM/DSP、频率或功耗。本地未运行 Vivado/DC，也未重新上板；综合脚本仅完成静态流程检查。

默认 Beneš 生成层次已核对：4 个 `TrapezoidPERow`、4 个 `BankedLocalBuffer`、1 个 `ClusteredReadCache`（内部 4 个 `BankedReadCache`）、4 个 MFIU、4 棵共享 MRN、8 个通用 Beneš solver、8 个 restricted controller 和 8 个真实 fabric；不含 Crossbar 和任何 scheduler/frontend/writeback。Crossbar 变体以 8 份 `OperandDistributionNetwork` 替代全部 Beneš 控制/数据模块。两版各有 cache 的 16 个同步 data/tag SRAM 和 local buffer 的 16 个 masked SRAM 实例；这些是 RTL 实例数，不等于 FPGA BRAM primitive 数。

两版 `TrapezoidDatapath` 顶层均通过 Verilator lint（`--lint-only -Wno-fatal`），无 error；Beneš 有一条原 solver 的位宽 warning，Crossbar 无 warning。Vivado Tcl 和 DC launcher 分别检查了两个顶层的文件/输出路径及命令传递，使用的是 stub，不能当作真实综合成功。部署文件、源码、回放 CSV、完整系统对照及结构校验记录于 `target/datapath-deployment-manifest.json`。本轮新文件与脚本改动在工作区，未提交或推送；原 `generated-unified-small` Crossbar 部署目录保持原样。

## 9.7 Medium：16 行 × 128 MAC、Crossbar（2026-12-13）

本轮从 `6949b3b`（分离 PE row 的 v0.99）继续，扩展的是外部调度 `TrapezoidDatapath`，不是重新接入 Unified scheduler。用户确认 fiberWidth 也由 8 扩为 128。`16×128` 表示物理 PE 行数与每行 MAC 数，不表示矩阵必须为 16×128，也不代表论文 128×128 全阵列。

| 配置 | small 数据通路 | medium 数据通路 |
| --- | ---: | ---: |
| PE rows | 4 | 16 |
| MAC/row | 16 | 128 |
| 总乘法器 | 64 | 2048 |
| fiberWidth | 8 | 128 |
| maxFibers（A/B 各自上限） | 2 | 2 |
| 数据/累加/坐标位宽 | 8/32/8 | 8/32/8 |
| outputLanes / cacheLineWords | 4/4 | 4/4 |
| local bank 数/每 line word 数/depth | 4/4/32 | 4/4/32 |
| local buffer/row | 2 KiB | 2 KiB |
| local buffer 总容量 | 8 KiB | 32 KiB |
| command FIFO / route FIFO | 深度 4 / 2，均 latency=1 | 同左，宽命令用同步切片 |
| responseFifoDepth | 2 | 2 |
| MRN levels / spatial arithmetic nodes per row | 4 / 15 | 7 / 127 |
| cache client / cluster / 总 bank | 14/4/8 | 14/4/8 |
| cache data 容量 / line | 8 KiB / 128 bit | 8 KiB / 128 bit |
| 每 bank MSHR / refill channel | 2/2 | 2/2 |
| datapath 生成器默认分发网络 | Beneš（可指定 Crossbar） | Crossbar（可显式指定 Beneš 对照） |
| DSP 提示默认 | true | true |

medium 从实际生成器的 small sizing 复制，仅改 peRows/macLanes/fiberWidth 及宽命令缓冲实现标志；没有复制 `TrapezoidConfig.paper` 的 INT32、72-bit accumulator、16-word line、大缓存、深 FIFO 或 128 行。`TrapezoidConfig.small` 自身是另一个旧默认 sizing，本表的 small 指 `TrapezoidDatapathConfig("small")`。cache client 数保持 14，因为外部调度的数据通路不要求每行绑定专属 cache client；外部可复用这些端口，多行扩展不会自动增加 cache 带宽。

保持 `cacheLineWords=4` 也意味着当前 Gustavson PE 命令一次仍只有四个 B operand：TrGT/TrGS 单命令不会自动使用全部 128 个 multiplier。128 路全宽主要由 DenseIP/TrIP 的 MFIU 分发路径使用；四 temporal subrow 的 A 索引间距从 4 变成 32。若后续目标是让 Gustavson 也满用 128 lane，需要另行扩展 B 输入/分发和 MRN ingress，不能把本轮 2048 个物理乘法器数直接当作四模式都能持续达到的乘法吞吐。

**流水和 FIFO。** 原 `macLanes > 64` 分支会自动采用 paper 的两级入口寄存器和一级 route 寄存器。本轮新增 `useWidePePipeline`（旧配置默认 true），仅 medium 设为 false，以继续使用 small 的 command FIFO 深度 4、route FIFO 深度 2 和一拍首项延迟。MRN 按 128 lane 自然扩为 7 级；无 temporal 抢占和 backpressure 的 IP 基线为含接受拍 12 拍（原 small 为 9），所以扩大硬件不代表单命令延迟保持 small 的拍数。响应 FIFO 和 temporal 仲裁不变。

medium 的 union command 为 4651 bit（7-bit 公共头 + max(4644-bit TrIP, 3328-bit Gustavson)）；SpinalHDL 1.7 拒绝单个超过 4096-bit 的位向量。`PERowCommandFifo` 对此分成 2048/2048/555-bit 三份深度 4、latency=1 的 FIFO，按每个字段的位区间打包/解包，避免构造一个超宽 asBits。所有 slice 同拍入队/出队，顶层 ready/valid 以整条命令为单位。每项仍独立保存 mode/endOfTile/tag；这是宽字的物理切片，不是多条命令、串行传送或新增流水。small 的 523-bit FIFO 路径原样保留。

**生成 medium。**

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium'
# 等价的显式配置
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium --distribution=crossbar --dsp=true'
# 如果需要 LUT multiplier 对照，另存目录
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium --distribution=crossbar --dsp=false --output=target/datapath-medium-lut'
```

输出到 `generated-datapath-medium/TrapezoidDatapath.v`，须同时读取同目录 SRAM 和 Beneš dependency 文件。Crossbar 顶层不实例化任何 Beneš solver/fabric；仅保留依赖文件以兼容现有综合脚本。新的 medium 配置当前只适用于数据通路/外部回放；`GenerateUnifiedEndToEndSystem --scale=medium` 尚不是已实现入口，不应将 medium 输入原完整系统 sizing 函数。

DC 支持 `TOP_NAME=TrapezoidDatapath SYNTH_PROFILE=medium scripts/scripts_trapezoid/run_dc.sh`，输出 `dc_output_datapath/medium_dc_output`。Vivado 脚本新增 `FPGA_SCALE`（默认 small），支持：

```bash
FPGA_TOP=TrapezoidDatapath FPGA_SCALE=medium \
  FPGA_OUT=target/fpga-datapath-medium FPGA_PART=<实际器件> \
  FPGA_CLOCK_NS=<原PL周期ns> FPGA_ROUTE=1 \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

原 small RTL 目录和脚本默认值继续保留。16×128 意味着 32 倍乘法器数量、32 份 128×128 A/B Crossbar 与 16 棵 127-node MRN，外部宽端口也增加；2048 个 multiplier 的 DSP 提示不能直接等同于最终 DSP primitive 数。是否能放入目标器件、固定时钟是否通过、cache 是否成为瓶颈，需要实际综合/布局布线及 workload 测量，不能用生成成功推断可上板。

**验证入口。**

```bash
sbt -batch 'testOnly trapezoid.MediumDatapathSpec trapezoid.PERowCommandFifoSpec trapezoid.PERowStorageEquivalenceSpec'
sbt -batch 'Test/runMain trapezoid.DatapathReplayCycleSimulation --scale=medium --measurements=target/datapath-replay-medium.csv'
```

`MediumDatapathSpec` 检查 medium 的缓存配置与 small 完全相同，使用随机四模式命令、阻塞和中途复位验证切片 FIFO 与原 small-style FIFO 的 ready/valid 时序，并比对全部 mode 有效 payload。单 medium PE 使用 -128×-128 的 128 项点积，验证 128 个 MAC 的和为 2097152（32-bit），并用随 coordinate 变化的 signed INT8 值核对源索引分发；另验证跨 64-lane 边界的 sparse mask、完整 8-bit 输出坐标、tag/endOfTile、12 拍 IP 基线及连续 17 拍响应阻塞保持。两条 A fiber × 两条 B fiber 的满 128-MAC 用例进一步验证全部源槽及四个输出坐标。

medium 外部回放仍使用原 small 的 16×16、单样本、六类稀疏度矩阵，便于检查同一驱动与 cache/buffer 协议；每条 fiber 用零补齐到 128，因此该回放不是 128×128 性能或全 lane 利用率测试。所有 16 行均参与 DenseIP/TrIP 批次，HS Gustavson 仅有少量命令时部分行自然空闲。buffer 每行仍存 16×16 partial，符合 2 KiB 容量；不把更大 partial matrix 静默写回同一地址。整条 128-lane 的有效运算由上述 PE 定向用例覆盖，实际大矩阵性能需另行规划外部切块和容量策略。

medium 回放以 `/*verilator hier_block*/` 标记真实 PE RTL，使用 Verilator 分层编译，避免同时展平 16 份 128-lane 网络的内存峰值。每个 PE 的状态仍独立、cache/refill/buffer 仍为真实 RTL；没有将周期替换为软件公式。该标记只写入 `simWorkspace/medium-datapath-rtl` 的仿真副本，发布的 `generated-datapath-medium` 不带此标记。单独 lint 选择真实 `TrapezoidPERow`，完整 medium 顶层的检查由分层 Verilator 构建与回放完成；不宣称已完成一次低内存的全顶层展平 lint。

**本轮实测（2026-12-13）。** 完整 16×128 medium Crossbar 顶层的 Verilator 构建和 24 个矩阵回放全部通过。移除上述分层标记后，仿真源与发布 RTL 逐字节相同；发布顶层 SHA-256 为 `3ff208d34e15e2545ffdcafa3833527791b49fbc385fdf8cf9b592ceac2573e9`。层次展开核对为 16 PE、16 local buffer、32 Crossbar、4 banked cache，Beneš solver/fabric 和外部调度器实例均为 0。SRAM 依赖文件与源码一致，实际 DSP/BRAM primitive 数仍需综合确认。

下表只列 `replayCycles`，原始分阶段计数在 `target/datapath-replay-medium.csv`。计时为 `1 拍 cache clear + cacheCycles + pePhaseCycles + temporalCycles + bufferCycles`；软件串行组织各阶段，软件运行耗时不计入周期，没有 Unified 描述符/CSR/DMA/C 写响应阶段。

| 16×16 回放矩阵 | DenseIP | TrIP | TrGT | TrGS |
| --- | ---: | ---: | ---: | ---: |
| HS × HS | 143 | 126 | 120 | 118 |
| HS × MS | 140 | 126 | 130 | 124 |
| HS × D | 141 | 130 | 133 | 128 |
| MS × MS | 177 | 152 | 203 | 170 |
| MS × D | 178 | 156 | 378 | 292 |
| D × D | 175 | 163 | 1162 | 817 |

每个 case 验证 32 次 cold refill、32 次 warm hit，以及反压下的命令/响应顺序、temporal 累加和所有行本地 buffer 的掩码写入/同步读回。该表反映当前外部回放策略、16×16 输入和保留的四 B operand 命令宽度，不代表论文模式排名或 128×128 矩阵吞吐。DC/Vivado 仅完成脚本路径/参数静态检查，尚无 medium 综合、布线或上板资源结果。

`MediumDatapathSpec` 最终 3 项全部通过；原 `PERowCommandFifoSpec` 和 `PERowStorageEquivalenceSpec` 两项也通过。small Crossbar 重新生成到 `target/medium-small-regression`，未覆盖原发布目录；其 24 个回放结果与原 `target/datapath-replay-crossbar.csv` 的全部 12 列逐项相同，CSV 逐字节一致，周期增加项为 0，SHA-256 均为 `f73da08114dcaa4e8de41204aeee5a6cca313fc658014f0a44c04feb300e91b3`。对照记录为 `target/medium-small-comparison.json`；配置、生成文件哈希、层次和验证边界记录为 `target/medium-deployment-manifest.json`。

## 9.8 Medium external-benes：外部控制字与混合乘法映射（2026-12-14）

本轮以 `fc1baa7`（v0.100 medium 16×128）为基线。新配置仅改变操作数分发控制来源、命令内的控制字段和 multiplier 映射提示。每行 128 条 signed INT8×INT8 并行 lane 保留，16-bit 乘积按原逻辑符号扩展到 32 bit，进入原 MAC 寄存器和 7 级 MRN；command/route FIFO 深度仍为 4/2，response 深度仍为 2。buffer、cache 和 TrGT/TrGS 的四 B operand 供数路径沿用 medium。

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium --distribution=external-benes --dsp=true'
```

默认输出 **`generated-datapath-medium-external-benes/TrapezoidDatapath.v`**，避免覆盖 `generated-datapath-medium` 的 Crossbar 基线。仍须同时读取同目录 SRAM/dependency 文件；dependency 文件存在不代表其 solver 被实例化。`external-benes` 当前是外部调度 datapath 的 medium 配置，原 Unified 系统生成器不支持此命令格式。

`TrapezoidDatapathConfig.forDistribution` 设置 `useBenesDistribution=true`、`externalBenesControl=true`、`lutMultipliersPerRow=8`。`TrapezoidPERow` 在 elaboration 时选择独立 external 分支：只例化两份 `BenesDistributionFabric`，直接使用当前 FIFO 队首命令的控制字，不例化在线/快速求解器、控制缓存、搜索结果寄存器或求解等待状态。DenseIP 单 A/B 满掩码继续直接供数；TrGT/TrGS 忽略控制字。公开 Beneš 搜索 counter 与 `controlPrepareCycles` 为零；route/MAC/MRN/response counter 保持。

**命令格式及控制位布局。** 仅 external 配置的 `TrIpPayload` 新增 `aControls`、`bControls`，各为 `128 × (2 log2 128 − 1) = 1664 bit`。原配置不生成这两个字段，因此不改变 small/Crossbar/内部求解器配置的命令 ABI。external 的 union command 为 `7 + max(4644 + 2×1664, 3328) = 7979 bit`，分成 2048/2048/2048/1835-bit 四份同步 FIFO；所有片段始终同拍入队/出队，控制字与 fiber 共用 mode/tag/背压生命周期，不额外插入流水。

控制字采用现有 fabric 的**递归布局**，不能直接按物理 stage 编号线性填入。对 N 路子网，从低位依次为 N 个 first-stage select、upper child 的完整控制字、lower child 的完整控制字、N 个 last-stage select。N=2 时只有两个独立输出 select。每个 2×2 开关有两个独立选择位，可以直通、交换或复制；整个网络仍不能实现任意多播。

**外部调度契约。** MFIU 仍在 PL 内完成 mask 交集、压紧及 source-index 展开。控制字必须对应其 A-major、B-major、coordinate 递增的有效 product 顺序，以及参与交集的源值压紧后的物理索引，不能直接把原始 coordinate 当 source index。128 路的展开是 `[index(4:3), index(6:5), index(2:0)]`。外部必须用同一批 masks 和 valid flags 生成、验证 A/B 控制字；valid=false 的 fiber 在软件模型中传 mask=0。

新增 `ExternalBenesSchedule` 是主机/mapper Scala 代码，不是可综合 Component：

```scala
val cfg = TrapezoidDatapathConfig.forDistribution("medium", true, "external-benes").core
val schedule = ExternalBenesSchedule.prepare(cfg, aMasks, bMasks)
// aMasks/bMasks 均为两项 Vector[BigInt]，无效 fiber 对应 0。
// Some(s): 将 s.a / s.b 与这些 fiber 一起写入 command.trip.aControls / bControls。
// None: 拆分 A/B fiber 批次，再重新 prepare；不能把 None 替换成 0。
```

软件采用输出 occurrence 冲突图、连通分量方向回溯和子网递归，保留 repeated-source multicast 的搜索语义；生成成功后会以 fabric 模型独立回放检查。`mfiuMappings` 可供已有外部 mapper 对接，`evaluate` 可检查已有编译器的控制字。默认搜索预算为 1,000,000 节点；耗尽预算会抛出明确异常，表示尚未完成求解，不等同于证明无解。外部可离线重试、更换求解器或拆分为单 A×单 B 部分排列。回放驱动在容量溢出或确实无解时采用单 fiber pair 拆分，保持所有结果坐标。

PL **不重新验证控制字是否选中了期望源**，也不因外部传错控制字自动发起 retry。MFIU 容量溢出等既有 overflow 检查保留，但无法代替控制字校验。外部需在提交前验证路由，并负责把全部拆分任务结果正确累加。这样节省的是在线求解硬件；准备控制字的 CPU 时间、控制字传输及调度开销转移到了硬件周期边界之外，比较端到端性能时必须单独计入。

**DSP/LUT。** lane 0–119 的乘积线标记 `use_dsp="yes"`，lane 120–127 标记 `use_dsp="no"`，没有改变数值位宽、lane 并行度或寄存器边界。16 行的映射目标为 1920 DSP lane + 128 LUT lane。按用户给定 Z19 的 1968 DSP 预算，名义余量为 48；这是综合意图，不是已实测 primitive 用量。此轮不能据此断言整机在该器件上可布局布线或达到原频率；命令 FIFO 每行还增加了 3328×4 bit 的逻辑存储量，必须一起纳入面积评估。

综合时显式选择新目录：

```bash
TOP_NAME=TrapezoidDatapath SYNTH_PROFILE=medium \
  RTL_FILE="$PWD/generated-datapath-medium-external-benes/TrapezoidDatapath.v" \
  OUTPUT_ROOT="$PWD/dc_output_datapath_external_benes" \
  scripts/scripts_trapezoid/run_dc.sh

FPGA_TOP=TrapezoidDatapath FPGA_SCALE=medium \
  FPGA_RTL_DIR="$PWD/generated-datapath-medium-external-benes" \
  FPGA_OUT=target/fpga-medium-external-benes FPGA_PART=<Z19实际器件型号> \
  FPGA_CLOCK_NS=<原PL周期ns> FPGA_ROUTE=1 \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

验证入口：

```bash
sbt -batch 'testOnly trapezoid.ExternalBenesSpec trapezoid.ExternalBenesMediumSpec trapezoid.PERowCommandFifoSpec trapezoid.PERowStorageEquivalenceSpec'
sbt -batch 'Test/runMain trapezoid.DatapathReplayCycleSimulation --scale=medium --distribution=external-benes --dsp=true'
```

外部回放仍为 16×16 矩阵、四模式×六类稀疏度，计时口径沿用 9.7，控制准备在软件端执行。它不是 Z19 上板测试，也不是 128×128 大矩阵吞吐测量。

本轮上述单元验证已通过 **10 项**：4 路含无效 lane 的 625 种映射与 4096 种 fabric 控制穷举对照、128 路 56 组控制/fabric 用例、历史真无解批次和单 fiber 拆分、四模式混发的逐拍 Crossbar 对照、medium 满宽乘法及四坐标归约、带外部控制字的 FIFO 反压/复位，以及原命令存储两项回归。生成的单 PE RTL 已核对乘法提示准确对应 0–119 的 120 个 `yes` 与 120–127 的 8 个 `no`。

**完整顶层实测。** external-benes 的 16×128 真实 Verilator 分层构建及四模式×六类稀疏度 **24 个矩阵回放全部通过**，包括 cache/refill、temporal 累加、本地 SRAM 掩码写入及同步读回。发布 RTL 的 SHA-256 为 `7faf56955f2640b0739f39539d5d0683696c9c2a5c07a67fba99eea9111b149a`；去掉仿真分层注解后，两份 RTL 逐字节相同。层次检查确认 16 PE、32 Beneš fabric、0 Crossbar、0 route solver，且没有路由控制缓存；独立 PE lint 通过。该结构检查不等于 FPGA 资源利用率报告。

| 16×16 回放矩阵 | DenseIP | TrIP | TrGT | TrGS |
| --- | ---: | ---: | ---: | ---: |
| HS × HS | 143 | 126 | 120 | 118 |
| HS × MS | 140 | 126 | 130 | 124 |
| HS × D | 141 | 130 | 133 | 128 |
| MS × MS | 177 | 152 | 203 | 170 |
| MS × D | 178 | 172 | 376 | 289 |
| D × D | 178 | 161 | 1162 | 816 |

原始 `replayCycles` 和分阶段数据在 `target/datapath-replay-medium-external-benes.csv`，对照 9.7 的 Crossbar 数据。**TrIP 在 MS×MS 有 1 个打包批次无解，64 条命令拆分为 67 条；MS×D 有 40 个打包批次无解，64 条拆为 184 条，PE window 从 16 增至 29，回放总周期从 156 增至 172。** 这是相对于 Crossbar 的可路由性代价，不能通过外部预生成消除；也不能忽略失败批次或伪造成功控制字。此处采用单 A×单 B 的保守拆分，后续外部 mapper 可评估单 B 或其他可路由划分减少子批次。

其余 case 的少量阶段周期变化来自连续运行时绝对 cycle 上的周期性反压/回填相位，不应当解读为 TrGT/TrGS 硬件因切换 Beneš 而加速。新增控制字没有增加 PE 寄存器级，定向无阻塞 IP 仍为含接受拍 12 拍。软件准备控制字的耗时不在本表内，生成成功也没有证明 Z19 上布线可行、频率达标或 DSP primitive 数严格为 1920。

small Crossbar 的 24 项回归与原 `target/datapath-replay-crossbar.csv` 全部字段及文件字节一致，SHA-256 保持 `f73da08114dcaa4e8de41204aeee5a6cca313fc658014f0a44c04feb300e91b3`。完整记录为 `target/external-benes-deployment-manifest.json`、`target/external-benes-hierarchy.json`、`target/external-benes-medium-comparison.json` 和 `target/external-benes-small-comparison.json`。原 medium Crossbar 发布 RTL 也保持 9.7 的哈希，未被新变体覆盖。本轮没有执行 Vivado/DC 实际综合、布局布线或 Z19 上板。

## 9.9 静态 MRN control policy：保持周期的资源优化（2026-12-15）

本轮基线为 `40efad2`（v0.101 medium Beneš）。新增 `TrapezoidConfig.programmableMrn: Boolean = true`，medium datapath sizing 将其设为 false，Crossbar、内部 Beneš、external-benes 三种 medium 分发配置均适用。small、paper、原 Unified 配置保留 true。编译期布尔值不增加任何运行时 mux 或 CSR 状态。

`SpatialMrnControlMemory` 保留同一个接口和默认配置生成逻辑，仅在 true 分支中构造两套 profile 的 `controlWords`、`programmedValid`、写地址/写使能及 stored/default/profile 选择。false 分支直接将 `defaultConfig` 接到节点输出，因此没有控制存储寄存器或写译码；类名和组合 policy 层次仍可保留在 RTL，不能只看层次名称判断存储是否移除。

| 节点配置 | 静态版本 |
| --- | --- |
| programmed | false |
| mode / checkOrdered | IP profile 为 IpReduce/false；OrderedMerge profile 为 OrderedMerge/true |
| reduceOnEqual | true |
| subtreeBase / subtreeLength | 编译期 `node × subtreeCapacity` / `subtreeCapacity` |
| routeMode / routeShift | 0 / 0，保留原自然压缩距离 |
| temporalEnable / temporalOwner | 复用原默认静态端口映射；没有移动节点或新增算术单元 |

四种 dataflow 仍按命令选择对应 profile；输入中相同坐标的边界比较、OrderedMerge 顺序检查、数据动态压紧、head/tail metadata 和节点间路由仍然存在。关闭控制存储不会删除这些必要的数据相关逻辑。medium 仍为 127 个空间算术节点、7 级 elastic 流水；每行四个 temporal 端口继续复用原节点，竞争和背压优先级不变。此轮不改变 command/route/response FIFO、Beneš 控制字、MAC 位宽或 120 DSP + 8 LUT 的映射提示。

**接口契约。** `TrapezoidDatapath.io.mrnProgram` 和 PE/树的 programming port 保持原位宽与方向，静态版本忽略全部写入，不新增握手或错误响应。原 AXI 适配器可继续保留对应地址槽，但软件不能用该版本改变 reduceOnEqual、subtree/route 或 temporal ownership。这里是在“未使用节点编程”的部署契约下等价，不是与动态版本任意编程序列的全功能等价。外部 FPGA A53 源码不在本仓库，本轮没有声称重新核验其 main.c；默认配置假设由用户给定的软件使用方式支持。

**生成与对照。** 现有 medium 命令默认生成静态版本，输出路径不变：

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium --distribution=external-benes --dsp=true'
# 等价显式配置
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium --distribution=external-benes --dsp=true --programmable-mrn=false'
# 恢复可编程功能并另存，供同约束综合比较
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium --distribution=external-benes --dsp=true --programmable-mrn=true --output=target/medium-external-benes-programmable'
```

原 v0.101 动态 external-benes 发布顶层、依赖文件和回放 CSV 在本轮生成前备份至 `target/static-mrn-before/`。当前发布目录仍为 `generated-datapath-medium-external-benes`；无需改变 DC/Vivado 的 RTL 路径或外部接口连接。生成器打印 static/programmable policy，避免只根据文件夹名判断是否包含动态配置。

本轮重新生成的是 external-benes 发布目录；其他已有 RTL 目录仍是各自的历史快照，需重新运行生成器才会应用 medium 的新默认值。

验证入口：

```bash
sbt -batch 'testOnly trapezoid.StaticMrnEquivalenceSpec trapezoid.DualModeRadixKMrnSpec trapezoid.ExternalBenesMediumSpec'
sbt -batch 'Test/runMain trapezoid.DatapathReplayCycleSimulation --scale=medium --distribution=external-benes --dsp=true --measurements=target/static-mrn-medium-external-benes.csv'
```

`StaticMrnEquivalenceSpec` 将静态版本与动态版本的未编程默认状态连接到相同输入，逐拍比较 input ready、output valid、有效输出 payload，以及四个 temporal 端口的 ready/valid/有效 payload。16/128 lane 两种宽度覆盖四模式切换、空间/temporal 竞争、空项、顺序错误、全 INT32 数值、输出阻塞和中途复位；还持续向静态版本输入任意 programming write，确认写入被忽略。原 `DualModeRadixKMrnSpec` 保留动态节点编程可改变行为的测试，防止可编程分支被意外移除。medium PE 定向测试继续检查含接受拍 12 拍 IP 延迟、满宽 INT8 和四坐标输出。

用户提供的 44,860 LUT 是层次归属的排查范围，不能当作节省承诺。此轮需确认生成 RTL 不再有控制存储、逐拍/矩阵回归周期不变；实际 LUT/FF 净减少量及 WNS/Fmax 仍需相同器件、约束、工具版本下重新综合和布线。

本轮上述 **7 项单元测试全部通过**。逐拍对照在 16 lane 接收 404 条空间命令，四模式分别为 99/113/89/103；128 lane 接收 417 条，分别为 98/111/117/91。四个 temporal 端口在 128-lane 对照中分别完成 245/274/281/275 次响应，所有 ready/valid 和有效 payload 相同。复位会按原行为丢弃当时在途任务，因此接收与退休总数不要求跨复位相等。原动态编程行为、静态 medium 满宽计算和 12 拍 IP 延迟均通过。

**生成 RTL 的结构核对。** 静态 external-benes 顶层已重新生成，其顶层端口声明与 v0.101 备份逐项相同。7 个 `SpatialMrnControlMemory` 模块只剩组合常量/模式译码，没有可综合的 `reg`、时钟过程、`controlWords`、`programmedValid` 或 `programAddress`；`ifndef SYNTHESIS` 内的 enum 调试字符串不计作硬件存储。旧版每行 254 个 34-bit 控制字及 254 个 valid 位，共 8890 个声明存储 bit，本轮为 0；这些是 RTL 声明位数，不是综合后 FF 净收益。16 PE、32 Beneš fabric、0 online solver，以及每行 lane 0–119 DSP/120–127 LUT 提示保持。发布顶层 SHA-256 为 `50232c08772971726883ba3f04e612c221750eb9da533c36b0308d7fcebbb867`，独立 PE Verilator lint 通过；结构报告为 `target/static-mrn-structure.json`。

**完整顶层周期验证。** 静态 external-benes 的 16×128 真实 Verilator 分层构建完成，仿真副本去掉 `hier_block` 注解后与发布 RTL 逐字节相同。medium 四模式×六类稀疏度的 24 项矩阵回放全部通过，全部 12 个 CSV 字段与备份的动态版本逐项一致，CSV 逐字节相同，周期增加项为 **0**。数据为 `target/static-mrn-medium-external-benes.csv`，SHA-256 保持 `8c917495fc585b6673673a9b09d9e8662bcf1a053661fd7e3cd2b12bbbbd0c91`，各 case 的总周期及阶段周期沿用 9.8 的表格（包括原 MS×D TrIP 拆分代价，没有改变 mapper 或路由策略）。

small Crossbar 的 24 项回归也与原 `target/datapath-replay-crossbar.csv` 全部 12 列及文件字节一致，周期增加项为 **0**，SHA-256 保持 `f73da08114dcaa4e8de41204aeee5a6cca313fc658014f0a44c04feb300e91b3`。small 本身继续保留动态 MRN 功能，本轮检查公共代码改动未引入回归。两组对照记录为 `target/static-mrn-cycle-comparison.json`；本轮源码、RTL 哈希及验证边界为 `target/static-mrn-deployment-manifest.json`。

本轮没有运行实际 DC/Vivado 综合、布局布线或 Z19 上板，因此只能确认控制存储已从 RTL 中移除且上述仿真周期不变。不能宣称实际节省了 44,860 LUT，也不能从流水级不变推断 WNS/Fmax 一定保持。

## 9.10 Unified medium：恢复四模式共享调度（2026-12-21）

`UnifiedEndToEndRtlConfig("medium", true, true)` 新增完整系统 sizing。它与 9.7–9.9 外部调度 datapath 的 medium 是两个独立配置：保留后者的 `maxFibers=2`、8-bit coordinate、小 buffer 等参数，不通过改动后者恢复系统调度。Unified 使用以下候选部署参数；生成成功不等于已通过 U250 布线或 PCIe 集成。

| 项目 | Unified medium |
| --- | --- |
| 阵列/精度 | 16 PE × 128 signed INT8 MAC，32-bit accumulator，16-bit coordinate |
| A/B fiber / 输出 | maxFibers=4，fiberWidth=128，cacheLineWords=16，outputLanes=16 |
| 分发 | 内部 Beneš solver + fabric，externalBenesControl=false |
| 乘法映射 | DSP 提示全部 2048 lane，lutMultipliersPerRow=0 |
| MRN | 静态默认 policy，programmableMrn=false；保留四模式和 temporal 复用 |
| local buffer | 每 PE 4 banks × 128 lines × 4×32 bit=8 KiB，共 128 KiB，block RAM 提示 |
| TrGT source FIFO | 每 subrow 32 sources，depthPerSource=128/32=4，满足 ≥2 |
| cache | 512-bit/64 B line，4 clusters，每 cluster 4 banks×1024 sets×1 way，共 1 MiB |
| cache client | 2×4+16+2=26 |
| 并发 | 每 client 8 credits，每 bank 4 MSHR，全局 4 refill channels |
| 地址/请求 ID | 24-bit **line address**，13-bit requestId |
| Gustavson | fifoDepthPerSubrow=32，bPrefetchDepth=4，maxLinesPerRow=32，elementsPerLine=16 |
| 当前描述符容量 | 最大 M=N=128，最多 1 个 K tile（K≤128）；IP tile 最多 64 行×128 列 |

16-bit coordinate 不表示当前前端可直接接受任意 65536 维矩阵。扩大矩阵边界或 K tile 数仍须修改 matrix/descriptor sizing、地址区域和 buffer 容量。每 B 非零记录为 25 bit（valid+INT8+16-bit column），512-bit line 按现接口最多承载 16 项；mask fiber 记录为 1169 bit，跨 3 个 cache line。TrGT requestId 中 group/source/line 分别占 1/7/5 bit，故使用 13 bit；地址以 line 为单位，在 AXI 包装中需乘 64，不能当 byte address 使用。

**展开时修复。** 直接采用 paper 的两级入口 `m2sPipe` 和一级 route pipe，会通过 TrGT `command.fire → responsesPending → temporal.valid → MRN ready → PE command.ready` 形成组合环路。Unified medium 显式设 `useWidePePipeline=false`，使用原深度 4 command FIFO 和深度 2 route FIFO，以占用寄存状态切断 ready 反馈。9359-bit union command 继续使用已有 2048-bit 分片机制。MFIU 压紧网络将组合级显式赋给命名 wire，避免 Spinal 1.7 对嵌套表达式 DAG 反复遍历；不增加寄存器或改变布尔选择功能。

TrIP 的 16-row `globalChoice` 最小值链也将每行输出接到命名 UInt wire，避免前级同时出现在比较/选择分支中造成表达式重复展开。仍按所有活动行的最小容量选择，不改变优先级、列数或调度拍数。

**共享和打包。** 原 Unified 的 `sharedTile` 例化 `ModeSharedTileController`，内部一套 PE array 和一套每行 local SRAM，IP/TrGT/TrGS 只保留各自控制、状态与数据供给路径。TrIP 的 `packers`、`globalChoice` 与 Dispatch 已有连接：按所有活动 PE 的容量约束选全局可接受列数，失败响应不提交并按单 B/单 A 拆分。因此本轮复用原连接，没有再例化第二套 packer 或 PE。1/2/3/4 列定向测试只证明容量选择；Beneš 多播可路由性是另一约束，真实无解仍可能增加子批次。

**存储映射。** `TrapezoidConfig.localRamStyle` 新增默认 auto，Unified medium 设为 block。它传到 `BankedLocalBuffer` 的 masked SRAM；Verilog 新增 `RAM_STYLE` 参数和 `ram_style` 提示，保留一周期同步读、输出保持、字节写掩码和原 read-during-write 行为。cache data 也提示 block；tag、FIFO、仲裁、MSHR 不统一强制为 BRAM。当前没有实现/验证 URAM 专用读写冲突语义，不能把设置 ultra 当作已完成 URAM 绑定。

```bash
# 完整阵列 Scala 展开较大，16 GiB heap 可能不足；本机使用下式增大生成进程 heap：
sbt -batch 'set Compile / run / javaOptions := Seq("-Xmx24G", "-XX:+UseG1GC")' 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=medium --distribution=benes --dsp=true'
```

输出 `generated-unified-medium/UnifiedEndToEndSystem.v` 及同目录依赖文件；生成器 medium CLI 默认 DSP=true/Beneš，仍建议显式指定。Scala 单参数调用 `UnifiedEndToEndRtlConfig("medium")` 也选择 DSP 和内部 Beneš。生成器和对应仿真均可追加 `--outstanding=8` 调整每个 cache client 的在途请求上限。该参数同步改变每个 cluster 内的顺序队列和响应队列深度，以及跨 cluster 顺序队列深度。

medium 生成器先在 `pe-kernel/` 生成真实 `MediumKernel_TrapezoidPERow`，再以同接口 RTL 黑盒引用到完整系统，最终将 PE 定义合并到上述顶层文件。前缀隔离 PE/helper 与调度器 helper 模块命名。它只是生成内存优化，每个 PE 实例仍有独立的寄存器、控制求解器和乘法器。综合按原三个文件读取，不要再同时读 `pe-kernel` 副本，否则重复定义；完整仿真通过 `addRTLPath` 读取单独 kernel 并进行层次编译。

```bash
TOP_NAME=UnifiedEndToEndSystem SYNTH_PROFILE=medium scripts/scripts_trapezoid/run_dc.sh
FPGA_TOP=UnifiedEndToEndSystem FPGA_SCALE=medium FPGA_PART=xcu250-figd2104-2L-e \
  FPGA_OUT=target/unified-medium-u250 FPGA_CLOCK_NS=10 FPGA_ROUTE=1 \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

**验证入口和边界。**

```bash
sbt -batch 'testOnly trapezoid.UnifiedMediumConfigSpec'
# 缩比 PE，但真实 1 MiB/512-bit/26-client cache，四模式完整 descriptor→C write response：
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium-smoke --samples=1 --measurements=target/unified-medium-smoke.csv'
# 真正 16×128、128×128 输入的完整 RTL；耗时/内存显著高于 smoke：
scripts/run-unified-medium.sh --samples=1 --measurements=target/unified-medium-cycles.csv
```

medium-smoke 是明确的测试专用配置：1 PE×16 lane、fiberWidth=8、16×16 输入，仍保留 maxFibers/outputLanes/cacheLineWords=4/16/16、16-bit 坐标、深度 128 local SRAM，以及 Unified medium 的完整 cache 组织。不可把其周期作为完整阵列结果。完整 medium 使用真实 Spinal RTL 并按 PE 做 Verilator 分层；脚本处理本机 Verilator 的递归程序路径，不改变硬件。

本轮配置和动态 packer 测试通过。128 路 PE 通过 Verilator lint，Beneš 求解器通过排列、多播和广播验证。medium-smoke 四模式×六类稀疏度 24 项真实 Verilator 矩阵校验通过，直接展开与分层引用 PE 的测量 CSV 完全一致，包括每条握手摘要。计时从 descriptor 接受，到最终 C 写响应退休；含 CSR pointer walking、缓存 miss/refill、内部调度、Beneš 在线控制等待、计算、结果反压及 C 写响应。仿真外部 memory driver 的读/写延迟是模型参数，不是 U250 DDR 实测延迟。

**完整阵列检查。** 已使用上述 24 GiB heap 命令生成 16×128 的 RTL。按顶层实例关系检查，1 个共享控制器连接 16 行 PE、16 个 DynamicColumnPacker、16 个本地 buffer、32 个内部求解器和 32 个 Beneš fabric。4 个 BankedReadCache 分布在同一个 ClusteredReadCache 中。每行 PE 的 1889 个命名端口均与单独生成的 PE 定义匹配，每行 128 个乘积带 DSP 属性。部署只读 `UnifiedEndToEndSystem.v`、`TrapezoidSram.v` 和 `TrapezoidBenesRouteControl.sv`。

整机 Verilator 5.022 严格 lint 因 238 条警告返回非零，含 137 条 UNSIGNED、69 条 CMPCONST、29 条右移结果位宽收缩及 3 条除法操作数扩展。未报告缺失模块、端口连接或组合环路错误。整机尚未达到零警告标准。查看 `target/unified-medium-top-lint.log` 或在输出目录复查。

```bash
verilator --lint-only --top-module UnifiedEndToEndSystem UnifiedEndToEndSystem.v TrapezoidSram.v TrapezoidBenesRouteControl.sv
```

本轮未完成 16×128 整机周期仿真，未运行 Vivado 综合或上板测试。应在完整阵列验证跨 64 行 IP tile 的地址边界、TrGT 多源索引及 TrGS 输出分组后再做板级性能判断。

**缩比回归记录**（medium-smoke，1×16，读延迟 12 拍、写延迟 6 拍，每类 1 个样本）。以下为 `totalCycles`，仅用于复现回归，不可用于预测 16×128 性能。

| A × B | DenseIp | TrIp | TrGt | TrGs |
| --- | ---: | ---: | ---: | ---: |
| HS × HS | 3494 | 912 | 419 | 349 |
| HS × MS | 3515 | 933 | 461 | 349 |
| HS × D | 3539 | 957 | 524 | 349 |
| MS × MS | 3925 | 1923 | 3402 | 1786 |
| MS × D | 4366 | 2576 | 7336 | 1786 |
| D × D | 4390 | 4662 | 25846 | 6720 |

**U250 接入边界。** 此顶层提供 descriptor、4 路 cache refill stream 及 C write request/response，尚不是 PCIe IP 或 Vitis RTL kernel。后续需添加 AXI-Lite 控制/描述符寄存器、refill→512-bit AXI4 DDR read 桥、C write→AXI4 write 桥并在 B response 完成时退休写事务；明确读 ID/reorder、line→byte 地址、burst 边界、错误/复位排空及 clock/reset。再接 U250 的平台 shell（XRT/Vitis 或自建 PCIe+DDR 工程）。1 MiB cache 与 2048 DSP lane 都是配置/映射意图；不能由此断言整机时序、BRAM/URAM、LUT 和 SLR 布局可满足平台预算。

这里前端的 CSR pointer walking 指 **Compressed Sparse Row（压缩稀疏行）矩阵格式**，不表示已经提供 AXI-Lite 控制状态寄存器。两类接口需分别实现和验证。

## 9.11 Unified medium 的折叠 MFIU 与三级 Beneš（2026-12-22）

本节以 v0.103（`6ee9827`）为基线。9.10 的周期表保留作对照。生成器在 `--scale=medium --distribution=benes` 时自动启用 `foldMfiu=true`、`pipelineBenes=true`、`benesSearchParallelism=32`。这些是 `TrapezoidConfig` 的 Scala 参数，分别可以关闭。small、Crossbar 和外部调度 datapath 保持原有默认配置。在线求解器的固定切片写入由各宽度共用。

| 每行的结构 | v0.103 | 本版 |
| --- | --- | --- |
| A × B × K 逻辑范围 | 4×4×128 | 4×4×128 |
| 每拍 mask 求交 | 16 对 | 4 对 |
| 候选路由 | 2048 × 40 bit | 512 × 19 bit |
| 每个求解器首级控制搜索 | 128 × 128 | 128 × 32 |
| A、B 交换网络 | 13 级组合 | 4 + 5 + 4，两处寄存 |
| 阵列、乘法器和 MRN | 16×128，INT8，DSP 提示 | 保持原配置 |

### 命令如何推进

1. **MFIU** 在 FIFO 队首保持命令，用 `visited` 顺序选取有效 A 槽，跳过无效槽，每拍并行处理四条 B。空命令用一拍完成。全局参与掩码和源编号覆盖整条命令，跨拍复用的 B 元素保持同一源号。压紧后只携带 valid、两个 2-bit fiber ID、两个 7-bit source index。原 coordinate 和两个 value index 仅在未折叠配置中导出。按已累计数量追加路由，保留前 128 条并继续统计真实总数。溢出沿用原调度器拆批重试。
2. **求解器** 等待 `complete` 后检查快速路径、缓存和在线求解。A、B 独立并行。只有 `BUILD_CHILDREN` 中的首级开关选择按 32 路分批。宽度为 128、64、32 时分别扫描 4、2、1 拍。最后一批完成才写固定切片并递归。回溯时重新扫描，广播覆盖整棵子树以清除旧方向。染色、四路基础求解及失败返回仍保留。
3. **交换网络** 在宽度 8 子网的输入、输出处插入寄存器。外层返回选择位同步延迟两拍。稀疏命令被接收时释放 MFIU 和控制缓存请求，数据、标签、有效位、计数与错误状态一起推进。下游阻塞且第二级有数据时，两个网络和元数据同时暂停。单 A、单 B 满掩码 DenseIp 直通，TrGT 和 TrGS 也直通。直通命令先等旧稀疏命令排空。

### 实测结果和边界

- 实际 128 lane MFIU 通过 64 组用例，包含空命令、非连续槽、重复 B 源和 2048 个匹配的溢出。128 路 fabric 通过 256 拍随机数据、控制字及暂停测试。完整宽度单 PE 通过 Verilator lint，单行 Unified 调度器与 cache 通过 SpinalHDL 展开。
- `scripts/check-folded-benes.sh` 用本地 v0.103 原求解器对照新版本。自建的 320 条事务包含 265 条可路由、55 条无解、8 条发生回溯。控制字、成功标志和累计回溯计数全部一致。累计搜索周期 75,759 → 77,019，增加 1,260 拍（1.66%）。这组数据只覆盖求解器。附件给出的测试向量未随文提供。
- 缩比 PE 测试覆盖连续稀疏命令、单对满掩码直通、四模式切换、反压、标签回绕、回溯、空输入及溢出。以下 `medium-smoke` 为 **1 行 × 16 lane，fiberWidth=8，搜索并行度 4**，使用完整 1 MiB cache。每类 1 个样本，24 项矩阵校验全部通过。

| A × B | DenseIp | TrIp | TrGt | TrGs |
| --- | ---: | ---: | ---: | ---: |
| HS × HS | 4267 | 1104 | 419 | 349 |
| HS × MS | 4288 | 1125 | 461 | 349 |
| HS × D | 4312 | 1149 | 524 | 349 |
| MS × MS | 4698 | 2236 | 3402 | 1786 |
| MS × D | 5139 | 3037 | 7336 | 1786 |
| D × D | 5163 | 5691 | 25846 | 6720 |

TrGT、TrGS 与 9.10 相同。缩比 DenseIp 每次可装两列满掩码 B，走多列求交和交换路径，因此也增加周期。完整 medium 的 fiberWidth 与 macLanes 均为 128，单对满掩码已用满一行。完整阵列周期需要独立测量。

### 复现与综合

本次在 `generated-unified-medium-folded/` 放置了独立部署文件。复用已核对哈希的 v0.103 外层调度和 cache RTL，替换为本次生成的 PE 定义及新版求解器。新旧 PE 端口声明逐字节相同，已核对 16 个实例的 1889 个命名端口，以及 32 个求解器和 fabric。原 `generated-unified-medium/` 留作基线。以下命令可从源码重新生成整个系统并单独综合新版。

```bash
scripts/check-folded-benes.sh
sbt -batch 'testOnly trapezoid.FoldedDistributionSpec trapezoid.BenesDistributionFabricSpec trapezoid.MultiFiberIntersectionSpec' \
  'testOnly trapezoid.TrapezoidPERowSpec -- -z "folded PE"'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium-smoke --samples=1 --measurements=target/folded/smoke.csv'

sbt -batch 'set Compile / run / javaOptions := Seq("-Xmx24G", "-XX:+UseG1GC")' \
  'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=medium --distribution=benes --dsp=true --output=generated-unified-medium-folded'
FPGA_TOP=UnifiedEndToEndSystem FPGA_SCALE=medium FPGA_CLOCK_NS=10 FPGA_ROUTE=1 \
  FPGA_RTL_DIR=generated-unified-medium-folded FPGA_OUT=target/u250-folded \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

目标为 100 MHz。候选路由总位宽下降 88.125%，首级搜索并行判断规模下降 75%。源值压紧、全局编号、动态列打包器和 MRN 仍在，流水寄存器会增加 FF。本机未运行 Vivado 综合、布局布线或完整 16×128 周期仿真，实际 LUT、FF、WNS 和整机周期待验证。

## 9.12 Unified medium 的双 B 扫描与分组预归约（2026-12-22）

基于 v0.104（`74bcb42`）。`UnifiedEndToEndRtlConfig` 在 medium + Beneš 时开启 `pairScanMfiu` 和 `pairReduceMrn`。保留 16 个 PE Row、每行 128 路 INT8 乘法、四模式调度、在线 Beneš 和 100 MHz 目标。small、paper、Crossbar、外部调度 datapath 和缩比 `medium-smoke` 均不启用这两项。9.11 的周期表只描述之前的缩比测试。复现 9.11 的原始 medium 硬件需要使用 `74bcb42`。

### MFIU 的扫描拍数

[PairScan](src/main/scala/trapezoid/PairScan.scala) 根据掩码交集生成 4×4 位有效表。每拍选最小未完成的 A 和该行前两个有交集的 B，按 A、B、K 升序追加路由。A 和 B 源数据各自按 fiber 顺序每拍准备一条，独立推进。三条通路全部完成后，结果保持到命令被消费。

令 `nᵢ` 为第 i 个 A 有交集的 B 数，`A活跃数` 和 `B活跃数` 为至少参与一次匹配的 fiber 数。连续运行时，单条非旁路命令的扫描拍数为

```text
max(1, Σᵢ ceil(nᵢ / 2), A活跃数, B活跃数)
```

例如一条 A 与四条 B 相交，路由需要 2 拍，B 源准备需要 4 拍，总共扫描 4 拍。四条 A 与四条 B 全相交需要 8 拍。全空命令用 1 拍完成，单对满掩码 DenseIp 沿用直通路径。上述拍数不含 Beneš 控制求解、等待、重试或后续流水。

[MultiFiberIntersection](src/main/scala/trapezoid/MultiFiberIntersection.scala) 用两个 128 路 [RankPack](src/main/scala/trapezoid/RankPack.scala) 压紧 256 个路由候选。A/B 各复用一套 activity 和源值压缩器。RankPack 用排他前缀和与七层组合开关保持顺序。写入截到 128 项，匹配总数保留 12 位，最大为 2,048。路由源编号由整条命令的参与掩码计算，保留原有 `spreadSourceIndex` 映射和 overflow 重试接口。

### MAC 到 MRN 输出

| 流水级 | DenseIp / TrIP | TrGT / TrGS |
| --- | --- | --- |
| 1 | 8 组各 16 项，按 4 位 A/B 槽号做分段前缀和 | 同步寄存有效位、坐标和乘积 |
| 2 | 合并跨组连续段，只修正延续到本组的首段 | 同步传递 |
| 3 | 压紧最多 16 个段尾，将和符号扩展到 32 位 | 同步传递 |
| 4–7 | 由槽号恢复坐标和写地址，进入 16 路共享树 | TrGT 保留四个 head 的 radix-K 合并，TrGS 保留 16 路顺序检查，使用同一棵树 |

[PairReduce](src/main/scala/trapezoid/PairReduce.scala) 依赖 IP 有效 lane 连续且 Pair ID 单调。每条命令最多相加 128 个 INT8 乘积，最大正和为 `128 × 128 × 128 = 2,097,152`，预归约使用 23 位有符号数。坐标仍为 16 位，四个 temporal 端口及跨命令累加保持 32 位。[TrapezoidPERow](src/main/scala/trapezoid/TrapezoidPERow.scala) 只实例化一棵四级 16 路通用树。首条无停顿命令的 `macCycles` 与 `mrnCycles` 首次递增相隔 7 拍。扫描负载、temporal 争用和背压仍会改变整条命令的延迟。

### 本地验证和部署

| 验证项 | 实际覆盖 | 结果 |
| --- | --- | --- |
| RankPack | 512 组，含满掩码、非零基址和越界裁剪 | 通过 |
| 128 路 MFIU | 新版 400 条、旧版 64 条，检查扫描拍数、路由、源值、保持及溢出 | 通过 |
| PairReduce | 600 条，含跨 8 组长段、16 个 Pair ID、正负极值和随机停顿 | 通过 |
| 完整 128 路单 PE | 40 条四模式混合命令，含反压、空命令、溢出、逆序报错、目的地址和四个 temporal 端口 | 通过 |
| 部署 RTL | 单 PE Verilator lint，16 行实例和每行 1,889 个端口检查 | 通过 |

本地 `generated-unified-medium-p12/` 使用已校验 SHA-256 的 v0.104 外层 RTL，替换为重新生成且端口声明一致的 PE。综合输入为 `UnifiedEndToEndSystem.v`、`TrapezoidSram.v`、`TrapezoidBenesRouteControl.sv`。顶层文件已包含 PE 定义，避免再次读入 `pe-kernel/`。每行 128 条乘法带 DSP 映射属性。尚未运行完整 16 行端到端仿真、Vivado 综合、布局布线或上板。MFIU 的 20,000 LUT 和 100 MHz 均为目标，需用同一器件及约束验证，尤其关注源值两级压缩串接和组内前缀加法的时序。

以下命令可运行回归、从源码重新生成整机并在安装 Vivado 的环境中综合。

```bash
sbt -batch 'testOnly trapezoid.PairPipelineSpec trapezoid.FoldedDistributionSpec' \
  'testOnly trapezoid.UnifiedMediumConfigSpec -- -z "full-width PE elaborates" -z "capacity"' \
  'testOnly trapezoid.TrapezoidPERowSpec -- -z "medium paired" -z "folded PE"'

sbt -batch 'set Compile / run / javaOptions := Seq("-Xmx24G", "-XX:+UseG1GC")' \
  'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=medium --distribution=benes --dsp=true --output=generated-unified-medium-p12'

FPGA_TOP=UnifiedEndToEndSystem FPGA_SCALE=medium FPGA_CLOCK_NS=10 FPGA_ROUTE=1 \
  FPGA_RTL_DIR=generated-unified-medium-p12 FPGA_OUT=target/u250-p12 \
  vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

## 9.13 Unified medium 的 TrIP 匹配操作数打包（2026-12-27）

`--pack-matched-operands=true` 在生成时选择新路径，要求 `--scale=medium --distribution=benes`。省略开关时仍使用 §9.12 的双 B 扫描与在线求解。`--pe-rows=1` 可用于单行对照，省略时仍生成 16 行。单行保留 128 个 INT8 乘法 lane、4×4 fiber、K=128、共享 MRN、完整调度器与 1 MiB cache，cache 客户端随行数变为 11 个。

1. `MultiFiberIntersection.buildMatchedOperands` 同时检测 16 个 pair 的交集，按 A、B 顺序每拍选一个非空 pair。全空命令用一拍完成。暂停时保存进度，完成后保持到 `consume`。
2. 每侧的第一个 `RankPack` 把交集位图投影到该 fiber 的压缩值索引，第二个 `RankPack` 按 K 顺序从同一 `base` 追加 A、B 数值。每个乘积保留独立副本与 Pair ID。12 位计数保留所有匹配，最多写入前 128 个。超限仍由原调度器拆分重试。
3. `TrapezoidPERow` 将两侧的物理输入位置 `spreadSourceIndex(128, lane)` 用同一组常量 `spreadControls(128)` 映射回逻辑 lane。在线求解器和控制缓存不再实例化。输出目录保留综合脚本需要的 `TrapezoidBenesRouteControl.sv`。DenseIP 满掩码直通、TrGT、TrGS、三级分发流水及反压逻辑保持原样。

该配置以更多的 pair 扫描拍数换取确定的分发路径。非空且未溢出的稀疏命令计入 `commands` 和两侧 `FastRoutes`，搜索、回溯与控制等待计数为零。Vivado 可能把常量控制的交换网络化简为连线。资源和最高频率需重新综合与布线，尤其要检查两级 `RankPack` 的组合路径。

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=medium --pe-rows=1 --distribution=benes --dsp=true --pack-matched-operands=true --output=generated-unified-medium-1row-matched'

sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium --pe-rows=1 --pack-matched-operands=true --category=MSxMS,MSxD --mode=TrIp,DenseIp --ms-basis-points=4000 --samples=1 --timeout=3000000 --measurements=target/matched/medium.csv'
```

仿真采用仓库 `EndToEndCycleSimulation` 的 128×128 固定非零数矩阵，`--ms-basis-points=4000` 指定 MS 密度为 40%（省略时为 20%）。两个版本对同一类别使用相同种子。计时从描述符握手到最后一次 C 写响应，读延迟 12 拍、写响应延迟 6 拍。每次检查完整输出与软件矩阵乘结果。此处的输入与访存模型独立于 U250 `host.cpp` 实验。

单行 Verilator 实测，每类取 `sample=0`，表中加速比按 DenseIP 周期除以匹配打包 TrIP 周期计算。

| 密度组合 | DenseIP 周期 | 匹配打包 TrIP 周期 | 相对 DenseIP | 匹配打包命令数 | 有效乘积数 |
| --- | ---: | ---: | ---: | ---: | ---: |
| MS × MS | 313,840 | 157,376 | 1.99× | 4,048 | 336,017 |
| MS × D | 313,840 | 231,984 | 1.35× | 8,192 | 838,912 |

四次运行均通过逐坐标校验，每次 768 个 DMA 读请求、16,384 个 C 写请求。两组匹配打包 TrIP 的 A/B 搜索、回溯和 `prepareCycles` 均为 0。单 PE 回归覆盖四模式切换、反压、16 个 pair 复用同一组 K 坐标、空交集、2,048 个匹配溢出和 temporal 端口。上述周期只覆盖单行系统的两种 IP 模式，尚未测量 16 行性能、Vivado 资源占用或实际板卡频率。

**在线求解基线**。在相同矩阵上关闭打包，MS × MS 到 3,000,000 拍时只发出 2,560 个 C 写请求，MS × D 到 1,100,000 拍时只发出 1,536 个。两组都触发仿真超时，无法给出相对原版 TrIP 的精确加速比。MS × D 的 `prepareCycles` 为 1,044,638，占已运行周期的 95.0%，B 侧回溯 31,813 次。当前仓库的 `SEARCH_PARALLELISM=32` 控制每拍扫描宽度，未设置每条命令的搜索拍数上限。仿真 `--timeout` 仅限制测试时长，不会让硬件切换到拆批重试。

可分别运行以下基线命令。超时会中止当前进程，因此每类单独运行。Medium TrIP 每 100,000 拍报告一次写请求、命令数、路由等待和回溯计数。

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium --pe-rows=1 --pack-matched-operands=false --category=MSxMS --mode=TrIp --ms-basis-points=4000 --samples=1 --timeout=3000000'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium --pe-rows=1 --pack-matched-operands=false --category=MSxD --mode=TrIp --ms-basis-points=4000 --samples=1 --timeout=1100000'
```

## 9.14 Unified medium 时序优化（v0.108，2026-12-29）

在 §9.13 的单行 128 lane 配置上增加 `--timing-cuts=true`。生成器和 `EndToEndCycleSimulation` 均默认关闭此选项。`--pack-matched-operands=true` 独立控制 TrIP 匹配打包。保留四种数据流、命令及响应格式、乘法器数量、Beneš 分发、MFIU、MRN 内部归约树及 cache 结构。

| 路径 | 开启时的变化 | 握手与延迟 |
| --- | --- | --- |
| PE → MRN | 在三级 PairReduce 和四级共享树之间加入深度 2、读延迟 1 拍的 FIFO，保存整条 16 lane 归约请求 | 上游 `ready` 由 FIFO 本地满标志产生。无阻塞首条 DenseIP 从 MAC 到 MRN 输出由 7 拍变为 8 拍 |
| TrGT 源选择 | 128 个候选用 7 层平衡树求最小行号。无效项取最大行号，另用 pending 位区分实际有效源 | 同行轮转，满 FIFO 暂时跳过并保留游标 |
| TrGT 取数 | `FindA` 用当前描述符检查地址并锁存，`RequestLine` 保留 `aIndex` 探测，SRAM 数据可用时锁存元素、索引和后续有效标志 | `EmitLine` 在 `bPush.fire` 后推进有效元素，空行直接跳过。`terminalPending` 在最后一批排空后锁存结束请求，握手前停止接收 B |
| TrGS 累加 | 每个 bank 暂存一个仲裁结果，查询本 bank 的有效位。medium 每 bank 128 项 | 同 bank 读改写完成后才消费下一项。等待所有待发 lane、暂存项和 SRAM 更新排空后结束响应 |
| 在途计数 | 共享 PE 和 TrGS 按 medium 的 21 项容量使用 5 位计数器 | 避免尚有命令在途时计数回绕 |

**TrGT 尾项保护在两种配置下都生效。** 缩比 MS × MS 回归曾在 `C[1,3]` 先后收到 18 和 9 两次写回。旧路径在尾项已经写入 partial SRAM、缓冲区尚未切换时仍可接收新命令。`StreamingGustavsonTileEngine` 现在在开始单独排空旧流或提交尾项时置位 `trGtTailSealed`，等切换缓冲后再接收下一批。重复坐标由下一轮归并为 27，最终仅写回一次。该保护独立于乱序排空标志 `trGtDrainActive`。复现未经此修正的历史基线可使用提交 `0e57757`。

**部署与时序检查**

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=medium --pe-rows=1 --distribution=benes --dsp=true --pack-matched-operands=true --timing-cuts=true --output=generated-unified-medium-1row-v108'

FPGA_SCALE=medium FPGA_RTL_DIR=generated-unified-medium-1row-v108 \
FPGA_CLOCK_NS=40 FPGA_ROUTE=1 FPGA_OUT=target/u250-v108 \
vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

单行综合文件为 `UnifiedEndToEndSystem.v`、`TrapezoidSram.v` 和 `TrapezoidBenesRouteControl.sv`。顶层已包含 PE 定义。生成 16 行时改用 `--pe-rows=16` 并更换输出目录。25 MHz 对应 40 ns 约束，需检查 `routed_timing.rpt` 的建立、保持时间和未约束路径，并在集成平台复核。当前环境无 Vivado，尚未验证布线后的频率和资源。

**回归命令**

```bash
sbt -batch 'testOnly trapezoid.TrapezoidPERowSpec -- -z "medium timing"' 'testOnly trapezoid.GustavsonTileEngineSpec trapezoid.TimingCachedTrGtSpec trapezoid.TimingGustavsonFrontendsSpec trapezoid.CachedTrGtPingPongSpec trapezoid.GustavsonFrontendsSpec'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium-smoke --timing-cuts=true --samples=1 --ms-basis-points=4000 --measurements=target/timing-v108-on.csv'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium-smoke --timing-cuts=false --samples=1 --ms-basis-points=4000 --measurements=target/timing-v108-off.csv'
```

**本地 Verilator 验证结果**

54 项定向测试通过，包括实际 128 lane PE 上的四模式切换、响应反压、首条 DenseIP 的 8 拍延迟和 temporal 端口。单行 medium 合并后的顶层文件通过 `verilator --lint-only -Wno-fatal`，仍有位宽、无符号和常量比较警告。

下表为 `medium-smoke` 实测 `totalCycles`，每格按“关闭 → 开启”排列。两次运行均使用尾项保护、16×16 矩阵、1 行 × 16 lane、K 分块宽度 8、在线 Beneš、MS 密度 40%、每类 1 个样本。两组各 24 项逐元素校验全部通过，逐项核对的校验和、有效乘积数及 DMA 读写请求数一致。

| A × B | DenseIP | TrIP | TrGT | TrGS |
| --- | ---: | ---: | ---: | ---: |
| HS × HS | 4267 → 4523 | 1104 → 1136 | 419 → 421 | 349 → 349 |
| HS × MS | 4303 → 4559 | 1140 → 1172 | 496 → 498 | 349 → 349 |
| HS × D | 4312 → 4568 | 1149 → 1181 | 524 → 526 | 349 → 349 |
| MS × MS | 5090 → 5346 | 5387 → 5449 | 7842 → 7845 | 3023 → 3025 |
| MS × D | 5155 → 5411 | 4019 → 4147 | 11978 → 12005 | 3024 → 3026 |
| D × D | 5163 → 5419 | 5691 → 5947 | 25846 → 25862 | 6720 → 6722 |

该缩比回归用于检查时序切分后的功能和握手。完整 128×128 矩阵、固定 Beneš 和 5 拍 AXI 延迟的参考实验尚未在本地复跑。缩比数据不能用于推断部署加速比。

## 9.15 v0.109 MFIU 与 TrGT 请求流水（2026-12-31）

沿用 `--timing-cuts=true` 开启 §9.14 和本节的优化。MFIU 的新寄存级还需要 `--pack-matched-operands=true`。如需单独复现 §9.14，请使用 `df1f297`。PE 数量、每行 128 条乘法 lane、两级 Beneš、三级 PairReduce 和四级共享 MRN 均保持原配置。

- **MFIU** 在选出一对非空 fiber 后锁存两组 values、两张 mask、交集、Pair ID 和写入基址。下一拍用两级 RankPack 处理这对操作数，同时选择下一对。无暂停时，非空命令有 P 对有效 fiber 就需要 P+1 拍，空命令仍为 1 拍。计数在选择时预留，最后一对写回后才置 `complete`。暂停保持寄存内容，`consume` 清除流水有效位。DenseIP 满掩码仍直通。
- **TrGT 命令** 在子行选择和 temporal merge 引擎之间加入两项、一拍 FIFO。单行 medium 每项 194 位，包含 group ID、endOfTile 和 4 个 B 元素，元素的 valid 表示选中该子行。入队才弹出 B，出队时按 group ID 读取原有 A 上下文。终止命令只入队一次，引擎接收后才释放上下文。保留 `trGtTailSealed`。
- **TrGT 预取** 在 cache 入口前加入两项、一拍 FIFO。每项 37 位，包含地址和已编码 group、source、line 的 request ID。入队时推进源游标、轮转仲裁并预留容量，cache 接收时按队首 ID 增加对应 group 的 outstanding。响应按返回 ID 写入预取 SRAM，消费该行才释放容量。两条 FIFO 随 `clear` 清空。

**生成与检查**

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=medium --pe-rows=1 --distribution=benes --dsp=true --pack-matched-operands=true --timing-cuts=true --output=generated-unified-medium-1row-v109'
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=medium-smoke --timing-cuts=true --samples=1 --ms-basis-points=4000 --measurements=target/timing-v109-on.csv'

FPGA_SCALE=medium FPGA_RTL_DIR=generated-unified-medium-1row-v109 \
FPGA_CLOCK_NS=33.333 FPGA_ROUTE=1 FPGA_OUT=target/u250-v109-30MHz \
vivado -mode batch -source scripts/synth-unified-fpga.tcl
```

先用 33.333 ns 检查 30 MHz，再改用 30 ns 和独立输出目录检查 33.33 MHz。单行部署 RTL 已生成，Verilator lint 在 `-Wno-fatal` 下通过，仍有位宽和常量比较警告。未运行 Vivado 或上板验证。

**缩比 Verilator 对照**

与 §9.14 相同的 16×16 输入、1 行 × 16 lane、MS 密度 40%。24 项逐元素校验通过，对比 v0.108 的 `timing-v108-on.csv`，每项校验和、有效乘积数和 DMA 读写请求数一致。TrGT 周期如下。

| 版本 | HS × HS | HS × MS | HS × D | MS × MS | MS × D | D × D |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| v0.108 | 421 | 498 | 526 | 7845 | 12005 | 25862 |
| v0.109 | 423 | 500 | 528 | 7954 | 12137 | 26134 |

缩比测试的 DenseIP、TrIP、TrGS 周期均未变化。该配置使用在线 Beneš，未启用匹配打包。新 MFIU 由 128 lane 的 400 组输入及四模式单 PE 反压测试单独验证。完整 128×128 的 5 拍 AXI 实验仍需另测。

## 10. 后续要实现论文级趋势，需要继续对齐的项目

按优先级建议：

1. TrGT B-line 数据已合并为同步 1R/1W SRAM BlackBox，下一步在固定周期约束下测量 BRAM 和读数据 mux 的实际收益；descriptor/cursor/valid/completion 控制面及 K 路 virtual FIFO 仍需分别分析访问模式。若另行增加多 request issue，必须同时重新评估端口数，不能让当前单写口变成丢响应的瓶颈。
2. 在现有可回溯 Benes solver 上测量 component/子网搜索代价，先完成目标 FPGA 的综合与时序验证，再评估更小的逐步 build datapath、route cache 容量和多 context pipeline。任何吞吐优化都必须保留连通分量方向重试、无解响应退休和 A/B 命令对齐语义；不能把普通 metadata 延迟链当成求解逻辑本身已达到 II=1。
3. 在已经贯穿 Unified 顶层的 MRN programming port 上实现软件可见 CSR address map、busy/error/status、layer descriptor loader 和 mapper 配置生成器；增加配置 legality/readback 测试，并决定采用当前分布式 active words，还是采用紧凑 backing SRAM 加逐 layer shadow load。随后综合比较旧 769-cell prefix scan、新 127-node tree 在 control store、head/tail metadata register、switch mux、面积、关键路径和 switching activity 上的净变化。
4. 在已完成长期 `groupId/sourceId` B stream、四端口 MRN 算术复用、同步 SRAM/elastic head queue 和 tagged multi-outstanding 的基础上，把当前组合式跨 subrow head barrier 流水化，并评估是否能让相邻 packed group 在不破坏 output-row 顺序时共享 temporal partial 生命周期。再把 TrGS 的 slot/replay/output 控制统一到同一套长期 merge-control，并统一 standalone 与 mode-shared 路径。
5. 在现有多 MSHR/多 refill channel 上增加同地址 miss coalescing、同 set/bank replay、channel QoS 和真实 DMA burst/channel mapping。
6. 将 cache replacement、Gustavson partial buffers 等剩余 inferred memory 也绑定为目标工艺/FPGA memory macro，验证端口数、读延迟、write mask、冲突与初始化语义。
7. 为 7.2 增加可选的连续 warm-tile 模式，与当前默认 cold-tile 结果并列输出，量化 control cache 在真实 tile sequence 中的命中收益。
8. 导入论文相同矩阵，或至少使用相同 row/fiber length histogram、tile mapping 和 mode selection，而不只匹配平均 density。
9. 扩展 array scheduler 的 row balancing、buffer occupancy 和 memory availability 联合决策；当前动态 B packing 只依据所有活动 row 的最大 effectual-MAC 数。
10. 继续细分 setup、memory、route-control、MAC/MRN、merge 和 writeback；PE counter 是 stage occupancy，不是互斥阶段时长。
11. 在 SRAM BlackBox/层次化 Verilator 基础上再次尝试 128-row full array，并对齐 32x32 cluster crossbar、2 TB/s HBM、DMA burst 和 NoC/multicast 竞争。若比较面积和功耗，还需固定目标工艺、时钟约束、综合脚本和 switching activity。

在这些条件全部满足之前，当前结果最适合表述为“真实 RTL 对当前实现的数据流和计时边界进行验证”，而不是“复现论文性能曲线”。
