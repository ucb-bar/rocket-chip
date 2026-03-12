# Rocket Chip

Rocket Chip is the foundational SoC generator providing the TileLink interconnect, Diplomacy parameter negotiation framework, tile infrastructure, caches, CSRs, and the Rocket in-order core. BOOM depends heavily on rocket-chip for its memory system, FPU, and tile integration.

## BOOM-Relevant Source Map

All sources under `src/main/scala/`:

### Tile Framework (`tile/`)
- `BaseTile.scala` — Abstract base tile. BOOM's `BoomTile` extends this. Defines tile-level diplomacy nodes, cache connections, interrupt routing
- `Core.scala` — `CoreParams` trait: the parameter interface BOOM implements (`BoomCoreParams`). Defines `fetchWidth`, `decodeWidth`, `retireWidth`, etc.
- `FPU.scala` — Shared FPU implementation used by both Rocket and BOOM. `FPUParams` controls latencies (`sfmaLatency`, `dfmaLatency`, `divSqrt`)
- `L1Cache.scala` — `L1CacheParams` base trait. Defines `nSets`, `nWays`, `rowBits`
- `RocketTile.scala` — Rocket-specific tile (not used by BOOM, but useful as reference)
- `LazyRoCC.scala` — RoCC accelerator interface framework
- `Interrupts.scala` — Interrupt routing for tiles
- `CustomCSRs.scala` — Custom CSR support (used by BOOM for TMA perf counters)

### Cache and Memory (`rocket/`)
- `DCache.scala` — Blocking data cache (Rocket only)
- `NBDcache.scala` — Non-blocking data cache. BOOM uses this via `BoomNonBlockingDCache`
- `HellaCache.scala` — `HellaCacheIO` interface: the core↔cache interface BOOM's LSU drives. `DCacheParams` defined here (`nSets`, `nWays`, `nMSHRs`, `nTLBSets`, `nTLBWays`, `rowBits`)
- `TLB.scala` — Translation Lookaside Buffer implementation
- `ICache.scala` — L1 instruction cache (shared between Rocket and BOOM)
- `Frontend.scala` — Rocket frontend (BOOM has its own frontend but shares ICache)
- `Multiplier.scala` — Integer multiplier/divider. BOOM wraps this in functional-unit.scala
- `CSR.scala` — Control and Status Registers. Handles privilege modes, counters, exceptions. BOOM's core instantiates this
- `PMP.scala` — Physical Memory Protection
- `PMA.scala` — Physical Memory Attributes
- `PTW.scala` — Page Table Walker (shared hardware page walker)
- `RocketCore.scala` — Rocket in-order core (reference, not used by BOOM)

### TileLink Interconnect (`tilelink/`)

TileLink is the on-chip interconnect protocol. Key concepts:
- **Channels**: A (Acquire/Get/Put), B (Probe), C (Release/ProbeAck), D (Grant/AccessAck), E (GrantAck)
- **Conformance levels**: TL-UL (uncached lightweight), TL-UH (uncached heavyweight), TL-C (cached/coherent)

BOOM's L1D uses TL-C (coherent) to communicate with the L2 cache.

Important files:
- `Bundles.scala` — TileLink channel bundle definitions
- `Parameters.scala` — TileLink edge parameters
- `Nodes.scala` — Diplomacy nodes for TileLink
- `Xbar.scala` — TileLink crossbar (used in bus topology)
- `BankBinder.scala` — Splits memory space across cache banks

### Subsystem (`subsystem/`)
- `BaseSubsystem.scala` — Base SoC subsystem. Defines bus topology (sbus, mbus, pbus, fbus, cbus)
- `HasTiles.scala` — Mixin for subsystems with tiles. Handles tile instantiation and connection
- `HasHierarchicalElements.scala` — Hierarchical tile/cluster support
- `RocketSubsystem.scala` — Subsystem with Rocket tiles (BOOM configs also go through this path)
- `BusTopology.scala` — Bus topology definitions (CoherentBusTopology, etc.)
- `SystemBus.scala`, `MemoryBus.scala`, `PeripheryBus.scala` — Named bus wrappers
- `Configs.scala` — Subsystem-level config fragments

## Key Parameter Interfaces

BOOM implements/uses these parameter traits from rocket-chip:

| Trait | Defined in | Purpose |
|-------|-----------|---------|
| `CoreParams` | `tile/Core.scala` | Core pipeline parameters |
| `DCacheParams` | `rocket/HellaCache.scala` | L1 data cache config |
| `ICacheParams` | `rocket/ICache.scala` | L1 instruction cache config |
| `FPUParams` | `tile/FPU.scala` | FPU latencies and options |
| `L1CacheParams` | `tile/L1Cache.scala` | Base L1 cache parameters |

## Diplomacy Framework

Diplomacy (`diplomacy/` package, now in `tools/diplomacy/`) is a parameter negotiation framework:
- **Nodes** declare what parameters they can accept (upward) and provide (downward)
- **Edges** connect nodes; parameters are negotiated at elaboration time
- **LazyModule** is the base class — hardware is generated in `module` after parameters resolve

BOOM's tile is a `LazyModule` with TileLink client nodes for L1D and L1I.

## Bus Topology (Default)

```
Tiles (BOOM/Rocket)
  └─ L1D (TL-C) ──→ SystemBus (sbus) ──→ L2 Cache ──→ MemoryBus (mbus) ──→ DRAM
  └─ L1I (TL-UH) ─→ SystemBus
                      └──→ PeripheryBus (pbus) ──→ MMIO devices
                      └──→ ControlBus (cbus) ──→ Boot ROM, debug
```
