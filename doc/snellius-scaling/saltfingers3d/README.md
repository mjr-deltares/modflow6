# Strong scaling of the saltfingers3D benchmark on Snellius

Strong scaling of the synthetic variable-density benchmark (`cube3`, 55.3 M cells) with
the parallel (extended) build of MODFLOW 6 on the Snellius `rome` partition. The results
for the paper are the **December 2026 sweep** (`run_11_shm`). Earlier sets are kept for
comparison; see [Earlier runs](#earlier-runs).

| ranks | nodes | wall time | speedup from 1 node | efficiency per node |
|---:|---:|---:|---:|---:|
| 1 | 1 | 16:02:46 | | |
| 2 | 1 | 7:50:13 | | |
| 4 | 1 | 3:47:54 | | |
| 8 | 1 | 1:50:13 | 1.0 | 100% |
| 16 | 2 | 47:26 | 2.3 | 116% |
| 32 | 4 | 24:34 | 4.5 | 112% |
| 64 | 8 | 12:26 | 8.9 | 111% |
| 128 | 16 | 6:17 | 17.5 | 109% |
| 256 | 32 | 3:20 | 33.1 | 104% |
| 512 | 64 | 1:48 | 61.1 | 96% |
| 1024 | 128 | 1:10 | 94.6 | 74% |

The figures and [data/derived_scaling.csv](data/derived_scaling.csv) are made by
[plot_scaling.py](plot_scaling.py) from the CSV files in [data/](data/):

```
pixi run python doc/snellius-scaling/saltfingers3d/plot_scaling.py
```

## Setup

**Model.** A DISV grid with 240 layers × 230,400 cells per layer (55.3 M cells), with a
coupled GWF and GWT model (BUY variable density). One stress period of 1200 s, 20 time
steps.

- **Solver:** IMS with BiCGSTAB, run as PETSc 3.22.0 with block Jacobi and an IMS ILU0
  sub-preconditioner. `DVCLOSE` is 1e-11 and `RCLOSE` is 1e-12.
  - This holds at every N, 1p included: all runs start as `mpirun -n N mf6 -p`, and
    every listing reports "bjacobi" with "IMS ILU0". At 1p there is a single block, so
    it is plain ILU0.
  - The model folders contain a `.petscrc` that asks for PETSc's own ILU(2)
    (`-use_petsc_pc -sub_pc_type ilu -sub_pc_factor_levels 2`). It has no effect: with
    two solutions (flow and transport) MODFLOW reads PETSc options with the solution
    name as prefix (`-SLN_1_use_petsc_pc`), so the unprefixed options are ignored.
- **Partitioning:** laterally only. Every partition keeps all 240 layers and gets
  230,400 / N cells per layer.

**Build.** Module `MODFLOW/6.7.0-foss-2024a-69b44d5`: upstream `develop` at `012c96b3a`
with only the required Meson version lowered. Built with GCC 13.3.0 in the `foss-2024a`
toolchain, with `-O2 -march=znver2 -ftree-vectorize -fno-math-errno`. It contains two
fixes that the earlier builds lack:

- [#3239](https://github.com/MODFLOW-USGS/modflow6/pull/3239) removes the slow loop over
  exchange edges in `calc_max_conns`;
- [#3275](https://github.com/MODFLOW-USGS/modflow6/pull/3275) completes the MPI sends in
  `MpiRouter`. Without it, one rank was about 0.3 s late in nearly every flow assembly
  step at 128p.

**Machine.** Each `rome` node has 2 × AMD EPYC 7H12 with 64 cores each, set up as NPS4:

- 8 NUMA domains per node, each with 16 cores and 32 GB of memory;
- 512 KB of L2 per core and 16 MB of L3 per group of 4 cores (CCX);
- transparent huge pages set to `always`.

**Placement.** Jobs ran with `--exclusive`, 8 ranks per node, and a rankfile that pins
the ranks to cores 0, 16, …, 112.

- From 8p upward, every rank has a NUMA domain and an L3 to itself.
- At 2p the ranks sit on cores 0 and 64, one per socket.
- At 4p they sit on cores 0, 32, 64 and 96.

**Files and output.** Each job copies its input to node memory (`/dev/shm`) and runs there,
so the shared file system plays no part in the timings. Output control saves no heads,
budgets or concentrations. The binary grid files are still written once, at startup.

**Runs.** All sets are in `~/prjs0960/saltfingers3D/<set>/results_<N>` on Snellius.

| set | build | ranks | when | runs from |
|---|---|---|---|---|
| **run_11_shm** | `69b44d5` (both fixes) | 1–1024 | Dec 3–4, 2026 | node memory |
| run_1 | `4f52a0c` | 1–2048 | July 2026 | `/scratch-shared` |
| run_2, run_3 | `4f52a0c` | 1–1024 | July 2026 | `/scratch-shared` |
| run_4_spdisfix | `2f7b8c4` (`4f52a0c` + edge-loop fix) | 1–1024 | Nov 27–28, 2026 | `/scratch-shared` |

**Timing source.** Wall times are the "Elapsed run time" in the rank-0 listing file. They
include startup but not copying files to and from the nodes. The breakdown into solver
parts comes from the MODFLOW profiler, which measures CPU time and so misses time a rank
spends blocked in file access.

## Results

### [Fig. 1](figures/fig1_wall_time.png): wall-clock time

![](figures/fig1_wall_time.png)

- **Time falls from 16.0 h on 1 rank to 70 s on 1024 ranks.** From one full node (8p) to
  128 nodes the speedup is 95×.
- **The sweep is 4% faster than July at 1p and 17–26% faster from 2p up.** Up to 16p, much
  of that is the edge loop. The flow linear solve is also 6–9% faster per iteration, and
  the matrix assembly takes about a third less time per outer iteration in parallel. We
  haven't separated the effects of code changes, node memory and switched-off output.
- **There is one run per N**, so no run-to-run variation. The three July runs differed by
  at most 2.4% up to 256p, 4% at 512p and 14% at 1024p.

### [Fig. 2](figures/fig2_efficiency.png): parallel efficiency

![](figures/fig2_efficiency.png)

- **(b) is the baseline proposed for the paper: efficiency per node relative to one full
  node (8p).** It stays above 100% up to 32 nodes, and is 96% at 64 nodes and 74% at 128
  nodes.
- **The 8p run is slowed by memory overflow (Fig. 3)**, by roughly 10%. The efficiencies
  per node are therefore too high by about the same factor.
- **(a) Relative to 1p, the speedup is more than ideal up to 512p.** At 8p it is 8.7×.
  This comes from the linear solver, which is slower per cell at low rank counts (Fig. 3).
  In July the edge loop hid it.
- **Why 1p is a weak baseline:**
  - The 1p rank needs about 93 GB, plus PETSc's matrix copies, in a 32 GB NUMA domain.
  - Superlinear scaling is, in Hoefler & Belli's words, "an indication of suboptimal
    resource use for small p".
  - Using the smallest representative configuration as the base follows the modified
    strong-scaling efficiency of Li & Ying: E = m·T_m / (P·T_P), with m the base process
    count.

### [Fig. 3](figures/fig3_per_iteration.png): flow linear solve per inner iteration

![](figures/fig3_per_iteration.png)

This takes out the iteration counts and shows the solver kernel alone.

- **Superlinear from 2p, peaking at 133% at 16p.** It stays at 128–130% up to 128p and
  falls to 106% at 1024p. July shows the same shape.
- **The 8p run is slowed by memory overflow.** Its largest rank (rank 4) needs 33 GiB, more
  than its 32 GB NUMA domain holds, and 4.2 GiB of that sits in the domain of rank 5. In the
  first time step, both ranks are slower than the rest in the vector updates (1.4 against
  1.0 ns per cell), although all of rank 5's own memory is local. The likely cause is that
  the two ranks share one domain's memory bandwidth. All other ranks wait for rank 4 in every
  iteration. Those other ranks run at the same speed per cell as at 16p.
- **The cause of the slower 1p–4p runs is not known.** Their memory overflows too, but a
  control run shows that distance alone isn't the reason. Time per cell and call, at most 50
  iterations:

  | ranks | memory outside own domain | matrix–vector product | vector update | ILU0 solve |
  |---|---:|---:|---:|---:|
  | 1 | 76% | 11.1 ns | 1.5 ns | 13.4 ns |
  | 2 | 58–59% | 9.9–10.2 ns | 1.2 ns | 12.5 ns |
  | 4 | 31–40% | 8.6–9.0 ns | 1.0–1.2 ns | 12.1–12.4 ns |
  | 16, memory local | 0% | 7.8 ns | 0.97 ns | 11.5 ns |
  | 16, memory in neighbouring domain | 100% | 7.8 ns | 1.00 ns | 11.5 ns |

  - Placing all memory in the neighbouring domain changes the solver time by under 1%.
  - The kernel's automatic NUMA balancing is one candidate: it moves memory between domains,
    but not memory that is explicitly bound, as in the control. Memory in domains further away
    is another. Neither has been tested.
- **Cache effects are small.** A simulation of the solver's memory accesses on this grid
  gives 7% less memory traffic per cell at 2p than at 1p, and no change from 2p to 16p.
- The data are in `run_12_numa`, `run_13_petsclog`, `run_14_place` and `run_15_membind` on
  Snellius.
- **The decline above 128p** comes from fixed costs per iteration (halo exchange, the
  global reductions in BiCGSTAB, imbalance), which weigh more as each rank's share shrinks.

### [Fig. 4](figures/fig4_breakdown.png): where the time goes

![](figures/fig4_breakdown.png)

- **The flow linear solve takes 79–85% of the time up to 512p**, and 68% at 1024p.
- **At 1024p, startup starts to count:** initialization takes 6.8 s of 70 s.
- **Iteration counts hardly depend on N.** Flow needs 40 outer iterations at 1p and 45–54
  in parallel; inner iterations vary between 10,020 and 10,533.

### [Fig. 6](figures/fig6_memory.png): memory

![](figures/fig6_memory.png)

The figure shows the July runs. The December sweep uses 1–2% less.

- **(a) Memory per rank against the NUMA domain.**
  - Memory from the MODFLOW memory manager is 95 GB at 1p, 59 GB per rank at 2p and
    36–41 GB at 4p, all above the 32 GB domain.
  - At 8p it is 18–29 GB. With PETSc's matrix and ILU copies, which are not counted here,
    the largest rank no longer fits (Fig. 3).
- **(b) Total memory grows from 95 GB (1p) to 269 GB (2048p).**
  - A fit over the 2–64p ranks gives about 1.9 KB per cell plus about 78 KB per exchange
    edge (R² = 0.987).
  - So ranks with the same cell count can differ by up to 1.65× in memory; at 8p, 17.8
    against 29.4 GB.
  - The per-edge overhead has not been traced in the code yet. Without it, a 4p rank
    would need about 27 GB plus PETSc's copies, which is close to the 32 GB domain.

## Earlier runs

### The edge loop in `calc_max_conns` (July runs)

The July build computed the size of the work arrays for the specific discharge by looping
over all exchange edges for every cell. This ran once per run, cost nothing at 1p and
about 3400 s at 2p. [Fig. 5](figures/fig5_correction_validation.png) shows how we removed
it from the July times:

![](figures/fig5_correction_validation.png)

1. Fit budget time per rank = a·cells + c·cells·edges over all 126 ranks of 2–64p in
   run_1. This gives c = 0.80 ns per cell×edge with R² = 0.99998 (a).
2. The ranks synchronize right after the budget step, so the loop adds the *slowest*
   rank's cost to the wall time. Corrected time = measured time − c·max(cells·edges).
3. Check: the other ranks should wait for the slowest one. The measured MPI wait after the
   budgets matches the prediction with slope 1.00 and r = 0.95 (b).

The November rerun with only this fix has identical iteration counts and lies within −2.6%
to +1.6% of the corrected July time from 1p to 32p.

### The slowdown in November

![](figures/fig7_rerun.png)

From 64p up, the November rerun was slower than the corrected July time, by 6% at 64p and
142% at 1024p ([Fig. 7](figures/fig7_rerun.png)). The time was lost outside the linear
solver. **The cause was the shared file system, not the fix or the solver:**

| 128p | build | runs from | wall time |
|---|---|---|---:|
| July | `4f52a0c` | `/scratch-shared` | 456–457 s |
| Nov 30 (control) | `4f52a0c` | `/scratch-shared` | 533 s |
| Dec 2 (diagnostic) | `2f7b8c4` + timers + send fix | `/scratch-shared` | 509 s |
| Dec 3 (diagnostic) | `2f7b8c4` + timers + send fix | `/dev/shm` | 410 s |

- The July build was just as slow when run again in November
  ([data/control_128p.csv](data/control_128p.csv)).
- In the slow runs, messages arrived 0.6–8.4 s late, only at the start of a time step and in
  12–17 of the 20 steps. Run from node memory, these delays disappear.
- The likely mechanism is that a rank blocks while writing output and the others wait for it
  in the next MPI exchange. The blocked write itself was not observed directly.

This is why the December sweep runs from node memory with output off.

## Open items

- The first outer iteration of the flow solution reaches `INNER_MAXIMUM` (500) in nearly
  every time step, in all builds. A reviewer may ask about this.
- Explain why the parallel runs need more flow outer iterations (45–54) than 1p (40).
- At 1p, flow assembly is 22% slower than in July (2,587 s against 2,112 s), while it is
  faster in parallel. The cause is unknown; it is 1% of the 1p run time.
- 2048p was run only in July, where it took 377 s because initialization and assembly broke
  down. It has not been rerun with the fixes.
- `swf-dfw.f90` in `develop` still has the same slow edge loop.
- Trace the memory overhead of about 78 KB per exchange edge. It makes the largest rank at
  8p overflow its NUMA domain.

## References

- Hoefler, T., Belli, R. (2015). Scientific benchmarking of parallel computing systems:
  twelve ways to tell the masses when reporting performance results. SC15.
  [doi:10.1145/2807591.2807644](https://doi.org/10.1145/2807591.2807644).
  - Rule 1: report the base case of a speedup and its absolute performance.
  - §5.1: superlinear speedup indicates suboptimal resource use for small p.
  - §2.1.3: use the whole node. Our runs use 8 of 128 cores per node, which the paper
    needs to justify.
- Li, Y., Ying, L. (2017). Distributed-memory hierarchical interpolative factorization.
  [arXiv:1607.00346](https://arxiv.org/abs/1607.00346),
  [doi:10.1186/s40687-017-0100-6](https://doi.org/10.1186/s40687-017-0100-6) (journal
  not yet confirmed). Gives the modified strong-scaling efficiency relative to the
  smallest process count m.
- Verkaik, J., et al. (2024). GLOBGM v1.0: a parallel implementation of a 30 arcsec
  PCR-GLOBWB-MODFLOW global-scale groundwater model. GMD 17, 275–300.
  [doi:10.5194/gmd-17-275-2024](https://doi.org/10.5194/gmd-17-275-2024). Parallel
  MODFLOW 6 on Snellius; they chose the cores per node from a single-node memory
  bandwidth test.
