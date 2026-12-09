# Strong scaling of the CONUS model on Snellius

Findings from the `*_disv_ptcfix` sweep of the CONUS groundwater flow model with the
parallel (extended) build of MODFLOW 6 on the Snellius `rome` partition. The figures
are made by [plot_scaling.py](plot_scaling.py) from the CSV files in [data/](data/):

```
pixi run python doc/snellius-scaling/conus/plot_scaling.py
```

## Setup

**Model.** 256 GWF submodels (`ngwm_000`–`ngwm_255`), each a single-layer DISV grid of
about 488 k cells. That makes 124.9 M cells in total, all active (`IDOMAIN CONSTANT 1`).

- **Packages:** NPF, IC, DRN, GHB, RCH, and OC with NetCDF mesh output.
- **Formulation:** Newton with under-relaxation. One time step.
- **Exchanges:** 677 GWF-GWF exchanges with 422,276 connections in total, using
  `ANGLDEGX`, `CDIST` and `NEWTON`. A model has 939–4,234 exchange connections and 1–8
  neighbours.
- **No specific discharge** is computed, so the `calc_max_conns` defect found in
  saltfingers3D plays no role here: the budget step takes under 0.4 s in every run.

**Distribution.** Every process count runs the same 256 submodels; only the `HPC6`
partition file `ngwm_<N>p.hpc` changes. N divides 256 at every process count, so each
rank holds 256/N whole models and the same number of cells.

**Solver.** IMS with `COMPLEXITY complex`, which uses pseudo-transient continuation
(PTC).

- **Nonlinear:** `OUTER_DVCLOSE` 1e-4, up to 2,500 outer iterations.
- **Linear:** BiCGSTAB with at most 50 inner iterations per outer iteration,
  `INNER_DVCLOSE` 1e-5 and `INNER_RCLOSE` 1000.
- **In PETSc 3.22.0:** block Jacobi, with IMS ILUT as the sub-preconditioner (fill
  level 14, drop tolerance 1e-4), and PETSc's L2-norm convergence test
  (`-use_petsc_cnvg`).
- The `.petscrc` options for AMG were commented out for these runs.

**Build.** Module `MODFLOW/6.8.2rc-foss-2024a-d2368fb`, compiled Oct 29 2026 with GCC
13.3.0.

- Commit `d2368fb` is on the fork's `snellius` branch. Its Fortran source is identical
  to upstream `develop` at `3895c4735` (2026-10-28), which includes the PTC fix
  #3092. Only `meson.build` (the minimum Meson version) and `environment.yml` differ.
- The binary reports version `6.9.0.dev0`. The "6.8.2rc" in the module name is a label.
- It predates the MpiRouter fix
  [#3275](https://github.com/MODFLOW-USGS/modflow6/pull/3275), which in saltfingers3D
  removed one late rank per flow assembly step. Here its cost is bounded by the MPI waits,
  which are small: the median per rank is 4–24 s over a whole run (Fig. 4).

**Placement.** One batch of jobs, run on Oct 29–30 2026, exclusive nodes, with the
rankfiles from `run_examples_mr/hostfile`.

| N | nodes | ranks per node | rankfile |
|---|---|---|---|
| 4 | 1 | 4 | `hf_4_4` |
| 8 | 2 | 4 | `hf_8_4` |
| 16–256 | 2–32 | 8 | `hf_N_8` |

Only 16–256p have the same per-node layout, so **16p (2 nodes) is the baseline**, and
4p and 8p appear only in Figs. 1, 3, 4 and 5. Each N was run once.

**The partition-rule reruns.** Reruns of 16p, 32p, 64p and 128p with the same build,
input and rankfile. Only the partition file differs, and only in two models: one
model trades ranks with `ngwm_043`, so that `ngwm_043` shares a rank with `ngwm_049`.
This follows a simple rule: where a rank holds more than one model, keep `ngwm_043`
with `ngwm_049` and `ngwm_040` with `ngwm_041`, the two boundaries that end the slowest
runs (see Fig. 7). In the original partitions 040 and 041 already share a rank at
these N. 256p, with one model per rank, can't follow the rule and wasn't rerun.

| N | job | date | change in `ngwm_<N>p.hpc` | cross-rank connections |
|---|---|---|---|---|
| 16 | 29874632 | Nov 30 | 043: rank 3 → 2, 056: rank 2 → 3 | 83,889 → 87,023 (+3.7%) |
| 32 | 29746489 | Nov 27 | 043: rank 4 → 19, 056: rank 19 → 4 | 133,214 → 134,532 (+1.0%) |
| 64 | 29866894 | Nov 30 | 043: rank 20 → 21, 056: rank 21 → 20 | 199,206 → 200,649 (+0.7%) |
| 128 | 29874633 | Nov 30 | 043: rank 19 → 18, 048: rank 18 → 19 | 290,704 → 291,722 (+0.4%) |

The swapped models are the same size to within 9 cells (043: 487,826, 048: 487,830,
056: 487,835; `data/models.csv`), so the load balance is unchanged. The input is in
`~/prjs0960/conus_swap/` on Snellius. In the figures these runs are the orange diamonds
(Fig. 2: black).

**Timing source.** Wall times are the "Elapsed run time" in the rank-0 listing file, as
for saltfingers3D. The breakdown (Fig. 4) and the time per inner iteration come from the
MODFLOW 6 profiler, which measures CPU time and misses time a rank spends blocked in file
access. At rank 0 that gap is 12–527 s per run (see [Caveats](#caveats)). All 508 ranks of
the original runs and all 240 ranks of the reruns terminated normally.

| N | nodes | wall time | outer iterations | inner iterations | s per inner iteration | efficiency per node vs 16p | per inner iteration vs 16p |
|---|---|---|---|---|---|---|---|
| 4 | 1 | 21.1 h | 347 | 9,140 | 6.59 | – | – |
| 8 | 2 | 9.31 h | 342 | 9,111 | 2.85 | – | – |
| 16 | 2 | 4.88 h | 365 | 9,364 | 1.455 | 100% | 100% |
| 32 | 4 | 3.00 h | 409 | 12,504 | 0.692 | 81% | 105% |
| 64 | 8 | 4,855 s | 379 | 10,201 | 0.370 | 90% | 98% |
| 128 | 16 | 2,479 s | 375 | 10,786 | 0.182 | 89% | 100% |
| 256 | 32 | 1,602 s | 496 | 13,746 | 0.093 | 69% | 98% |
| **16, rule** | 2 | 4.56 h | **314** | **8,971** | 1.401 | 107% | 104% |
| **32, rule** | 4 | 2.29 h | **322** | **8,687** | 0.726 | 106% | 100% |
| **64, rule** | 8 | 4,326 s | **319** | **8,947** | 0.366 | 102% | 100% |
| **128, rule** | 16 | 2,289 s | **323** | **9,725** | 0.179 | 96% | 102% |

The efficiencies of the reruns are also relative to the *original* 16p run, which is
why the 16p rerun comes out above 100%.

## Figures and the factors that explain them

### [Fig. 1](figures/fig1_wall_time.png): wall-clock time

![](figures/fig1_wall_time.png)

- **Time falls from 21.1 h (4p, 1 node) to 4.88 h (16p, 2 nodes) to 26.7 min (256p, 32
  nodes).** From 16p to 256p that is an 11.0× speedup on 16× the nodes.
- **The curve isn't smooth.** 32p and 256p are slower than ideal, while 64p and 128p
  stay close to it. The iteration counts in Fig. 3 explain this; the hardware doesn't.
- **With the partition rule, every N from 16p to 128p gets faster** (diamonds), and
  the curve follows the ideal line: −6.6% at 16p, −23% at 32p, −10.9% at 64p and −7.7% at
  128p. Same nodes, same number of ranks, same cells per rank.

### [Fig. 2](figures/fig2_efficiency.png): efficiency per node relative to 16p

![](figures/fig2_efficiency.png)

- **The linear solver scales almost ideally.** Measured as time per inner iteration,
  efficiency stays at 98–105% from 2 to 32 nodes.
  - No superlinear effect, unlike saltfingers3D, where the solver is slower per cell at 8p
    and below (see saltfingers3D, Fig. 3).
- **Wall-clock efficiency (81%, 90%, 89%, 69%) almost exactly follows the change in
  inner iterations.** Efficiency per inner iteration × (inner iterations at 16p / inner
  iterations at N) gives 79%, 90%, 87% and 67%, against 81%, 90%, 89% and 69% measured.
  So nearly all the loss in efficiency comes from extra iterations. Communication and
  hardware account for very little.
- **The reruns confirm this directly:** their efficiency per inner iteration is
  100–104% (open diamonds), as in the original runs, while wall-clock efficiency rises to
  96–107%. Only the iteration count changed.

### [Fig. 3](figures/fig3_iterations.png): outer and inner iterations

![](figures/fig3_iterations.png)

- **Inner iterations rise from 9.4 k (16p) to 13.7 k (256p), +47%, but not steadily:**
  32p needs 12.5 k while 64p needs 10.2 k.
  - Block Jacobi applies ILUT to each rank's own block. More ranks means more blocks and
    a weaker preconditioner.
  - How much weaker depends on *which* model boundaries become rank boundaries. That
    varies with the partition, which is why the curve isn't monotonic.
- **Outer iterations range from 342 to 496.** Each outer iteration is capped at 50
  inner iterations, so a weaker preconditioner also leaves each linear solve less
  converged, and the nonlinear (PTC/Newton) path then needs more steps. 256p has the
  most of both.
- **With the partition rule, the outer iterations are flat: 314–323 from 16p to
  128p**, against 365–409 with the original partitions, and fewer than any original run
  (342 at 8p). The inner iterations become 8,687–9,725.
  - So the count at a given N isn't a property of N alone: partitions with the same N
    and the same balance differ by 4–44% in inner iterations.
  - The inner iterations still rise slightly with N (8.7–9.0 k up to 64p, 9.7 k at
    128p), as expected from the block Jacobi preconditioner.
- **These counts are much steadier than in the August sweep** (outer iterations
  307–1,008), presumably thanks to the PTC fix #3092 in this build.

### [Fig. 7](figures/fig7_swap_test.png): partition sensitivity and the partition rule

![](figures/fig7_swap_test.png)

This is what happens in real applications: **where the rank boundaries fall matters as
much as how many there are.** One cell on one rank boundary cost the 32p run 44% more
inner iterations and 31% more wall time, and moving that boundary removed the cost.
Applying the same partition rule at 16p, 64p and 128p made each of them faster too.

The history of each outer iteration in the per-rank listing files shows where the extra
cost arises. Each rank's listing reports only its own models, so the location of the
largest head change in the whole domain needs all ranks' files combined. In the figure,
colour marks the partition (blue original, orange rule) and line style the number of
processes.

- **The first 100 outer iterations are identical in cost in every run:** each hits the
  50-iteration cap, 5,000 inner iterations in total. All runs but the original 64p
  (7,486) still have exactly 7,500 at outer iteration 150.
- **After that, the original 32p falls behind.**
  - In outer iterations 101–200 it needs 4,849 inner iterations, with 85 linear solves
    hitting the cap. The original 16p and 64p need 3,413 (53 capped) and 3,556 (50
    capped).
  - In outer iterations 201–300 it needs 1,779, against 677 and 1,004.
- **The nonlinear progress itself is similar:** every original run reaches residual 1e4
  at outer iteration 191–213; 32p does so at 197.
- **Every original run ends with a slow decay of the head change at one cell**, roughly
  halving every 25 outer iterations until it drops below `OUTER_DVCLOSE` (panel b, blue
  tails). Which cell that is depends on the partition:
  - **16p:** an interior cell of `ngwm_079` (cell 293,493), and at the end `ngwm_040`
    cell 354,839, near the 040–041 boundary.
  - **32p:** **`ngwm_049` cell 344,000**, which dominates 177 of the final outer
    iterations. It lies on the 043–049 exchange boundary.
  - **64p:** cells of `ngwm_079` and `ngwm_078`, and at the end the other side of the
    043–049 boundary (`ngwm_043` cell 307,565).
  - **128p:** cells of `ngwm_086` and `ngwm_084`.
- Cell 344,000 is a drain cell with conductance 4.96e4. That value isn't exceptional:
  12.5% of all drain cells, and 13.4% of those in `ngwm_049`, are at or above it (Fig. 6).
  The conductance alone doesn't explain the slow convergence there.
- **Mechanism:** a slowly converging nonlinear spot on a rank boundary. Block Jacobi
  drops the coupling across that boundary from the preconditioner, and the inner solves
  are capped at 50 iterations, so the correction across the boundary converges only
  through the outer iterations.
- **Test, confirmed at 32p:** the rerun with `ngwm_043` on the same rank as `ngwm_049`.
  - **(a)** By outer iteration 200 the original 32p has 9,849 inner iterations, which
    is 1,000–1,500 more than the other original runs (8,413–8,877). The rerun has 8,319.
  - **(b)** The original 32p first reduces the head change faster than the others, but
    from outer iteration 230 (change about 1e-2) it enters the slow tail at cell
    344,000 and needs 180 more outer iterations. The rerun decays at a steady rate down
    to `OUTER_DVCLOSE` and finishes at outer iteration 322.
  - Outer iterations: 409 → 322 (−21%). Inner iterations: 12,504 → 8,687 (−31%). Wall
    time: 10,789 s → 8,260 s (−23%).
- **The rule at the other N:**

  | N | outer | inner | wall time | slowest cell at the end (rule partition) |
  |---|---|---|---|---|
  | 16 | 365 → 314 (−14%) | 9,364 → 8,971 (−4%) | 17,567 → 16,415 s (−6.6%) | `ngwm_079` cell 294,635, `ngwm_074` cell 7,431 |
  | 32 | 409 → 322 (−21%) | 12,504 → 8,687 (−31%) | 10,789 → 8,260 s (−23%) | `ngwm_072` cell 392,848 |
  | 64 | 379 → 319 (−16%) | 10,201 → 8,947 (−12%) | 4,855 → 4,326 s (−10.9%) | `ngwm_074` cell 7,431 |
  | 128 | 375 → 323 (−14%) | 10,786 → 9,725 (−10%) | 2,479 → 2,289 s (−7.7%) | `ngwm_079` cell 294,635, `ngwm_074` cell 7,431 |

  - **All four reruns decay at a steady rate down to `OUTER_DVCLOSE`** (panel b, orange)
    and finish within 9 outer iterations of each other. None has the long flat tail of
    the original 32p, 64p and 128p.
  - **The run is still limited by a slow cell at the end, but mostly the same one at
    every N** (`ngwm_074` cell 7,431 or `ngwm_079` cell 294,635). With the rule, the
    remaining tail belongs to the model rather than to the partition.
  - At 16p, inner iterations fall less than outer iterations: the original's tail
    iterations were cheap, with few inner iterations each.
- **A caveat on the mechanism:** the gain at 128p doesn't come from the 043–049
  boundary. The original 128p ends on cells of `ngwm_086` and `ngwm_084`, which the swap
  didn't move. Moving two models changes the path of the whole nonlinear solve, not only
  near the moved boundary. So the evidence supports "iteration counts depend on the
  partition by 4–44%, and the slowest cells sit on rank boundaries"; it doesn't show
  that the rule removes a specific cost at every N.
- **What this means:**
  - Partitioners that only balance load and minimize cut edges don't see this. It
    depends on the solution, so it can only be found after a run.
  - For a production model that is run many times, one look at where the largest head
    change sits at the end of a run is enough to find such a boundary, and keeping
    those models together is cheap: here at most 3.7% more cross-rank connections.
- **A higher `INNER_MAXIMUM` doesn't help.** At 256p with the original partition, raising
  it from 50 to 100 (job 29900322, Dec 1) cut the outer iterations from 495 to 385 but
  raised the inner iterations from 13,742 to 17,612 (counted from the per-rank listings).
  The run took 29:07 instead of 26:42.
  - In the slow tail each linear solve stops on `INNER_DVCLOSE` (1e-5) or `INNER_RCLOSE`
    (1000) after 6–14 iterations, not on the cap, so a higher cap can't remove the tail.
  - Not yet tested: whether AMG or tighter inner tolerances make the count independent of
    the partition.

### [Fig. 6](figures/fig6_drain_conductance.png): drain conductances

![](figures/fig6_drain_conductance.png)

The share of drain cells with a conductance at or above a given value, for all 256
models and for `ngwm_049`. The histogram was computed on Snellius from all 122.5 M
drain entries (`data/drain_conductance_hist.csv`). The dashed line marks the cell that
limits convergence at 32p.

### [Fig. 4](figures/fig4_breakdown.png): where the time goes

![](figures/fig4_breakdown.png)

- **The breakdown is almost the same at every N** (shares of the wall time).
  - Linear solve: 77.5–80.5%.
  - Formulate: 7–8%.
  - Initialize: 3.5–5%.
  - Other, mostly PTC calculations, MPI waits, output and time blocked in file access:
    8.5–10%.
- So no part of the run stops scaling within 4–256p. That's unlike saltfingers3D at
  2048p, where initialization and Formulate took over.
- **Load balance is perfect.**
  - Every rank holds the same number of cells.
  - Per-rank linear-solve times differ by at most 0.4%.
  - The median MPI wait per rank is 4–24 s over a whole run.

### [Fig. 5](figures/fig5_memory.png): memory

![](figures/fig5_memory.png)

- **(a) Memory per rank.**
  - At 4p, each rank uses 41 GB, more than one 32 GB NUMA domain. From 8p on it fits:
    21 GB at 8p and about 1 GB at 256p.
  - These are MODFLOW's own arrays. PETSc's matrix and ILUT copies come on top and are
    not counted. In saltfingers3D they pushed the largest 8p rank over its domain.
  - Above about 32p, memory per rank falls more slowly than 1/N.
- **(b) Total memory grows from 163 GB (4p) to 262 GB (256p).**
  - A fit over all 508 ranks gives 1.26 KB per cell + **93 KB per exchange connection
    that crosses ranks** + 0.1 GB per rank (R² = 0.9997).
  - Exchange connections between models on the same rank cost almost nothing.
  - saltfingers3D showed the same order of overhead (78 KB per edge). Both point at a
    per-connection cost in the parallel exchange or interface code that hasn't been
    traced yet.

### The 4 ranks-per-node points

- **4p → 8p** doubles both the ranks and the nodes (4 per node in both). The time per
  inner iteration falls 2.31× (116%).
  - 4p ranks need 41 GB, more than their 32 GB domain. In saltfingers3D, ranks that
    overflow their domain are also slower per cell, but not because the memory is further
    away: a control run with all memory in the neighbouring domain was under 1% slower.
    The cause is not known.
- **8p → 16p** runs on the same 2 nodes with twice the ranks per node. The time per
  inner iteration falls 1.96× (98%), so memory bandwidth isn't saturated at 8 ranks per
  node with this placement.

## Caveats

- **One run per N**, so there's no estimate of run-to-run variation. For saltfingers3D,
  three runs per N differed by at most 2.4% up to 256p, 4% at 512p and 14% at 1024p.
- **All runs read and write on the shared file system** (`/scratch-shared`, NetCDF
  output). In saltfingers3D this slowed runs in late November: a rank blocked in file
  access, and the others waited for it in the next MPI exchange.
- **The originals are from Oct 29–30, the reruns from Nov 27 (32p) and Nov 30 (16p, 64p,
  128p)**, while that slowdown was present. CONUS is barely affected:
  - Time outside the profiler (wall time minus the profiler's total, rank 0) is 12–120 s
    for the originals from 16p to 256p and 28–276 s for the reruns, under 2% of any run.
  - Formulate per outer iteration is within 1.5% of October at every N, and Initialize
    within 4.4%.
  - Rank 0 waits longer in `MPI_WaitAll`: 42–58 s per run against 3–9 s in October.
    That fits the slowdown, but it is under 2.5% of any run.
  - Time per inner iteration is within ±4% of October (32p: +5%, with 1% more
    cross-rank connections).
  - So the reruns' wall-time gains are, if anything, slightly understated, and the
    iteration counts aren't affected.
- All times are from rank 0. Given the balance above, other ranks differ by well under
  1%.

## Open items

- Trace the memory overhead of about 93 KB per cross-rank exchange connection, which is
  shared with saltfingers3D.
- Optional: an AMG preconditioner run (`PCTYPE=amg` in `slurm.batch`), or tighter
  `INNER_DVCLOSE` and `INNER_RCLOSE` at the original 32p partition, to see whether the
  growth in iterations and the partition sensitivity disappear. This is also the only option at 256p, where each rank holds one model and
  the partition rule can't apply.
