"""Scaling figures for the saltfingers3D benchmark on Snellius (rome partition).

Reads the CSV files in ./data (extracted from the MODFLOW 6 listing files), writes the
scaling table to ./data/derived_scaling.csv and the figures to ./figures. Wall times are
the "Elapsed run time" of the rank-0 listing; the profiler sections measure CPU time.

  run_11_shm       the sweep for the paper: develop with both fixes, run from
                   node memory
  run_1 - run_3    July 2026, build 4f52a0c; corrected for the calc_max_conns edge
                   loop, whose cost is fitted below
  run_4_spdisfix   November 2026, 4f52a0c plus only the calc_max_conns fix (2f7b8c4)

Run from anywhere:  pixi run python doc/snellius-scaling/saltfingers3d/plot_scaling.py
"""

import csv
import re
import statistics as st
from collections import defaultdict
from pathlib import Path

import matplotlib as mpl
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.ticker import FixedLocator, NullLocator

HERE = Path(__file__).resolve().parent
DATA = HERE / "data"
FIGS = HERE / "figures"

# machine / model facts (see README.md)
RANKS_PER_NODE = 8
NCPL_TOTAL = 230_400  # cells per layer, undivided model
NUMA_DOMAIN_GB = 32.0  # rome node: NPS4, 8 domains x 32 GB
NODE_GB = 256.0
L2_KB = 512.0  # per core, AMD EPYC 7H12
L3_KB = 16 * 1024.0  # per 4-core CCX

# reference palette (dataviz skill, light mode), fixed order
C_SWEEP = "#257de0"  # slot 1, blue: the paper sweep
C_JULY = "#f47230"  # slot 2, orange: July sets
C_RERUN = "#00b894"  # slot 3, green: November rerun
SWEEP = "run_11_shm"
RERUN = "run_4_spdisfix"
STACK = ["#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17"]
INK = "#191919"
INK2 = "#666666"
GRID = "#e6e6e6"

mpl.rcParams.update(
    {
        "font.size": 9,
        "axes.edgecolor": INK2,
        "axes.labelcolor": INK,
        "axes.titlesize": 10,
        "axes.titleweight": "bold",
        "axes.titlelocation": "left",
        "axes.spines.top": False,
        "axes.spines.right": False,
        "axes.grid": True,
        "grid.color": GRID,
        "grid.linewidth": 0.6,
        "xtick.color": INK2,
        "ytick.color": INK2,
        "legend.frameon": False,
        "lines.linewidth": 2.0,
        "lines.markersize": 5,
        "savefig.dpi": 200,
        "savefig.bbox": "tight",
    }
)


def read_csv(name):
    with open(DATA / name, newline="") as f:
        return list(csv.DictReader(f))


def elapsed(r):
    """Wall time in seconds from the listing's "Elapsed run time"."""
    unit = {"Days": 86400, "Hours": 3600, "Minutes": 60, "Seconds": 1}
    parts = re.findall(r"([\d.]+) (Days|Hours|Minutes|Seconds)", r["elapsed"])
    return sum(float(v) * unit[u] for v, u in parts)


def log2_axis(ax, nprocs, rotate=False):
    ax.set_xscale("log", base=2)
    ax.xaxis.set_major_locator(FixedLocator(nprocs))
    ax.xaxis.set_minor_locator(NullLocator())
    ax.set_xticklabels([str(n) for n in nprocs], rotation=45 if rotate else 0)
    ax.set_xlabel("MPI processes (8 per node)")


def shade_single_node(ax, label=True, y=0.03, va="bottom"):
    ax.axvspan(0.75, 11, color="#f2f2f2", zorder=0, lw=0)
    if label:
        ax.text(
            2.9,
            y,
            "one node",
            transform=ax.get_xaxis_transform(),
            ha="center",
            va=va,
            color=INK2,
            fontsize=8,
        )


def save(fig, name):
    FIGS.mkdir(exist_ok=True)
    for ext in ("png", "pdf"):
        fig.savefig(FIGS / f"{name}.{ext}")
    plt.close(fig)


# ---------------------------------------------------------------- load data
timings_all = read_csv("timings_rank0.csv")
timings = [r for r in timings_all if r["set"] not in (RERUN, SWEEP)]
sweep = {int(r["nproc"]): r for r in timings_all if r["set"] == SWEEP}
rerun = {int(r["nproc"]): r for r in timings_all if r["set"] == RERUN}
iters = read_csv("iterations.csv")
budget = read_csv("budget_per_rank.csv")
waits = {
    (r["nproc"], r["rank"]): float(r["wait_s"])
    for r in read_csv("mpi_wait_per_rank.csv")
}
loopmax = {
    int(r["nproc"]): float(r["max_cells_x_edges"])
    for r in read_csv("edge_loop_max_rank.csv")
}
memory = read_csv("memory_per_rank.csv")

by_n = defaultdict(list)
for r in timings:
    by_n[int(r["nproc"])].append(r)
NPROCS = sorted(by_n)


def mean(n, key):
    return st.mean(float(r[key]) for r in by_n[n])


run = {n: [elapsed(r) for r in by_n[n]] for n in NPROCS}
run_mean = {n: st.mean(v) for n, v in run.items()}

# ------------------------------------------- fit the calc_max_conns edge loop
# budget time per rank = a * cells + c * cells * edges   (all 20 time steps)
cells = np.array([int(r["ncpl"]) * int(r["nlay"]) for r in budget], float)
edges = np.array([float(r["nedges"]) for r in budget])
bud = np.array([float(r["budget_s"]) for r in budget])
X = np.c_[cells, cells * edges]
(a_fit, c_fit), *_ = np.linalg.lstsq(X, bud, rcond=None)
bud_pred = X @ np.array([a_fit, c_fit])
r2_budget = 1 - ((bud - bud_pred) ** 2).sum() / ((bud - bud.mean()) ** 2).sum()

# independent check: other ranks wait for the slowest rank's loop
loop_rank = {
    (r["nproc"], r["rank"]): c_fit * int(r["ncpl"]) * int(r["nlay"]) * int(r["nedges"])
    for r in budget
}
wait_pred, wait_meas = [], []
for n in sorted({k[0] for k in loop_rank}, key=int):
    ks = [k for k in loop_rank if k[0] == n]
    mx = max(loop_rank[k] for k in ks)
    for k in ks:
        wait_pred.append(mx - loop_rank[k])
        wait_meas.append(waits[k])
wait_pred, wait_meas = np.array(wait_pred), np.array(wait_meas)
wslope, wicpt = np.polyfit(wait_pred, wait_meas, 1)
wcorr = np.corrcoef(wait_pred, wait_meas)[0, 1]

# memory per rank = m_cell * cells + m_edge * edges + const   (ranks 2-64p)
mem_rank = np.array([float(r["mem_gb"]) for r in budget])
Xm = np.c_[cells, edges, np.ones_like(edges)]
(m_cell, m_edge, m_const), *_ = np.linalg.lstsq(Xm, mem_rank, rcond=None)
r2_mem = (
    1
    - ((mem_rank - Xm @ np.array([m_cell, m_edge, m_const])) ** 2).sum()
    / ((mem_rank - mem_rank.mean()) ** 2).sum()
)

loop = {n: c_fit * loopmax[n] for n in NPROCS}  # wall-time cost (slowest rank)
corr_mean = {n: run_mean[n] - loop[n] for n in NPROCS}

t1c, t8c = corr_mean[1], corr_mean[8]


def nodes(n):
    return max(1, n // RANKS_PER_NODE)


eff1_c = {n: t1c / corr_mean[n] / n for n in NPROCS}
effn_c = {n: t8c / corr_mean[n] / nodes(n) for n in NPROCS if n >= 8}

# the paper sweep: one run per N, no correction needed
NSW = sorted(sweep)
sw = {n: elapsed(sweep[n]) for n in NSW}
eff1_s = {n: sw[1] / sw[n] / n for n in NSW}
effn_s = {n: sw[8] / sw[n] / nodes(n) for n in NSW if n >= 8}
xs = np.array(NSW, float)

# rerun with the fix: measured directly, no correction
NRR = sorted(rerun)
rr = {n: elapsed(rerun[n]) for n in NRR}
rr_ratio = {n: rr[n] / corr_mean[n] for n in NRR}
xr = np.array(NRR, float)

inner_all = {(r["set"], int(r["nproc"])): int(r["inner1"]) for r in iters}
with open(DATA / "derived_scaling.csv", "w", newline="") as f:
    cols = (
        "nproc,nodes,elapsed_s,eff_vs_1p,eff_per_node_vs_8p,outer_flow,inner_flow,"
        "july_n_runs,july_mean_s,july_min_s,july_max_s,july_edge_loop_s,"
        "july_corrected_s,july_eff_vs_1p_corrected,july_eff_per_node_vs_8p_corrected,"
        "rerun_s,rerun_vs_july_corrected"
    )
    w = csv.writer(f, lineterminator="\n")
    w.writerow(cols.split(","))
    for n in NPROCS:
        row = [n, nodes(n)]
        if n in sw:
            row += [f"{sw[n]:.1f}", f"{eff1_s[n]:.3f}"]
            row += [f"{effn_s[n]:.3f}" if n >= 8 else ""]
            row += [sweep[n]["solve1_n"], inner_all[SWEEP, n]]
        else:
            row += [""] * 5
        row += [len(run[n]), f"{run_mean[n]:.1f}", f"{min(run[n]):.1f}"]
        row += [f"{max(run[n]):.1f}", f"{loop[n]:.1f}", f"{corr_mean[n]:.1f}"]
        row += [f"{eff1_c[n]:.3f}", f"{effn_c[n]:.3f}" if n >= 8 else ""]
        row += [f"{rr[n]:.1f}", f"{rr_ratio[n]:.3f}"] if n in rr else ["", ""]
        w.writerow(row)

# ------------------------------------------------------- fig 1: wall time
fig, ax = plt.subplots(figsize=(6.2, 4.2))
shade_single_node(ax)
x = np.array(NPROCS, float)
ax.plot(xs, sw[8] * 8 / xs, ls=(0, (4, 3)), lw=1.2, color=INK2, zorder=1)
ax.text(
    300,
    sw[8] * 8 / 300 * 0.6,
    "ideal, from 8p (one node)",
    color=INK2,
    fontsize=8,
    ha="right",
    va="top",
)
ym = np.array([run_mean[n] for n in NSW])
lo = ym - np.array([min(run[n]) for n in NSW])
hi = np.array([max(run[n]) for n in NSW]) - ym
ax.errorbar(
    xs,
    ym,
    yerr=[lo, hi],
    color=C_JULY,
    marker="s",
    ms=4,
    capsize=2,
    lw=1.4,
    label="July, old build (mean, min-max of 3 runs)",
    zorder=3,
)
ax.plot(
    xs,
    [sw[n] for n in NSW],
    color=C_SWEEP,
    marker="o",
    label="December, with the fixes (1 run)",
    zorder=4,
)
ax.set_yscale("log")
ax.set_ylabel("wall-clock time (s)")
log2_axis(ax, NSW)
ax.set_title("Strong scaling: wall-clock time")
ax.legend(loc="upper right", fontsize=8)
for n, lab, off in (
    (1, f"{sw[1] / 3600:.1f} h", (-2, -16)),
    (8, f"{sw[8] / 3600:.1f} h", (-6, -14)),
    (1024, f"{sw[1024]:.0f} s", (15, -3)),
):
    ax.annotate(
        lab,
        (n, sw[n]),
        textcoords="offset points",
        xytext=off,
        ha="center",
        color=INK,
        fontsize=8,
    )
save(fig, "fig1_wall_time")

# ------------------------------------------------------ fig 2: efficiency
fig, (axa, axb) = plt.subplots(1, 2, figsize=(10.0, 4.0), sharey=True)
shade_single_node(axa, y=0.97, va="top")
xn = [n for n in NSW if n >= 8]
for ax_, ns, e_s, e_c in (
    (axa, NSW, eff1_s, eff1_c),
    (axb, xn, effn_s, effn_c),
):
    ax_.axhline(1.0, color=INK2, lw=1, ls=(0, (4, 3)))
    ax_.plot(
        ns,
        [e_c[n] for n in ns],
        color=C_JULY,
        marker="s",
        ms=4,
        lw=1.4,
        label="July, corrected for the edge loop",
    )
    ax_.plot(
        ns, [e_s[n] for n in ns], color=C_SWEEP, marker="o", label="December sweep"
    )
    log2_axis(ax_, ns, rotate=True)
    ax_.yaxis.set_major_formatter(mpl.ticker.PercentFormatter(1.0, decimals=0))
    ax_.set_ylim(0, 1.3)
    ax_.legend(loc="lower left")
for n, off in ((16, (0, 8)), (128, (0, 8)), (512, (12, 13)), (1024, (13, 5))):
    axb.annotate(
        f"{100 * effn_s[n]:.0f}%",
        (n, effn_s[n]),
        textcoords="offset points",
        xytext=off,
        ha="center",
        fontsize=8,
        color=INK,
    )
axa.set_title("(a) Efficiency relative to 1 process")
axa.set_ylabel("parallel efficiency")
axb.set_title("(b) Efficiency per node relative to 1 node (8p)")
axb.set_xlabel("MPI processes (nodes = processes / 8)")
save(fig, "fig2_efficiency")

# ------------------------------- fig 3: flow linear solve per inner iteration
inner = {n: inner_all["run_1", n] for n in NPROCS}
t_it = {n: mean(n, "lin1_s") / inner[n] for n in NPROCS}
eff_it = {n: t_it[1] / t_it[n] / n for n in NPROCS}
reuse_kb = {n: 2 * (NCPL_TOTAL / n) * 8 / 1024 for n in NPROCS}

fig, (axa, axb) = plt.subplots(
    2, 1, figsize=(6.2, 5.6), sharex=True, gridspec_kw={"height_ratios": [3, 2]}
)
shade_single_node(axa)
axa.axhline(1.0, color=INK2, lw=1, ls=(0, (4, 3)))
axa.plot(
    x,
    [eff_it[n] for n in NPROCS],
    color=C_JULY,
    marker="s",
    ms=4,
    lw=1.4,
    label="July",
)
t_it_s = {n: float(sweep[n]["lin1_s"]) / inner_all[SWEEP, n] for n in NSW}
eff_it_s = {n: t_it_s[1] / t_it_s[n] / n for n in NSW}
axa.plot(
    xs, [eff_it_s[n] for n in NSW], color=C_SWEEP, marker="o", label="December sweep"
)
axa.legend(loc="lower center")
axa.yaxis.set_major_formatter(mpl.ticker.PercentFormatter(1.0, decimals=0))
axa.set_ylim(0.8, 1.45)
axa.set_ylabel("efficiency per\ninner iteration")
axa.set_title("(a) Flow linear solve: time per inner iteration vs 1 process")
for n, off in ((1, (0, -15)), (16, (0, 8)), (1024, (14, 10))):
    lab = f"{t_it_s[n]:.2f} s" if t_it_s[n] >= 1 else f"{1000 * t_it_s[n]:.3g} ms"
    axa.annotate(
        lab + " / it",
        (n, eff_it_s[n]),
        textcoords="offset points",
        xytext=off,
        ha="center",
        fontsize=8,
        color=INK,
    )

shade_single_node(axb, label=False)
axb.plot(x, [reuse_kb[n] for n in NPROCS], color=INK2, marker="o")
axb.set_ylim(1, 1e5)
for val, lab in ((L2_KB, "L2 per core (512 KB)"), (L3_KB, "L3 per CCX (16 MB)")):
    axb.axhline(val, color=INK2, lw=1, ls=(0, (2, 2)))
    axb.text(1500, val * 1.15, lab, color=INK2, fontsize=8, ha="right", va="bottom")
axb.set_yscale("log")
axb.set_ylabel("2 x cells per layer\nx 8 B (KB)")
axb.set_title("(b) Reuse distance of vertical neighbours in memory")
log2_axis(axb, NPROCS)
save(fig, "fig3_per_iteration")

# -------------------------------------------- fig 4: time breakdown (rank 0)
comp_names = [
    "flow linear solve",
    "flow formulate",
    "transport solve",
    "initialize",
    "other",
]
shares = []
for n in NSW:
    parts = [float(sweep[n][k]) for k in ("lin1_s", "form1_s", "solve2_s", "init_s")]
    parts.append(sw[n] - sum(parts))
    shares.append([p / sw[n] for p in parts])
shares = np.array(shares)

fig, ax = plt.subplots(figsize=(7.6, 4.0))
pos = np.arange(len(NSW))
bottom = np.zeros(len(NSW))
for i, name in enumerate(comp_names):
    ax.bar(
        pos,
        shares[:, i],
        bottom=bottom,
        width=0.72,
        color=STACK[i],
        edgecolor="white",
        linewidth=1.0,
        label=name,
    )
    bottom += shares[:, i]
ax.set_xticks(pos, [str(n) for n in NSW])
ax.set_xlabel("MPI processes (8 per node)")
ax.set_ylabel("share of wall-clock time (rank 0)")
ax.yaxis.set_major_formatter(mpl.ticker.PercentFormatter(1.0, decimals=0))
ax.set_ylim(0, 1)
ax.grid(axis="x", visible=False)
ax.set_axisbelow(True)
ax.set_title("Where the time goes (December sweep, rank 0)")
ax.legend(loc="upper left", bbox_to_anchor=(1.01, 1.0))
save(fig, "fig4_breakdown")

# --------------------------------------- fig 5: validation of the correction
fig, (axa, axb) = plt.subplots(1, 2, figsize=(9.0, 3.9))
lim = [min(bud.min(), bud_pred.min()) * 0.8, max(bud.max(), bud_pred.max()) * 1.2]
axa.plot(lim, lim, color=INK2, lw=1, ls=(0, (4, 3)))
axa.scatter(
    bud_pred, bud, s=16, color=C_JULY, edgecolor="white", linewidth=0.6, zorder=3
)
# rerun: the loop is gone, so rank-0 budget time should be a * cells
rb_pred = np.array([a_fit * NCPL_TOTAL * 240 / n for n in NRR if n > 1])
rb_meas = np.array([float(rerun[n]["budget_s"]) for n in NRR if n > 1])
axa.scatter(
    rb_pred,
    rb_meas,
    s=22,
    marker="D",
    color=C_RERUN,
    edgecolor="white",
    linewidth=0.6,
    zorder=4,
    label="rerun with the fix (rank 0): a·cells",
)
axa.legend(loc="lower right", fontsize=8)
lim = [min(lim[0], rb_meas.min() * 0.8), lim[1]]
axa.plot(lim, lim, color=INK2, lw=1, ls=(0, (4, 3)))
axa.set_xscale("log")
axa.set_yscale("log")
axa.set_xlim(lim)
axa.set_ylim(lim)
axa.set_xlabel("model: a·cells + c·cells·edges (s)")
axa.set_ylabel("measured budget time per rank (s)")
axa.set_title("(a) Budget time per rank")
axa.text(
    0.04,
    0.96,
    f"c = {c_fit * 1e9:.2f} ns per cell x edge\n"
    f"$R^2$ = {r2_budget:.4f}, n = {len(bud)}",
    transform=axa.transAxes,
    va="top",
    fontsize=8,
    color=INK,
)

lim = [0, max(wait_pred.max(), wait_meas.max()) * 1.05]
axb.plot(lim, lim, color=INK2, lw=1, ls=(0, (4, 3)))
axb.scatter(
    wait_pred, wait_meas, s=16, color=C_JULY, edgecolor="white", linewidth=0.6, zorder=3
)
axb.set_xlim(lim)
axb.set_ylim(lim)
axb.set_xlabel("predicted wait: slowest rank's loop - own loop (s)")
axb.set_ylabel("measured MPI wait after budgets (s)")
axb.set_title("(b) Independent check: MPI wait per rank")
axb.text(
    0.04,
    0.96,
    f"fit: wait = {wslope:.2f} x predicted + {wicpt:.0f} s\nr = {wcorr:.3f}",
    transform=axb.transAxes,
    va="top",
    fontsize=8,
    color=INK,
)
save(fig, "fig5_correction_validation")

# --------------------------------------------------- fig 6: memory per rank
mem = defaultdict(list)
for r in memory:
    mem[int(r["nproc"])].append(float(r["mem_gb"]))
fig, (axa, axb) = plt.subplots(1, 2, figsize=(10.0, 4.0))
shade_single_node(axa, y=0.97, va="top")
mx_ = np.array([max(mem[n]) for n in NPROCS])
mn_ = np.array([min(mem[n]) for n in NPROCS])
md_ = np.array([st.mean(mem[n]) for n in NPROCS])
axa.vlines(x, mn_, mx_, color=C_JULY, lw=4, alpha=0.35)
axa.plot(x, md_, color=C_JULY, marker="o", label="mean per rank (bar: min-max)")
axa.plot(
    x,
    [sum(mem[1]) / n for n in NPROCS],
    color=INK2,
    lw=1,
    ls=(0, (4, 3)),
    label="1p total / N",
)
axa.axhline(NUMA_DOMAIN_GB, color=INK2, lw=1.2)
axa.text(
    1500, NUMA_DOMAIN_GB * 1.12, "NUMA domain: 32 GB", color=INK, fontsize=8, ha="right"
)
axa.set_yscale("log")
axa.set_ylabel("MODFLOW memory per rank (GB)")
axa.set_title("(a) Memory per rank vs. NUMA domain")
log2_axis(axa, NPROCS, rotate=True)
axa.legend(loc="lower left")

axb.plot(x, [sum(mem[n]) for n in NPROCS], color=C_JULY, marker="o")
axb.set_ylim(0, None)
axb.set_ylabel("MODFLOW memory, all ranks (GB)")
axb.set_title("(b) Total memory, all ranks")
log2_axis(axb, NPROCS, rotate=True)
save(fig, "fig6_memory")

# ------------------------------- fig 7: rerun with the fix vs. the correction
comp = (
    ("lin1_s", "flow linear solve", STACK[0], "o"),
    ("form1_s", "flow formulate", STACK[1], "s"),
    ("solve2_s", "transport solve", STACK[2], "^"),
    ("init_s", "initialize", STACK[3], "v"),
)
fig, (axa, axb) = plt.subplots(1, 2, figsize=(10.0, 3.9))
for ax_ in (axa, axb):
    shade_single_node(ax_, label=ax_ is axa, y=0.97, va="top")
    ax_.axhline(1.0, color=INK2, lw=1, ls=(0, (4, 3)))
axa.axhspan(0.97, 1.03, color=C_JULY, alpha=0.12, lw=0)
axa.plot(xr, [rr_ratio[n] for n in NRR], color=C_RERUN, marker="D", ms=5)
for n in NRR:
    if n >= 64:
        axa.annotate(
            f"{100 * (rr_ratio[n] - 1):+.0f}%",
            (n, rr_ratio[n]),
            textcoords="offset points",
            xytext=(-4, 7),
            ha="right",
            fontsize=8,
            color=INK,
        )
axa.set_ylim(0.8, 2.6)
axa.set_ylabel("rerun / corrected July")
axa.set_title("(a) Rerun wall time vs. the correction (band: ±3%)")
log2_axis(axa, NRR, rotate=True)
for key, lab, col, mk in comp:
    ratio = [float(rerun[n][key]) / mean(n, key) for n in NRR]
    axb.plot(xr, ratio, color=col, marker=mk, lw=1.6, label=lab)
axb.set_yscale("log", base=2)
axb.yaxis.set_major_formatter(mpl.ticker.FuncFormatter(lambda v, _: f"{v:g}x"))
axb.set_ylabel("rerun / mean of July")
axb.set_title("(b) Per component (rank 0)")
log2_axis(axb, NRR, rotate=True)
axb.legend(loc="upper left", fontsize=8, bbox_to_anchor=(0.16, 1.0))
save(fig, "fig7_rerun")

print(
    f"edge-loop fit: a = {a_fit * 1e6:.2f} us/cell (20 steps), "
    f"c = {c_fit * 1e9:.3f} ns/(cell x edge), R2 = {r2_budget:.5f}"
)
print(
    f"memory fit: {m_cell * 1e6:.2f} KB/cell, {m_edge * 1e6:.1f} KB/edge, "
    f"const {m_const:.2f} GB, R2 = {r2_mem:.3f}"
)
print(f"wait check: slope {wslope:.3f}, intercept {wicpt:.1f} s, r = {wcorr:.4f}")
for n in NPROCS:
    print(
        f"{n:5d}  July {run_mean[n]:9.1f}  loop {loop[n]:7.1f}"
        f"  corr {corr_mean[n]:9.1f}"
        + (f"  rerun {100 * (rr_ratio[n] - 1):+6.1f}%" if n in rr else "")
        + (f"  sweep {sw[n]:9.1f}  E1 {eff1_s[n]:.2f}" if n in sw else "")
        + (f"  Enode {effn_s[n]:.2f}" if n in effn_s else "")
        + (f"  vs corr {100 * (sw[n] / corr_mean[n] - 1):+.1f}%" if n in sw else "")
        + (f"  Eit {eff_it_s[n]:.2f}/{eff_it[n]:.2f}" if n in sw else "")
    )
