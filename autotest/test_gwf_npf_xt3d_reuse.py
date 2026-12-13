"""
Test that XT3D recomputes the coefficients of a connection when its inputs
change.

XT3D reuses the coefficients of a connection from the previous call to
formulate when the conductivity, the angles, the saturation and the active
state of the cells it depends on have not changed.  The test changes each of
these during a simulation.  In all cases TVK changes the conductivity of a
block of cells in period 2.  Only the western part of the top layer is
convertible, so that cells whose saturation or active state changes have
neighbors whose inputs do not change.  In the "pic" and "nwt" cases, pumping
in period 3 lowers the water table below the bottom of the top layer (with
rewetting in the Picard case, so that cells dry and wet again in period 4).
In the "ang" cases ANGLE2 and ANGLE3 are given, so that the saturation of the
horizontal neighbors enters the coefficients, and the water table moves
because the recharge doubles in period 3.  These cases use this milder
stress because with ANGLE2 given, the outer iterations of some variants of
this model end in an oscillation between two heads (also without the reuse
of coefficients).

Periods 1 (base) and 2 (TVK) are steady state, periods 3 and 4 are
transient.  Each time step is checked against a reference
simulation of that time step alone, with the same inputs (the TVK values
written directly in NPF) and the heads of the previous time step as starting
heads.  The reference run computes all coefficients from scratch in its first
outer iteration, so it must converge to the same heads.  In the Picard case
with pumping, only the time steps before the first rewetting are checked:
once cells wet again, the heads depend on the history of the run (also
without the reuse of coefficients), so a single-step reference does not give
the same heads.  The drying steps change the active state of cells as well.
The budget must close in every time step, which checks the flows computed
from the reused coefficients.
"""

from pathlib import Path

import flopy
import numpy as np
import pytest
from framework import TestFramework

cases = ["xt3dreuse_pic", "xt3dreuse_nwt", "xt3dreuse_picang", "xt3dreuse_nwtang"]

nlay, nrow, ncol = 3, 12, 12
delr = delc = 100.0
top = 50.0
botm = [30.0, 15.0, 0.0]
k11, k22, k33 = 10.0, 1.0, 1.0
angle1, angle2, angle3 = 30.0, 10.0, 5.0
h_west, h_east = 45.0, 40.0
recharge = 2.0e-4
hdry = -1.0e30

# TVK: higher conductivity in a block of cells from period 2 on
tvk_block = [(k, i, j) for k in range(nlay) for i in range(3, 9) for j in range(3, 9)]
tvk_k11, tvk_k22, tvk_k33 = 50.0, 5.0, 2.0

# "ang" cases: recharge multiplier in each period
rch_mult_ang = [1.0, 1.0, 2.0, 1.0]

# pumping in period 3 only, except in the "ang" cases; it dries part of the
# top layer
wells = [(2, 5, 6), (2, 6, 5)]
q_well = -12000.0
sy = 0.02

# stress periods: (period length, number of time steps, steady state)
periods = [(1.0, 1, True), (1.0, 1, True), (20.0, 4, False), (50.0, 4, False)]
dvclose = 1e-9


def icelltype(angles):
    """Convertible cells only in the western part of the top layer, so that
    cells whose saturation or active state changes have neighbors whose
    inputs do not change.  The pumping cases need the convertible cells
    around the wells; the "ang" cases converge reliably with a narrower
    convertible part."""
    ict = np.zeros((nlay, nrow, ncol), dtype=int)
    ict[0, :, : 4 if angles else 8] = 1
    return ict


def conductivity(kper):
    """K11, K22 and K33 arrays in stress period kper (zero based)."""
    k = [np.full((nlay, nrow, ncol), v) for v in (k11, k22, k33)]
    if kper >= 1:
        for cell in tvk_block:
            for arr, v in zip(k, (tvk_k11, tvk_k22, tvk_k33)):
                arr[cell] = v
    return k


def build_sim(ws, name, exe, newton, angles, kpers, tdis, strt=top):
    """Simulation of the stress periods kpers (zero based) with the time
    discretization tdis.  More than one period means TVK is used; a single
    period gets the conductivity of that period directly in NPF."""
    sim = flopy.mf6.MFSimulation(sim_name=name, sim_ws=ws, exe_name=exe)
    flopy.mf6.ModflowTdis(
        sim,
        nper=len(kpers),
        perioddata=[(perlen, nstp, 1.0) for perlen, nstp, _ in tdis],
    )
    flopy.mf6.ModflowIms(
        sim,
        print_option="SUMMARY",
        outer_maximum=200,
        outer_dvclose=dvclose,
        under_relaxation="DBD" if newton else "NONE",
        inner_maximum=300,
        inner_dvclose=dvclose / 10.0,
        rcloserecord=[1e-6, "STRICT"],
        linear_acceleration="BICGSTAB",
    )
    gwf = flopy.mf6.ModflowGwf(
        sim, modelname=name, newtonoptions="NEWTON" if newton else None
    )
    flopy.mf6.ModflowGwfdis(
        gwf,
        nlay=nlay,
        nrow=nrow,
        ncol=ncol,
        delr=delr,
        delc=delc,
        top=top,
        botm=botm,
        nogrb=True,
    )
    flopy.mf6.ModflowGwfic(gwf, strt=strt)
    multi = len(kpers) > 1
    kk = conductivity(0 if multi else kpers[0])
    npf_kwargs = {}
    if not newton:
        npf_kwargs = {
            "rewet_record": [("WETFCT", 1.0, "IWETIT", 1, "IHDWET", 0)],
            "wetdry": -0.01,
        }
    npf = flopy.mf6.ModflowGwfnpf(
        gwf,
        icelltype=icelltype(angles),
        k=kk[0],
        k22=kk[1],
        k33=kk[2],
        angle1=angle1,
        angle2=angle2 if angles else None,
        angle3=angle3 if angles else None,
        xt3doptions=True,
        **npf_kwargs,
    )
    if multi:
        spd = []
        for cell in tvk_block:
            spd += [
                [cell, "K", tvk_k11],
                [cell, "K22", tvk_k22],
                [cell, "K33", tvk_k33],
            ]
        flopy.mf6.ModflowUtltvk(npf, perioddata={kpers.index(1): spd})
    flopy.mf6.ModflowGwfsto(
        gwf,
        iconvert=1,
        ss=1e-5,
        sy=sy,
        steady_state={i: True for i, t in enumerate(tdis) if t[2]},
        transient={i: True for i, t in enumerate(tdis) if not t[2]},
    )
    chd = [[(k, i, 0), h_west] for k in range(nlay) for i in range(nrow)]
    chd += [[(k, i, ncol - 1), h_east] for k in range(nlay) for i in range(nrow)]
    flopy.mf6.ModflowGwfchd(gwf, stress_period_data=chd)
    rch_mult = rch_mult_ang if angles else [1.0] * len(periods)
    flopy.mf6.ModflowGwfrcha(
        gwf, recharge={i: recharge * rch_mult[kper] for i, kper in enumerate(kpers)}
    )
    qw = 0.0 if angles else q_well
    flopy.mf6.ModflowGwfwel(
        gwf,
        stress_period_data={
            i: [[cell, qw if kper == 2 else 0.0] for cell in wells]
            for i, kper in enumerate(kpers)
        },
    )
    flopy.mf6.ModflowGwfoc(
        gwf,
        head_filerecord=f"{name}.hds",
        saverecord=[("HEAD", "ALL")],
        printrecord=[("BUDGET", "ALL")],
    )
    return sim


def build_models(idx, test):
    newton = "nwt" in cases[idx]
    sim = build_sim(
        test.workspace,
        cases[idx],
        "mf6",
        newton,
        "ang" in cases[idx],
        kpers=list(range(len(periods))),
        tdis=periods,
    )
    return sim, None


def check_output(idx, test):
    name = cases[idx]
    newton = "nwt" in name
    angles = "ang" in name
    ws = Path(test.workspace)
    nstep = sum(nstp for _, nstp, _ in periods)

    lst = (ws / f"{name}.lst").read_text()
    disc = [
        abs(float(line.split()[-1]))
        for line in lst.splitlines()
        if "PERCENT DISCREPANCY" in line
    ]
    assert len(disc) == nstep, "budget not found for every time step"
    assert max(disc) < 1e-3, f"budget discrepancy {disc}"

    hds = flopy.utils.HeadFile(ws / f"{name}.hds")
    kstpkper = hds.get_kstpkper()
    assert len(kstpkper) == nstep
    heads = [hds.get_data(kstpkper=kk) for kk in kstpkper]

    # period 3 must raise the water table ("ang" cases), or make cells of the
    # top layer dry (Picard) or lower the water table below its bottom
    # (Newton), which must recover in period 4
    in_per = [kper for _, kper in kstpkper]
    h3 = heads[in_per.index(3) - 1][0]
    h4 = heads[-1][0]
    if angles:
        h2 = heads[in_per.index(2) - 1][0]
        assert (h3 - h2).max() > 0.05, "the water table does not rise in period 3"
    elif newton:
        assert np.any(h3 < botm[0]), "pumping does not lower the water table enough"
        assert not np.any(h4 < botm[0]), "the water table does not recover"
    else:
        assert np.any(h3 == hdry), "pumping does not dry any cells"
        assert not np.any(h4 == hdry), "cells do not wet again"

    for istep, (kstp, kper) in enumerate(kstpkper):
        perlen, nstp, steady = periods[kper]
        if istep > 0 and np.any((heads[istep - 1] == hdry) & (heads[istep] != hdry)):
            print(f"time step {istep + 1}: cells wet again, stop checking")
            break
        ref_name = f"ref{istep + 1}"
        ws_ref = ws / ref_name
        strt = top if istep == 0 else heads[istep - 1]
        sim = build_sim(
            ws_ref,
            ref_name,
            test.targets["mf6"],
            newton,
            angles,
            kpers=[kper],
            tdis=[(perlen / nstp, 1, steady)],
            strt=strt,
        )
        sim.write_simulation(silent=True)
        success, _ = sim.run_simulation(silent=True)
        assert success, f"reference run of time step {istep + 1} failed"
        href = flopy.utils.HeadFile(ws_ref / f"{ref_name}.hds").get_data()
        h = heads[istep]
        assert np.array_equal(h == hdry, href == hdry), (
            f"time step {istep + 1}: dry cells differ from the reference"
        )
        wet = h != hdry
        dmax = np.abs(h[wet] - href[wet]).max()
        print(f"time step {istep + 1}: max |h - href| = {dmax:.3e}")
        assert dmax < 1e-6, (
            f"time step {istep + 1}: heads differ from the reference by {dmax}"
        )


@pytest.mark.parametrize("idx, name", enumerate(cases))
def test_mf6model(idx, name, function_tmpdir, targets):
    test = TestFramework(
        name=name,
        workspace=function_tmpdir,
        targets=targets,
        build=lambda t: build_models(idx, t),
        check=lambda t: check_output(idx, t),
    )
    test.run()
