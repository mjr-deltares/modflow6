"""
Test that XT3D Picard iterations converge with ANGLE2 and ANGLE3 in
convertible cells.

With ANGLE2 given, the centres of convertible cells sit halfway up their
saturated thickness, so the connections between horizontal neighbours point
up or down by a tiny amount that changes sign with the curvature of the water
table.  XT3D estimates the vertical gradient at a face from the neighbouring
connections, weighted by how well they point in the vertical direction.

Case "xt3dwts_pic": a top-layer cell has only one vertical neighbour, and
without a guard the weighting gives the nearly horizontal connections a
weight of order one in the estimate of the vertical gradient.  The
coefficients then jump when the curvature changes sign, and in this model
the outer iterations of one time step end in an oscillation between two
heads that never meets the closure criterion.  The model has a uniform
anisotropic aquifer with a block of higher conductivity (TVK from period 2
on), a convertible western part of the top layer, and recharge that doubles
in period 3.

Case "xt3dwts_1lay": a cross-section with a single convertible layer, so no
cell has a vertical neighbour and the vertical gradient rests entirely on
the nearly horizontal connections.  Without a guard their weights grow like
one over their alignment.  Recharge on the western half only makes the
curvature of the water table change sign, and the outer iterations do not
converge.

The simulations must converge in every time step, and the budget must close.
"""

from pathlib import Path

import flopy
import numpy as np
import pytest
from framework import TestFramework

cases = ["xt3dwts_pic", "xt3dwts_1lay"]
dvclose = 1e-9

# case xt3dwts_pic
nlay, nrow, ncol = 3, 12, 12
delr = delc = 100.0
top = 50.0
botm = [30.0, 15.0, 0.0]
k11, k22, k33 = 10.0, 1.0, 1.0
angle1, angle2, angle3 = 30.0, 10.0, 5.0
h_west, h_east = 45.0, 40.0
recharge = 2.0e-4
rch_mult = [1.0, 1.0, 2.0, 1.0]
tvk_block = [(k, i, j) for k in range(nlay) for i in range(3, 9) for j in range(3, 9)]
tvk_k11, tvk_k22, tvk_k33 = 50.0, 5.0, 2.0
# (period length, number of time steps, steady state)
periods = [(1.0, 1, True), (1.0, 1, True), (20.0, 4, False), (50.0, 4, False)]

# case xt3dwts_1lay: one row, one layer, K11 axis tilted in the x-z plane
xs_length = 1000.0
xs_ncol = 20
xs_angle2 = 20.0
xs_recharge = 4.0e-4


def add_ims(sim):
    flopy.mf6.ModflowIms(
        sim,
        print_option="SUMMARY",
        outer_maximum=200,
        outer_dvclose=dvclose,
        inner_maximum=300,
        inner_dvclose=dvclose / 10.0,
        rcloserecord=[1e-6, "STRICT"],
        linear_acceleration="BICGSTAB",
    )


def build_reproducer(sim, name):
    flopy.mf6.ModflowTdis(
        sim,
        nper=len(periods),
        perioddata=[(perlen, nstp, 1.0) for perlen, nstp, _ in periods],
    )
    add_ims(sim)
    gwf = flopy.mf6.ModflowGwf(sim, modelname=name)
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
    flopy.mf6.ModflowGwfic(gwf, strt=top)
    icelltype = np.zeros((nlay, nrow, ncol), dtype=int)
    icelltype[0, :, :8] = 1
    npf = flopy.mf6.ModflowGwfnpf(
        gwf,
        icelltype=icelltype,
        k=k11,
        k22=k22,
        k33=k33,
        angle1=angle1,
        angle2=angle2,
        angle3=angle3,
        xt3doptions=True,
        rewet_record=[("WETFCT", 1.0, "IWETIT", 1, "IHDWET", 0)],
        wetdry=-0.01,
    )
    spd = []
    for cell in tvk_block:
        spd += [[cell, "K", tvk_k11], [cell, "K22", tvk_k22], [cell, "K33", tvk_k33]]
    flopy.mf6.ModflowUtltvk(npf, perioddata={1: spd})
    flopy.mf6.ModflowGwfsto(
        gwf,
        iconvert=1,
        ss=1e-5,
        sy=0.02,
        steady_state={i: True for i, p in enumerate(periods) if p[2]},
        transient={i: True for i, p in enumerate(periods) if not p[2]},
    )
    chd = [[(k, i, 0), h_west] for k in range(nlay) for i in range(nrow)]
    chd += [[(k, i, ncol - 1), h_east] for k in range(nlay) for i in range(nrow)]
    flopy.mf6.ModflowGwfchd(gwf, stress_period_data=chd)
    flopy.mf6.ModflowGwfrcha(
        gwf, recharge={i: recharge * m for i, m in enumerate(rch_mult)}
    )
    flopy.mf6.ModflowGwfoc(gwf, printrecord=[("BUDGET", "ALL")])


def build_cross_section(sim, name):
    flopy.mf6.ModflowTdis(sim)
    add_ims(sim)
    gwf = flopy.mf6.ModflowGwf(sim, modelname=name)
    dx = xs_length / xs_ncol
    flopy.mf6.ModflowGwfdis(
        gwf,
        nlay=1,
        nrow=1,
        ncol=xs_ncol,
        delr=dx,
        delc=10.0,
        top=top,
        botm=0.0,
        nogrb=True,
    )
    flopy.mf6.ModflowGwfic(gwf, strt=h_west)
    flopy.mf6.ModflowGwfnpf(
        gwf,
        icelltype=1,
        k=k11,
        k22=k22,
        k33=k33,
        angle1=0.0,
        angle2=xs_angle2,
        angle3=0.0,
        xt3doptions=True,
    )
    chd = [[(0, 0, 0), h_west], [(0, 0, xs_ncol - 1), h_east]]
    flopy.mf6.ModflowGwfchd(gwf, stress_period_data=chd)
    xc = (np.arange(xs_ncol) + 0.5) * dx
    rch = np.where(xc < xs_length / 2, xs_recharge, 0.0).reshape(1, xs_ncol)
    flopy.mf6.ModflowGwfrcha(gwf, recharge=rch)
    flopy.mf6.ModflowGwfoc(gwf, printrecord=[("BUDGET", "ALL")])


def build_models(idx, test):
    name = cases[idx]
    sim = flopy.mf6.MFSimulation(sim_name=name, sim_ws=test.workspace, exe_name="mf6")
    if name == "xt3dwts_pic":
        build_reproducer(sim, name)
    else:
        build_cross_section(sim, name)
    return sim, None


def check_output(idx, test):
    name = cases[idx]
    lst = (Path(test.workspace) / f"{name}.lst").read_text()
    assert "FAILED TO MEET SOLVER CONVERGENCE" not in lst, (
        "a time step did not converge"
    )
    disc = [
        abs(float(line.split()[-1]))
        for line in lst.splitlines()
        if "PERCENT DISCREPANCY" in line
    ]
    nstep = sum(nstp for _, nstp, _ in periods) if name == "xt3dwts_pic" else 1
    assert len(disc) == nstep, "budget not found for every time step"
    assert max(disc) < 1e-3, f"budget discrepancy {disc}"


@pytest.mark.parametrize("idx, name", enumerate(cases))
def test_mf6model(idx, name, function_tmpdir, targets):
    test = TestFramework(
        name=name,
        workspace=function_tmpdir,
        targets=targets,
        build=lambda t: build_models(idx, t),
        check=lambda t: check_output(idx, t),
        compare=None,
    )
    test.run()
