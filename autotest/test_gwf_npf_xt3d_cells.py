"""
Test XT3D for part of the cells of a model with the IXT3DCELL array of the
NPF package.  A connection uses XT3D if at least one of its two cells is
flagged and the standard conductance formulation otherwise.

Case "refine": a DISV grid with a refined patch in the middle, a uniform
hydraulic conductivity and heads fixed on two sides, so the exact solution is
linear in x.  The standard formulation is exact for this problem except for
the connections between coarse and fine cells.  With XT3D for the coarse
cells along the patch only, the heads must be exact.

Cases "iso": on a rectangular grid with isotropic conductivity, XT3D and the
standard formulation are the same, so any combination must reproduce the
heads of a model without XT3D.  The flags follow an irregular pattern and
there are flow barriers on connections of both kinds.

Case "exg": the same for confined cells, and also for two models connected by
an exchange that uses XT3D.  Barriers are on connections next to the exchange
that do not use XT3D; these must be calculated by the model itself and not by
the interface model, which has no barriers.

Cases "aniso": with an anisotropic conductivity tensor that is not aligned
with the grid, the formulations give different heads.  Two models with XT3D
in the cells along the exchange must reproduce the heads of a single model
with XT3D in the same cells.  ANGLE2 and ANGLE3 are zero but are specified,
because the interface model always uses them.

The "iso" and "aniso" cases have a water table and are run with Picard
iterations, with the XT3D terms on the right-hand side, and with Newton.
"""

import flopy
import numpy as np
import pytest
from flopy.utils.cvfdutil import get_disv_gridprops, gridlist_to_verts
from framework import TestFramework

cases = [
    "xt3dcell_refine",
    "xt3dcell_iso_pic",
    "xt3dcell_iso_rhs",
    "xt3dcell_iso_nwt",
    "xt3dcell_exg",
    "xt3dcell_aniso_pic",
    "xt3dcell_aniso_rhs",
    "xt3dcell_aniso_nwt",
]

# case refine
h_west, h_east = 2.0, 1.0
ncoarse = 7
patch = slice(2, 5)

# cases iso, exg and aniso
nlay, nrow, ncol = 2, 7, 12
ncol_left = 6
delr = delc = 100.0
top = 20.0
botm = [10.0, 0.0]
barriers = [
    # layer, row, column of the first cell; layer, row, column of the second
    ((0, 1, 2), (0, 1, 3)),
    ((0, 2, 2), (0, 2, 3)),
    ((0, 3, 2), (0, 3, 3)),
    ((1, 3, 2), (1, 3, 3)),
    ((0, 3, 4), (0, 3, 5)),  # next to the exchange
    ((0, 4, 4), (0, 4, 5)),  # next to the exchange
    ((0, 3, 8), (0, 4, 8)),
    ((0, 3, 9), (0, 4, 9)),
]


def has_exchange(name):
    return "aniso" in name or name.endswith("exg")


def add_ims(sim, names, filename):
    ims = flopy.mf6.ModflowIms(
        sim,
        linear_acceleration="BICGSTAB",
        outer_maximum=300,
        outer_dvclose=1e-10,
        inner_maximum=200,
        inner_dvclose=1e-11,
        rcloserecord=[1e-8, "STRICT"],
        filename=filename,
    )
    sim.register_ims_package(ims, names)


def add_oc(gwf):
    flopy.mf6.ModflowGwfoc(
        gwf,
        head_filerecord=f"{gwf.name}.hds",
        saverecord=[("HEAD", "LAST")],
        printrecord=[("BUDGET", "LAST")],
    )


def refined_grid():
    idomain = np.ones((1, ncoarse, ncoarse), dtype=int)
    idomain[0, patch, patch] = 0
    coarse = flopy.discretization.StructuredGrid(
        delr=np.full(ncoarse, 3.0),
        delc=np.full(ncoarse, 3.0),
        top=np.ones((ncoarse, ncoarse)),
        botm=np.zeros((1, ncoarse, ncoarse)),
        idomain=idomain,
    )
    nfine = 3 * (patch.stop - patch.start)
    offset = 3.0 * patch.start
    fine = flopy.discretization.StructuredGrid(
        delr=np.ones(nfine),
        delc=np.ones(nfine),
        top=np.ones((nfine, nfine)),
        botm=np.zeros((1, nfine, nfine)),
        idomain=np.ones((1, nfine, nfine), dtype=int),
        xoff=offset,
        yoff=offset,
    )
    return get_disv_gridprops(*gridlist_to_verts([coarse, fine]))


def refined_centers(gridprops):
    cell2d = gridprops["cell2d"]
    return np.array([c[1] for c in cell2d]), np.array([c[2] for c in cell2d])


def build_refine(sim):
    gridprops = refined_grid()
    xc, yc = refined_centers(gridprops)
    ncpl = gridprops["ncpl"]
    length = 3.0 * ncoarse

    # coarse cells that share an edge with the patch
    lo, hi = 3.0 * patch.start, 3.0 * patch.stop
    in_x = (xc > lo) & (xc < hi)
    in_y = (yc > lo) & (yc < hi)
    near_x = (np.abs(xc - (lo - 1.5)) < 0.1) | (np.abs(xc - (hi + 1.5)) < 0.1)
    near_y = (np.abs(yc - (lo - 1.5)) < 0.1) | (np.abs(yc - (hi + 1.5)) < 0.1)
    flag = ((in_x & near_y) | (in_y & near_x)).astype(int)
    assert flag.sum() == 4 * (patch.stop - patch.start)

    chd = [
        ((0, i), h_west + (h_east - h_west) * xc[i] / length)
        for i in range(ncpl)
        if xc[i] < 3.0 or xc[i] > length - 3.0
    ]
    for name, kwargs in (
        ("std", {}),
        ("part", {"xt3doptions": "XT3D", "ixt3dcell": [flag]}),
    ):
        gwf = flopy.mf6.ModflowGwf(sim, modelname=name)
        flopy.mf6.ModflowGwfdisv(gwf, nlay=1, top=1.0, botm=0.0, **gridprops)
        flopy.mf6.ModflowGwfic(gwf, strt=h_west)
        flopy.mf6.ModflowGwfnpf(gwf, icelltype=0, k=1.0, **kwargs)
        flopy.mf6.ModflowGwfchd(gwf, stress_period_data=chd)
        add_oc(gwf)
    add_ims(sim, ["std", "part"], "refine.ims")


def xt3d_flags(name):
    flag = np.zeros((nlay, nrow, ncol), dtype=int)
    if "aniso" in name:
        # both sides of the exchange, and a part away from it
        flag[:, :, ncol_left - 2 : ncol_left + 2] = 1
        flag[1, 2:5, 9:] = 1
    else:
        # the cells along the exchange are not flagged in the left model
        flag[0, 2, 2] = 1
        flag[:, 3, 1] = 1
        flag[1, 3, 3] = 2
        flag[0, 4:, 8:10] = -1
        flag[:, 1, ncol_left] = 1
    return flag


def add_gwf(sim, name, cols, case, xt3doptions=None, flag=None):
    """Add a model with the given range of columns of the full problem."""
    col0, col1 = cols
    aniso = "aniso" in case
    newton = case.endswith("nwt")
    gwf = flopy.mf6.ModflowGwf(
        sim, modelname=name, newtonoptions="NEWTON" if newton else None
    )
    flopy.mf6.ModflowGwfdis(
        gwf,
        nlay=nlay,
        nrow=nrow,
        ncol=col1 - col0,
        delr=delr,
        delc=delc,
        top=top,
        botm=botm,
        xorigin=col0 * delr,
    )
    flopy.mf6.ModflowGwfic(gwf, strt=18.0)
    kwargs = {"k": 5.0, "k33": 0.5}
    if aniso:
        kwargs = {"k": 10.0, "k22": 1.0, "k33": 0.5}
        kwargs.update({"angle1": 30.0, "angle2": 0.0, "angle3": 0.0})
    if xt3doptions is not None:
        kwargs["xt3doptions"] = xt3doptions
        kwargs["ixt3dcell"] = flag[:, :, col0:col1]
    icelltype = 0 if case.endswith("exg") else 1
    flopy.mf6.ModflowGwfnpf(gwf, icelltype=icelltype, **kwargs)

    chd = []
    for i in range(nrow):
        for j, head in ((0, 18.0), (ncol - 1, 13.0)):
            if col0 <= j < col1:
                chd.append(((1, i, j - col0), head))
    flopy.mf6.ModflowGwfchd(gwf, stress_period_data=chd)
    flopy.mf6.ModflowGwfrcha(gwf, recharge=2e-4)
    if col0 <= 7 < col1:
        flopy.mf6.ModflowGwfwel(gwf, stress_period_data=[((1, 4, 7 - col0), -60.0)])
    hfb = []
    for (k1, i1, j1), (k2, i2, j2) in barriers:
        if aniso and j2 in (ncol_left - 1, ncol_left):
            continue
        if col0 <= j1 < col1 and col0 <= j2 < col1:
            hfb.append([(k1, i1, j1 - col0), (k2, i2, j2 - col0), 1e-3])
    flopy.mf6.ModflowGwfhfb(gwf, maxhfb=len(hfb), stress_period_data=hfb)
    add_oc(gwf)


def build_grid(sim, name):
    option = "XT3D RHS" if name.endswith("rhs") else "XT3D"
    flag = xt3d_flags(name)

    models = ["part"]
    add_gwf(sim, "part", (0, ncol), name, option, flag)
    if "aniso" not in name:
        models.append("std")
        add_gwf(sim, "std", (0, ncol), name)
    if has_exchange(name):
        models += ["left", "right"]
        add_gwf(sim, "left", (0, ncol_left), name, option, flag)
        add_gwf(sim, "right", (ncol_left, ncol), name, option, flag)
        exgdata = [
            ((k, i, ncol_left - 1), (k, i, 0), 1, delr / 2, delr / 2, delc, 0.0, delr)
            for k in range(nlay)
            for i in range(nrow)
        ]
        flopy.mf6.ModflowGwfgwf(
            sim,
            exgtype="GWF6-GWF6",
            exgmnamea="left",
            exgmnameb="right",
            nexg=len(exgdata),
            auxiliary=["ANGLDEGX", "CDIST"],
            exchangedata=exgdata,
            xt3d=True,
            newton=name.endswith("nwt") or None,
        )
    add_ims(sim, models, "grid.ims")


def build_models(idx, test):
    name = cases[idx]
    sim = flopy.mf6.MFSimulation(sim_name=name, sim_ws=test.workspace)
    flopy.mf6.ModflowTdis(sim)
    if name.endswith("refine"):
        build_refine(sim)
    else:
        build_grid(sim, name)
    return sim, None


def get_head(test, model):
    return flopy.utils.HeadFile(test.workspace / f"{model}.hds").get_data()


def check_budget(test, models):
    for model in models:
        lst = flopy.utils.Mf6ListBudget(test.workspace / f"{model}.lst")
        error = lst.get_incremental()["PERCENT_DISCREPANCY"]
        assert np.abs(error).max() <= 0.01, f"{model}: budget error {error}"


def check_output(idx, test):
    name = cases[idx]
    if name.endswith("refine"):
        xc, _ = refined_centers(refined_grid())
        exact = h_west + (h_east - h_west) * xc / (3.0 * ncoarse)
        error_std = np.abs(get_head(test, "std").flatten() - exact).max()
        error_part = np.abs(get_head(test, "part").flatten() - exact).max()
        assert error_std > 1e-3, "the problem does not need XT3D"
        assert error_part < 1e-8, f"heads are not exact: {error_part}"
        check_budget(test, ["std", "part"])
        return

    part = get_head(test, "part")
    check_budget(test, ["part"])
    if not name.endswith("exg"):
        assert part[0].min() < top, "there is no water table"
    if "aniso" not in name:
        std = get_head(test, "std")
        np.testing.assert_allclose(part, std, rtol=0.0, atol=1e-7)
    if has_exchange(name):
        heads = [get_head(test, model) for model in ("left", "right")]
        split = np.concatenate(heads, axis=2)
        np.testing.assert_allclose(split, part, rtol=0.0, atol=1e-7)
        check_budget(test, ["left", "right"])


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


def test_option_required(function_tmpdir, targets):
    """IXT3DCELL without the XT3D option is an error."""
    sim = flopy.mf6.MFSimulation(sim_ws=function_tmpdir, exe_name=targets["mf6"])
    flopy.mf6.ModflowTdis(sim)
    flopy.mf6.ModflowIms(sim)
    gwf = flopy.mf6.ModflowGwf(sim, modelname="model")
    flopy.mf6.ModflowGwfdis(gwf, ncol=3)
    flopy.mf6.ModflowGwfic(gwf)
    flopy.mf6.ModflowGwfnpf(gwf, ixt3dcell=1)
    sim.write_simulation(silent=True)
    success, buff = sim.run_simulation(silent=True, report=True)
    assert not success
    assert "XT3D option not specified" in "".join(buff)
