"""
Test the specific discharge on nearly regular DISV grids.

Each simulation has two independent models of the same aquifer with
recharge: one on a DIS grid and one on a DISV grid whose vertices are moved
by a tiny amount (delta times the cell size), so that the faces are rotated
slightly.  The specific discharge of the two models must agree to within a
small multiple of delta.

The interpolation of the horizontal specific discharge from the face flows
weights each face by how well its normal points in x or y.  Without a guard
against faces that point almost perpendicular to a direction, it can blow
up the estimate in that direction by one over the rotation of the faces.

- "row": one row of cells, all vertices moved at random, so each cell has
  only an east and a west face, both rotated slightly.  No face points in y.
- "rowalt": one row of cells, where only the top vertex of every other face
  is moved in x, so each cell has one face that is exactly x-oriented and
  one that is rotated, and the two are not parallel.
- "grid": a small grid with all vertices moved at random.  The cells along
  the north and south edges have only one face in y.
"""

import flopy
import numpy as np
import pytest
from framework import TestFramework

cases = ["spdisv_row", "spdisv_rowalt", "spdisv_grid"]
shape = {"spdisv_row": (1, 10), "spdisv_rowalt": (1, 10), "spdisv_grid": (6, 6)}
delta = 1.0e-6
delr = 100.0
top, bot = 10.0, 0.0
h_west, h_east = 5.0, 4.0
recharge = 1.0e-3


def vertices(nrow, ncol, mode):
    """Vertices of the DISV grid, perturbed according to mode."""
    xv, yv = np.meshgrid(
        np.arange(ncol + 1) * delr, (nrow - np.arange(nrow + 1)) * delr
    )
    if mode == "alternate":
        # rotate every other face by moving its top vertex in x
        xv[0, 1::2] += delta * delr
    else:
        rng = np.random.default_rng(1)
        xv = xv + delta * delr * rng.uniform(-1.0, 1.0, xv.shape)
        yv = yv + delta * delr * rng.uniform(-1.0, 1.0, yv.shape)
    return xv, yv


def add_model(sim, name, nrow, ncol, mode):
    gwf = flopy.mf6.ModflowGwf(sim, modelname=name)
    if mode is None:
        flopy.mf6.ModflowGwfdis(
            gwf,
            nlay=1,
            nrow=nrow,
            ncol=ncol,
            delr=delr,
            delc=delr,
            top=top,
            botm=bot,
            nogrb=True,
        )

        def cid(r, c):
            return (0, r, c)
    else:
        xv, yv = vertices(nrow, ncol, mode)

        def vid(i, j):
            return i * (ncol + 1) + j

        verts = [
            [vid(i, j), xv[i, j], yv[i, j]]
            for i in range(nrow + 1)
            for j in range(ncol + 1)
        ]
        cell2d = []
        for r in range(nrow):
            for c in range(ncol):
                iv = [vid(r, c), vid(r, c + 1), vid(r + 1, c + 1), vid(r + 1, c)]
                xc = np.mean([verts[k][1] for k in iv])
                yc = np.mean([verts[k][2] for k in iv])
                cell2d.append([r * ncol + c, xc, yc, 4, *iv])
        flopy.mf6.ModflowGwfdisv(
            gwf,
            nlay=1,
            ncpl=nrow * ncol,
            nvert=len(verts),
            top=top,
            botm=bot,
            vertices=verts,
            cell2d=cell2d,
            nogrb=True,
        )

        def cid(r, c):
            return (0, r * ncol + c)

    flopy.mf6.ModflowGwfic(gwf, strt=h_west)
    flopy.mf6.ModflowGwfnpf(gwf, k=10.0, save_flows=True, save_specific_discharge=True)
    chd = [[cid(r, 0), h_west] for r in range(nrow)]
    chd += [[cid(r, ncol - 1), h_east] for r in range(nrow)]
    flopy.mf6.ModflowGwfchd(gwf, stress_period_data=chd)
    flopy.mf6.ModflowGwfrcha(gwf, recharge=recharge)
    flopy.mf6.ModflowGwfoc(
        gwf, budget_filerecord=f"{name}.cbc", saverecord=[("BUDGET", "ALL")]
    )


def build_models(idx, test):
    name = cases[idx]
    nrow, ncol = shape[name]
    mode = "alternate" if "alt" in name else "random"
    sim = flopy.mf6.MFSimulation(sim_name=name, sim_ws=test.workspace, exe_name="mf6")
    flopy.mf6.ModflowTdis(sim)
    flopy.mf6.ModflowIms(
        sim,
        outer_dvclose=1e-10,
        inner_dvclose=1e-11,
        rcloserecord=[1e-6, "STRICT"],
        inner_maximum=500,
    )
    add_model(sim, "dis", nrow, ncol, None)
    add_model(sim, "disv", nrow, ncol, mode)
    return sim, None


def spdis(ws, name):
    cbc = flopy.utils.CellBudgetFile(ws / f"{name}.cbc", precision="double")
    sp = cbc.get_data(text="DATA-SPDIS")[0]
    return np.array(sp["qx"]), np.array(sp["qy"])


def check_output(idx, test):
    qx0, qy0 = spdis(test.workspace, "dis")
    qx, qy = spdis(test.workspace, "disv")
    scale = np.abs(qx0).max()
    ex = np.abs(qx - qx0).max() / scale
    ey = np.abs(qy - qy0).max() / scale
    print(f"relative difference from DIS: qx {ex:.2e}, qy {ey:.2e}")
    tol = 100.0 * delta
    assert ex < tol, f"qx differs from DIS by {ex:.2e} of max |qx|"
    assert ey < tol, f"qy differs from DIS by {ey:.2e} of max |qx|"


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
