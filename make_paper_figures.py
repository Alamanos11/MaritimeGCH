# -*- coding: utf-8 -*-
"""
make_paper_figures.py - Figures 1-5 of the paper from the v3 results (300 dpi PNG).
Usage: python tools/make_paper_figures.py [output_dir]   (default: figs_high_res/)
"""
import os
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch
import numpy as np
import pandas as pd

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
RES = os.path.join(ROOT, "results")
OUT = sys.argv[1] if len(sys.argv) > 1 else os.path.join(ROOT, "figs_high_res")
os.makedirs(OUT, exist_ok=True)
DPI = 300

# validated categorical palette (fixed order) and text inks
PAL = ["#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647"]
INK, INK2, GRID = "#191919", "#666666", "#e6e6e6"
CTRY = {"cyprus": PAL[0], "greece": PAL[1]}
NAME = {"cyprus": "Cyprus", "greece": "Greece"}
SHIPS = ["C", "T", "B", "G", "O"]
SHIPN = {"C": "Container", "T": "Tanker", "B": "Bulk carrier", "G": "General cargo", "O": "Other/passenger"}
FUELG = [("Fossil oil (HFO/MGO)", ["Oil", "RefPO"]), ("LNG", ["LNG"]), ("LPG", ["LPG"]), ("Biodiesel", ["Bio"]),
         ("Methanol", ["MeOH"]), ("Ammonia", ["NH3"]), ("Hydrogen", ["H2"])]

plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 9, "axes.edgecolor": "#bbbbbb",
                     "axes.labelcolor": INK, "xtick.color": INK2, "ytick.color": INK2, "axes.titleweight": "bold",
                     "axes.titlesize": 10, "axes.spines.top": False, "axes.spines.right": False,
                     "legend.frameon": False, "legend.fontsize": 8})

S = pd.read_csv(os.path.join(RES, "summary_all.csv")).set_index(["country", "scenario"])
XL = {c: pd.ExcelFile(os.path.join(RES, c, f"results_{c}_all_scenarios.xlsx")) for c in ("cyprus", "greece")}
_cache = {}


def ts(c, s):
    if (c, s) not in _cache:
        _cache[(c, s)] = pd.read_excel(XL[c], s[:31]).set_index("Year").loc[2025:]
    return _cache[(c, s)]


def grid(ax):
    ax.grid(axis="y", color=GRID, lw=0.6)
    ax.set_axisbelow(True)


def save(fig, name):
    fig.savefig(os.path.join(OUT, name), dpi=DPI, bbox_inches="tight", facecolor="white")
    plt.close(fig)
    print("saved", name)


# ------------------------------------------------------------------ Figure 1: model structure
def fig1():
    fig, ax = plt.subplots(figsize=(11, 4.6))
    ax.set_xlim(0, 100); ax.set_ylim(0, 45); ax.axis("off")

    def box(x, y, w, h, title, lines, fc, ec, tsize=10):
        ax.add_patch(FancyBboxPatch((x, y), w, h, boxstyle="round,pad=0.4,rounding_size=1.2", fc=fc, ec=ec, lw=1.2))
        ax.text(x + w / 2, y + h - 2.2, title, ha="center", va="top", fontsize=tsize, fontweight="bold", color=INK)
        ax.text(x + 1.2, y + h - (8.6 if "\n" in title else 6.0), "\n".join(lines), ha="left", va="top", fontsize=7.6, color=INK, linespacing=1.45)

    box(1, 1, 25, 43, "Inputs", [
        "Fleet (per registry)", "  vessels, mean age by type (2020)", "  lifetime, capacity, capex, opex",
        "Shipping demand: SSP1 / SSP2 / SSP5", "Technologies", "  five efficiency measures, combined,",
        "  on-board carbon capture", "Fuels: LCV, TtW CO2 / CO2e factors,", "  WtW intensities, prices (2025 EUR)",
        "Deployment ceilings", "  alternative-fuel uptake (slow,", "  moderate, fast, methanol, hydrogen)",
        "  drop-in biofuel supply", "Policy", "  EU ETS price and phase-in", "  FuelEU Maritime intensity limits",
        "  and penalty; IMO CII Z factors"], "#eef5fd", PAL[0])
    box(31, 1, 38, 43, "MaritimeGCH v3 optimisation\n(MILP, 2020-2050)", [
        "Decision variables", "  newbuilds by type and year (integer)", "  charter-in / life-extended tonnage",
        "  energy use by ship type and fuel", "Constraints", "  transport demand covered every year",
        "  cohort retirement (initial fleet, newbuilds)", "  yard / registry addition capacity",
        "  energy balance per ship type", "  fuel deployment and biofuel supply ceilings",
        "  alternative fuels only on capable vessels", "  FuelEU well-to-wake GHG-intensity balance",
        "Objective frames", "  (1) cost minimisation", "  (2) emission minimisation (WtW GHG)",
        "  (3) compliance-constrained (FuelEU hard)"], "#f4f4f4", "#8a8a8a", tsize=10)
    box(74, 1, 25, 43, "Outputs", [
        "Fleet stock, newbuilds, charter-in", "Energy and fuel mix", "Emissions", "  TtW CO2", "  TtW CO2e (EU ETS basis)",
        "  WtW CO2e and GHG intensity", "    (FuelEU basis, gCO2e/MJ)", "Costs (constant 2025 EUR)",
        "  investment, operation, fuel", "  EU ETS, FuelEU penalties", "  undiscounted and NPV (4%, 8%)",
        "Compliance", "  FuelEU surplus / deficit by year", "  CII attained-intensity index"],
        "#fff3ea", PAL[1])
    for x0, x1 in ((26.4, 30.6), (69.4, 73.6)):
        ax.add_patch(FancyArrowPatch((x0, 22), (x1, 22), arrowstyle="-|>", mutation_scale=18, lw=1.6, color=INK2))
    save(fig, "Figure1.png")


# ------------------------------------------------------------------ Figure 2: central scenario
def fig2(scen="techcomb"):
    fig, axs = plt.subplots(5, 2, figsize=(11, 15), sharex=True)
    lims = {}
    for j, c in enumerate(("cyprus", "greece")):
        d = ts(c, scen)
        y = d.index.values
        a = axs[0, j]; b = np.zeros(len(y))
        for i, k in enumerate(SHIPS):
            a.bar(y, d[f"Stock_{k}"], bottom=b, color=PAL[i], width=0.85, edgecolor="white", lw=0.4, label=SHIPN[k])
            b += d[f"Stock_{k}"].values
        a.set_ylabel("Vessels"); a.set_title(f"{NAME[c]}: (a) fleet stock by ship type")
        a = axs[1, j]; b = np.zeros(len(y))
        for i, (lab, fs) in enumerate(FUELG):
            v = sum(d[f"Energy_PJ_{f}"] for f in fs).values
            a.bar(y, v, bottom=b, color=PAL[i], width=0.85, edgecolor="white", lw=0.4, label=lab); b += v
        a.set_ylabel("PJ"); a.set_title(f"{NAME[c]}: (b) energy use by fuel")
        a = axs[2, j]
        comps = [("Investment", d.Investment_cost), ("Operation and charter-in", d.Operational_cost + d.Charter_cost),
                 ("Fuel", d.Fuel_cost), ("EU ETS", d.ETS_cost), ("FuelEU penalty", d.FuelEU_penalty)]
        a.stackplot(y, *[v.values / 1e3 for _, v in comps], labels=[n for n, _ in comps], colors=PAL[:5],
                    edgecolor="white", lw=0.5)
        a.set_ylabel("bn EUR (2025)"); a.set_title(f"{NAME[c]}: (c) annual costs")
        a = axs[3, j]
        a.plot(y, d.CO2_TtW_Mt, color=PAL[0], lw=2, label="TtW CO2")
        a.plot(y, d.GHG_TtW_ETS_MtCO2e, color=PAL[1], lw=2, ls="--", label="TtW CO2e, EU ETS basis")
        a.plot(y, d.GHG_WtW_MtCO2e, color=PAL[2], lw=2, ls=":", label="WtW CO2e, FuelEU basis")
        a.set_ylabel("Mt per year"); a.set_title(f"{NAME[c]}: (d) emissions")
        a = axs[4, j]
        a.step(y, d.FuelEU_limit_gCO2e_MJ, where="mid", color=INK2, lw=1.4, ls="--", label="FuelEU limit")
        a.step(y, d.GHG_intensity_WtW_gCO2e_MJ, where="mid", color=PAL[0], lw=2, label="Fleet WtW GHG intensity")
        a.set_ylabel("gCO2e/MJ"); a.set_title(f"{NAME[c]}: (e) GHG intensity of energy used")
        a.set_xlabel("Year")
    for i in range(5):
        lo = min(axs[i, 0].get_ylim()[0], axs[i, 1].get_ylim()[0]); hi = max(axs[i, 0].get_ylim()[1], axs[i, 1].get_ylim()[1])
        for j in range(2):
            axs[i, j].set_ylim(lo, hi); grid(axs[i, j])
        axs[i, 1].legend(loc="center left", bbox_to_anchor=(1.01, 0.5))
    fig.tight_layout()
    save(fig, "Figure2.png")


# ------------------------------------------------------------------ Figure 3: technologies
def fig3():
    techs = [("tech_port_call", "Port-call optimisation"), ("tech_route_opt", "Route optimisation"),
             ("tech_hull", "Hull cleaning and maintenance"), ("tech_eng_opt", "Engine optimisation"),
             ("tech_propul", "Propulsion improvements"), ("techcomb", "Combined efficiency package"),
             ("tech_ccs", "On-board carbon capture (78%)")]
    fig, (a, b) = plt.subplots(1, 2, figsize=(12, 4.8), gridspec_kw={"width_ratios": [1.05, 1]})
    yy = np.arange(len(techs))
    for j, c in enumerate(("cyprus", "greece")):
        base = S.loc[(c, "base"), "cum_WtW_GHG_Mt"]
        red = [100 * (1 - S.loc[(c, s), "cum_WtW_GHG_Mt"] / base) for s, _ in techs]
        a.barh(yy + (0.2 if j == 0 else -0.2), red, height=0.38, color=CTRY[c], label=NAME[c])
        for k, v in enumerate(red):
            a.text(v + 0.6, yy[k] + (0.2 if j == 0 else -0.2), f"{v:.1f}%", va="center", fontsize=7.5, color=INK)
    a.set_yticks(yy); a.set_yticklabels([n for _, n in techs]); a.set_xlabel("Reduction in cumulative WtW GHG, 2025-2050 (%)")
    a.set_title("(a) Cumulative WtW GHG reduction vs. reference"); a.legend(loc="lower right"); a.grid(axis="x", color=GRID, lw=0.6)
    a.set_xlim(0, 62); a.set_axisbelow(True)
    lines = [("base", "Reference (no technology)", "-"), ("tech_propul", "Propulsion improvements", "--"),
             ("techcomb", "Combined efficiency package", "-."), ("tech_ccs", "On-board carbon capture", ":")]
    for i, (s, lab, ls) in enumerate(lines):
        for c in ("cyprus", "greece"):
            d = ts(c, s)
            b.plot(d.index, d.GHG_WtW_MtCO2e, color=PAL[i], ls=ls, lw=2 if c == "cyprus" else 1.2,
                   alpha=1 if c == "cyprus" else 0.75, label=f"{lab} - {NAME[c]}")
    b.set_ylabel("WtW GHG (MtCO2e per year)"); b.set_xlabel("Year"); grid(b)
    b.set_title("(b) Annual WtW GHG (thick: Cyprus, thin: Greece)")
    h, l = b.get_legend_handles_labels()
    b.legend(h[0::2], [x.replace(" - Cyprus", "") for x in l[0::2]], loc="lower left")
    fig.tight_layout()
    save(fig, "Figure3.png")


# ------------------------------------------------------------------ Figure 4: sensitivity
def fig4():
    groups = [("Shipping demand (SSP1 - SSP5)", ["bau_ssp1", "bau_ssp5"]),
              ("Deployment pace (slow - fast)", ["fuel_cons_slow", "fuel_cons_fast"]),
              ("Fuel pathway (methanol / hydrogen)", ["bau_fuel_meoh", "bau_fuel_h2"]),
              ("Biofuel availability (none - high)", ["bio_none", "bio_high"]),
              ("Fuel prices (low - high)", ["fuel_cost_low", "fuel_cost_high"]),
              ("ETS price (none - strict)", ["ets_price_no", "ets_price_strict"]),
              ("Illustrative absolute caps", ["co2_cap_fueleu", "co2_cap_pess", "co2_cap_opt"]),
              ("FuelEU not applied (ETS only)", ["fueleu_off"]),
              ("No ETS and no FuelEU", ["no_policy"])]
    fig, axs = plt.subplots(1, 2, figsize=(12, 5.2), sharey=True)
    yy = np.arange(len(groups))[::-1]
    for k, (metric, title) in enumerate((("cum_WtW_GHG_Mt", "(a) Cumulative WtW GHG, 2025-2050"),
                                         ("cum_Total_cost_BEUR", "(b) Cumulative total cost, 2025-2050"))):
        a = axs[k]
        for j, c in enumerate(("cyprus", "greece")):
            base = S.loc[(c, "base"), metric]
            for g, (lab, scs) in enumerate(groups):
                v = [100 * (S.loc[(c, s), metric] / base - 1) for s in scs]
                lo, hi = min(min(v), 0), max(max(v), 0)
                yv = yy[g] + (0.18 if j == 0 else -0.18)
                a.barh(yv, hi - lo, left=lo, height=0.34, color=CTRY[c], label=NAME[c] if g == 0 else None)
                fm = lambda z: "0.0%" if abs(z) < 0.05 else f"{z:+.1f}%"
                txt = f"{fm(min(v))} / {fm(max(v))}" if len(v) > 1 and abs(max(v) - min(v)) > 0.05 else fm(v[0])
                a.text(max(hi, 0) + 0.8, yv, txt, va="center", fontsize=7, color=INK)
        a.axvline(0, color=INK2, lw=0.8)
        a.set_yticks(yy); a.set_yticklabels([g for g, _ in groups]); a.set_title(title)
        a.set_xlabel("Change relative to the reference scenario (%)"); a.grid(axis="x", color=GRID, lw=0.6); a.set_axisbelow(True)
        a.legend(loc="center right")
    axs[0].set_xlim(-25, 50); axs[1].set_xlim(-25, 32)
    fig.tight_layout()
    save(fig, "Figure4.png")


# ------------------------------------------------------------------ Figure 5: optimisation frames
def fig5():
    fig, axs = plt.subplots(2, 2, figsize=(12, 9.2))
    lines = [("base", "Cost minimisation", "-", PAL[0]), ("base_emismin", "Emission minimisation", "--", PAL[2]),
             ("fuel_cons_slow", "Slow deployment, cost minimisation", "-.", PAL[1]),
             ("slow_compliance", "Slow deployment, compliance-constrained", ":", PAL[7]),
             ("maxamb_emismin", "Maximum ambition, emission minimisation", (0, (5, 1, 1, 1)), PAL[6])]
    for j, c in enumerate(("cyprus", "greece")):
        a = axs[0, j]
        d0 = ts(c, "base")
        a.step(d0.index, d0.FuelEU_limit_gCO2e_MJ, where="mid", color=INK, lw=0.9, label="FuelEU limit", zorder=6)
        for s, lab, ls, col in lines:
            d = ts(c, s)
            a.step(d.index, d.GHG_intensity_WtW_gCO2e_MJ, where="mid", ls=ls, color=col, lw=1.8, label=lab)
        a.set_ylabel("WtW GHG intensity (gCO2e/MJ)"); a.set_xlabel("Year"); grid(a)
        a.set_title(f"{NAME[c]}: (a) GHG intensity by optimisation frame")
        if j == 1:
            a.legend(loc="lower left", fontsize=7.5)
        a = axs[1, j]
        pts = [("base", "Cost-min."), ("base_emismin", "Emission-min."), ("base_compliance", "Compliance"),
               ("techcomb", "Central, cost-min."), ("techcomb_emismin", "Central, emission-min."),
               ("maxamb", "Max. ambition, cost-min."), ("maxamb_emismin", "Max. ambition, emission-min."),
               ("fuel_cons_slow", "Slow, cost-min."), ("slow_compliance", "Slow, compliance")]
        off = {"base": (6, -11), "base_compliance": (6, 5), "techcomb": (6, 5), "maxamb": (6, -11)}
        placed = []
        for s, lab in pts:
            r = S.loc[(c, s)]
            nc = isinstance(r.FuelEU_noncompliant_list, str) and len(r.FuelEU_noncompliant_list) > 0
            a.scatter(r.cum_WtW_GHG_Mt, r.cum_Total_cost_BEUR, s=46, color=CTRY[c] if not nc else "white",
                      edgecolor=CTRY[c], lw=1.6, zorder=3)
            same = [q for q in placed if abs(q[0] - r.cum_WtW_GHG_Mt) < 0.5 and abs(q[1] - r.cum_Total_cost_BEUR) < 0.2]
            if same:   # identical solution: extend the existing label instead of overprinting
                same[0][2].set_text(same[0][2].get_text() + " = " + lab)
                continue
            t = a.annotate(lab, (r.cum_WtW_GHG_Mt, r.cum_Total_cost_BEUR), xytext=off.get(s, (6, 3)),
                           textcoords="offset points", fontsize=7, color=INK)
            placed.append((r.cum_WtW_GHG_Mt, r.cum_Total_cost_BEUR, t))
        a.set_xlim(a.get_xlim()[0], a.get_xlim()[1] + 25)
        a.set_xlabel("Cumulative WtW GHG 2025-2050 (MtCO2e)"); a.set_ylabel("Cumulative total cost (bn EUR, 2025)")
        a.set_title(f"{NAME[c]}: (b) emissions vs. cost (open: FuelEU deficit in some year)"); grid(a)
    fig.tight_layout()
    save(fig, "Figure5.png")


if __name__ == "__main__":
    fig1(); fig2(); fig3(); fig4(); fig5()
