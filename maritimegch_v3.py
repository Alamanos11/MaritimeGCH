# -*- coding: utf-8 -*-
"""
MaritimeGCH v3 - fleet-transition optimisation model (stand-alone).

Mixed-integer linear programme (2020-2050) that optimises fleet renewal and fuel choice of a
national fleet under shipping demand, yard capacity, fuel-deployment ceilings, vessel
capability, the EU ETS and FuelEU Maritime (well-to-wake GHG-intensity limits), in three frames:
cost minimisation, emission minimisation and compliance-constrained optimisation.
Applied to the Cyprus- and Greek-flagged fleets.

Original model: C. Deranian, A. Alamanos (2024-2025). Version 3: 2026.

Run:   python maritimegch_v3.py                     # all scenarios, both fleets
       python maritimegch_v3.py --country cyprus --scenario base techcomb
       python maritimegch_v3.py --no-plots
Requires: pandas, numpy, pulp (CBC bundled) or highspy, matplotlib, openpyxl.
"""
import argparse
import os
import time

import numpy as np
import pandas as pd
import pulp

HERE = os.path.dirname(os.path.abspath(__file__))
DATA = os.path.join(HERE, "data")
RESULTS = os.path.join(HERE, "results")
SHIPS = ["C", "T", "B", "G", "O"]
FUELS = ["Oil", "RefPO", "LNG", "LPG", "MeOH", "NH3", "H2", "Bio"]


# ----------------------------------------------------------------------------- data
def _csv(*p):
    return pd.read_csv(os.path.join(DATA, *p), encoding="utf-8-sig")


def load_common():
    sc = _csv("common", "scalars.csv").set_index("parameter")["value"]
    c = {
        "scalars": sc,
        "fuels": _csv("common", "fuels.csv").set_index("fuel"),
        "ships": _csv("common", "ship_types.csv").set_index("ship_type"),
        "prod": _csv("common", "prod_capacity.csv").set_index(["year", "ship_type"])["max_newbuilds"],
        "ceil": _csv("common", "fuel_transition_ceilings.csv")
        .set_index(["transition", "year", "ship_type", "fuel"])["max_energy_share"],
        "tech": _csv("common", "technologies.csv").set_index(["tech", "ship_type"]),
        "fueleu": _csv("common", "fueleu_limits.csv").set_index("year")["limit_gCO2e_per_MJ"],
        "bio": _csv("common", "biofuel_ceiling.csv").set_index("year"),
        "phase": _csv("common", "ets_phase_in.csv").set_index("year")["ets_phase_in_share"],
        "cii_z": _csv("common", "cii_z_factors.csv").set_index("year")["Z_reduction_vs_2019"],
        "scenarios": _csv("scenarios.csv").set_index("scenario"),
    }
    c["price"] = {k: _csv("common", f"fuel_price_{k}.csv").set_index(["fuel", "year"])["price_EUR_per_t"]
                  for k in ("base", "low", "high")}
    c["ets"] = {k: _csv("common", f"ets_price_{k}.csv").set_index("year")["price_EUR_per_tCO2e"]
                for k in ("mod", "no", "strict")}
    c["capidx"] = {k: _csv("common", f"cap_index_{k}.csv").set_index("year")["index_rel_2025"]
                   for k in ("fueleu_derived", "pess", "opt")}
    return c


def load_country(country):
    return {
        "fleet": _csv(country, "fleet_initial.csv").set_index("ship_type"),
        "demand": {k: _csv(country, f"demand_{k}.csv").set_index(["year", "ship_type"])["demand"]
                   for k in ("SSP1", "SSP2", "SSP5")},
    }


def initial_survivors(n0, age, life, years, y0):
    """Survivors of the initial fleet. Ages are assumed uniformly distributed on
    [a-h, a+h] with h = min(a, L-a) (widest interval around the mean age that stays
    within the service life); a vessel retires when its age reaches L."""
    h = min(age, life - age)
    out = {}
    for y in years:
        t = y - y0
        if h <= 0:
            frac = 1.0 if t < life - age else 0.0
        else:
            frac = float(np.clip((life - t - (age - h)) / (2 * h), 0.0, 1.0))
        out[y] = int(round(n0 * frac))
    return out


def build_params(com, cty, scen):
    sc = com["scalars"]
    y0, ys, ye = int(sc["base_year"]), int(sc["start_year"]), int(sc["end_year"])
    s = com["scenarios"].loc[scen]
    years = list(range(y0, ye + 1))
    ryears = list(range(ys, ye + 1))
    sh = com["ships"]
    fu = com["fuels"]
    p = {"scenario": scen, "row": s, "years": years, "ryears": ryears, "y0": y0, "ys": ys, "ye": ye,
         "sc": sc, "fuels": fu, "ships": sh}
    D = cty["demand"][s["demand"]]
    p["req"] = {(y, k): D[(y, k)] / sh.loc[k, "capacity_per_vessel"] for y in years for k in SHIPS}
    tech = com["tech"].loc[s["tech"]]
    p["e"] = {k: sh.loc[k, "energy_GJ_per_vessel_yr"] * tech.loc[k, "energy_multiplier"] for k in SHIPS}
    p["e_ref"] = {k: sh.loc[k, "energy_GJ_per_vessel_yr"] for k in SHIPS}
    p["opex"] = {k: tech.loc[k, "op_cost_MEUR_per_vessel_yr"] for k in SHIPS}
    p["capture"] = float(tech["capture_rate"].iloc[0])
    p["Ereq"] = {(y, k): p["req"][(y, k)] * p["e"][k] for y in ryears for k in SHIPS}
    p["ceil"] = {(y, k, f): float(com["ceil"].get((s["transition"], y, k, f), 0.0))
                 for y in ryears for k in SHIPS for f in FUELS if fu.loc[f, "needs_capable_vessel"] == 1}
    # drop-in biofuel: supply ceiling as share of energy use (no vessel capability needed)
    for y in ryears:
        for k in SHIPS:
            p["ceil"][(y, k, "Bio")] = float(com["bio"].loc[y, s["biofuel"]])
    p["prod"] = {(y, k): int(com["prod"].get((y, k), 0)) for y in years for k in SHIPS}
    p["S0"] = {}
    for k in SHIPS:
        surv = initial_survivors(int(cty["fleet"].loc[k, "vessels_2020"]), float(cty["fleet"].loc[k, "avg_age_yr"]),
                                 int(sh.loc[k, "lifetime_yr"]), years, y0)
        for y in years:
            p["S0"][(y, k)] = surv[y]
    p["price"] = {(f, y): com["price"][s["fuel_price"]][(f, y)] for f in FUELS for y in ryears}
    p["ets"] = {y: float(com["ets"][s["ets_price"]].get(y, 0.0)) for y in ryears}
    p["phase"] = {y: float(com["phase"].get(y, 1.0)) for y in ryears}
    p["limit"] = {y: float(com["fueleu"][y]) for y in ryears}
    # effective emission factors (CCS captures the stated share of combustion CO2;
    # ETS and FuelEU credit only captured fossil CO2; CII is gross of capture)
    cr = p["capture"]
    p["ef_co2"], p["ef_ets"], p["wtw"] = {}, {}, {}
    for f in FUELS:
        cf, lcv = fu.loc[f, "Cf_CO2_TtW_t_per_t"], fu.loc[f, "LCV_GJ_per_t"]
        foss = fu.loc[f, "fossil_carbon"] == 1
        p["ef_co2"][f] = cf * (1 - cr)                                       # tCO2 / t (net)
        p["ef_ets"][f] = fu.loc[f, "EF_ETS_TtW_tCO2e_per_t"] - (cr * cf if foss else 0.0)
        p["wtw"][f] = fu.loc[f, "WtW_gCO2e_per_MJ"] - (cr * cf / lcv * 1000 if foss else 0.0)
    p["fueleu_eur_per_t"] = float(sc["fueleu_penalty_EUR_per_t_VLSFOeq"]) / (
        float(sc["fueleu_reference_gCO2e_per_MJ"]) * float(sc["vlsfo_lcv_MJ_per_t"]) / 1e6)
    # 2025 reference ETS-basis emissions without technology (for illustrative caps)
    ref = 0.0
    for k in SHIPS:
        rho = sh.loc[k, "mgo_share_of_fossil_energy"]
        Eref = cty["demand"]["SSP2"][(ys, k)] / sh.loc[k, "capacity_per_vessel"] * p["e_ref"][k]
        ref += Eref * ((1 - rho) * fu.loc["Oil", "EF_ETS_TtW_tCO2e_per_t"] / fu.loc["Oil", "LCV_GJ_per_t"]
                       + rho * fu.loc["RefPO", "EF_ETS_TtW_tCO2e_per_t"] / fu.loc["RefPO", "LCV_GJ_per_t"])
    p["ets_ref_2025"] = ref
    if s["ets_mode"] == "cap":
        idx = com["capidx"][s["cap_index"]]
        p["cap"] = {y: float(idx[y]) * ref for y in ryears}
    r = float(sc["discount_rate_objective"])
    p["beta"] = {y: (1 + r) ** -(y - ys) for y in years}
    return p


# ---------------------------------------------------------------------------- model
def solver():
    cbc = pulp.PULP_CBC_CMD(msg=0, gapRel=1e-6, timeLimit=300)
    if cbc.available():
        return cbc
    return pulp.HiGHS(msg=False, gapRel=1e-6, timeLimit=300)


def build_model(p, objective_override=None, emis_bound=None):
    s, sc, sh, fu = p["row"], p["sc"], p["ships"], p["fuels"]
    Y, RY, y0, ys, ye = p["years"], p["ryears"], p["y0"], p["ys"], p["ye"]
    fcap = int(sc["first_capable_year"])
    L = {k: int(sh.loc[k, "lifetime_yr"]) for k in SHIPS}
    inv = {k: float(sh.loc[k, "investment_cost_MEUR"]) for k in SHIPS}
    m = pulp.LpProblem("MaritimeGCH_v3", pulp.LpMinimize)

    n = {(y, k): pulp.LpVariable(f"new_{y}_{k}", 0, p["prod"][(y, k)], cat="Integer")
         for y in Y if y > y0 for k in SHIPS}
    q = {(y, k): pulp.LpVariable(f"charter_{y}_{k}", 0, None, cat="Integer") for y in Y for k in SHIPS}
    u = {(y, k): pulp.LpVariable(f"unmet_{y}_{k}", 0) for y in Y for k in SHIPS}
    E = {(y, k, f): pulp.LpVariable(f"E_{y}_{k}_{f}", 0) for y in RY for k in SHIPS for f in FUELS}
    dfc = {y: pulp.LpVariable(f"fueleu_deficit_{y}", 0) for y in RY}
    exc = {y: pulp.LpVariable(f"excess_{y}", 0) for y in RY}

    def alive(v, y, k):
        return 0 <= y - v < L[k]

    stock = {(y, k): p["S0"][(y, k)] + pulp.lpSum(n[(v, k)] for v in range(y0 + 1, y + 1) if alive(v, y, k))
             for y in Y for k in SHIPS}
    capable = {(y, k): pulp.lpSum(n[(v, k)] for v in range(max(fcap, y0 + 1), y + 1) if alive(v, y, k))
               for y in RY for k in SHIPS}
    mass = {(y, k, f): E[(y, k, f)] * (1.0 / fu.loc[f, "LCV_GJ_per_t"]) for y in RY for k in SHIPS for f in FUELS}
    ghg_ets = {y: pulp.lpSum(mass[(y, k, f)] * p["ef_ets"][f] for k in SHIPS for f in FUELS) for y in RY}
    ghg_wtw = {y: pulp.lpSum(E[(y, k, f)] * (p["wtw"][f] / 1000.0) for k in SHIPS for f in FUELS) for y in RY}
    scope = float(sc["eu_scope_share"])

    # constraints ---------------------------------------------------------------
    for y in Y:
        for k in SHIPS:
            m += stock[(y, k)] + q[(y, k)] + u[(y, k)] >= p["req"][(y, k)], f"demand_{y}_{k}"
            m += q[(y, k)] <= float(sc["charter_max_share"]) * p["req"][(y, k)], f"charter_cap_{y}_{k}"
    for y in RY:
        for k in SHIPS:
            m += pulp.lpSum(E[(y, k, f)] for f in FUELS) == p["Ereq"][(y, k)], f"energy_{y}_{k}"
            alt = [f for f in FUELS if fu.loc[f, "needs_capable_vessel"] == 1]
            for f in FUELS:
                if (y, k, f) in p["ceil"]:
                    m += E[(y, k, f)] <= p["ceil"][(y, k, f)] * p["Ereq"][(y, k)], f"ceiling_{y}_{k}_{f}"
            m += pulp.lpSum(E[(y, k, f)] for f in alt) <= p["e"][k] * capable[(y, k)], f"capability_{y}_{k}"
            rho = float(sh.loc[k, "mgo_share_of_fossil_energy"])
            m += E[(y, k, "RefPO")] == rho * (E[(y, k, "Oil")] + E[(y, k, "RefPO")]), f"fossil_blend_{y}_{k}"
        # FuelEU: fleet-level (pooled) compliance balance, tCO2e
        m += dfc[y] >= scope * pulp.lpSum(E[(y, k, f)] * ((p["wtw"][f] - p["limit"][y]) / 1000.0)
                                          for k in SHIPS for f in FUELS), f"fueleu_{y}"
        if s["ets_mode"] == "cap":
            m += exc[y] >= scope * ghg_ets[y] - p["cap"][y], f"cap_{y}"

    # cost expressions (MEUR, constant 2025 EUR) ------------------------------------
    chcost = {k: p["opex"][k] + (1 + float(sc["charter_capital_premium"])) * inv[k] / L[k] for k in SHIPS}
    cost = {}
    for y in Y:
        c_inv = pulp.lpSum(n[(y, k)] * inv[k] for k in SHIPS) if y > y0 else 0
        c_op = pulp.lpSum(stock[(y, k)] * p["opex"][k] for k in SHIPS)
        wmult = 1.0 if y >= ys else float(sc["warmup_charter_cost_multiplier"])
        c_ch = pulp.lpSum(q[(y, k)] * chcost[k] * wmult for k in SHIPS)
        c_fu = c_ets = c_feu = 0
        if y >= ys:
            c_fu = pulp.lpSum(mass[(y, k, f)] * (p["price"][(f, y)] / 1e6) for k in SHIPS for f in FUELS)
            if s["ets_mode"] == "full":
                c_ets = (p["ets"][y] * p["phase"][y] * scope / 1e6) * ghg_ets[y]
            elif s["ets_mode"] == "cap":
                c_ets = (p["ets"][y] / 1e6) * exc[y]
            rate = {"penalty": p["fueleu_eur_per_t"], "hard": float(sc["compliance_penalty_EUR_per_tCO2e"]),
                    "off": 0.0}[s["fueleu_mode"]]
            c_feu = (rate / 1e6) * dfc[y]
        cost[y] = c_inv + c_op + c_ch + c_fu + c_ets + c_feu
    tv = pulp.lpSum(n[(v, k)] * inv[k] * max(0, v + L[k] - 1 - ye) / L[k] for (v, k) in n)
    unmet_pen = float(sc["unmet_penalty_MEUR_per_vessel_yr"]) * pulp.lpSum(u.values())
    total_cost = pulp.lpSum(p["beta"][y] * cost[y] for y in Y) - p["beta"][ye] * tv
    cum_wtw = pulp.lpSum(ghg_wtw[y] for y in RY)

    obj = objective_override or s["objective"]
    if obj == "emissions":
        m += cum_wtw + 1e6 * unmet_pen
    else:
        m += total_cost + unmet_pen
        if emis_bound is not None:
            m += cum_wtw <= emis_bound, "emission_bound"
    v = dict(n=n, q=q, u=u, E=E, dfc=dfc, exc=exc, stock=stock, capable=capable, total_cost=total_cost,
             cum_wtw=cum_wtw, tv=tv, chcost=chcost, inv=inv, L=L)
    return m, v


def solve(p):
    t0 = time.time()
    if p["row"]["objective"] == "emissions":
        m1, v1 = build_model(p, "emissions")
        st = m1.solve(solver())
        if pulp.LpStatus[st] != "Optimal":
            raise RuntimeError(f"{p['scenario']}: stage-1 status {pulp.LpStatus[st]}")
        emin = pulp.value(v1["cum_wtw"])
        m, v = build_model(p, "cost", emis_bound=emin * (1 + 1e-6) + 1.0)
    else:
        m, v = build_model(p)
    st = m.solve(solver())
    if pulp.LpStatus[st] != "Optimal":
        raise RuntimeError(f"{p['scenario']}: status {pulp.LpStatus[st]}")
    return m, v, time.time() - t0


# -------------------------------------------------------------------------- results
def val(x):
    return float(pulp.value(x)) if not isinstance(x, (int, float)) else float(x)


def extract(p, m, v):
    sc, fu, sh = p["sc"], p["fuels"], p["ships"]
    scope = float(sc["eu_scope_share"])
    rows = []
    for y in p["years"]:
        r = {"Year": y}
        sc = p["sc"]
        for k in SHIPS:
            r[f"Stock_{k}"] = round(val(v["stock"][(y, k)]))
            r[f"New_{k}"] = round(val(v["n"][(y, k)])) if (y, k) in v["n"] else 0
            r[f"Charter_{k}"] = round(val(v["q"][(y, k)]))
            r[f"Required_{k}"] = p["req"][(y, k)]
            r[f"Unmet_{k}"] = val(v["u"][(y, k)])
            r[f"Capable_{k}"] = round(val(v["capable"][(y, k)])) if y >= p["ys"] else 0
        r["Stock_total"] = sum(r[f"Stock_{k}"] for k in SHIPS)
        r["New_total"] = sum(r[f"New_{k}"] for k in SHIPS)
        r["Charter_total"] = sum(r[f"Charter_{k}"] for k in SHIPS)
        r["Capable_total"] = sum(r[f"Capable_{k}"] for k in SHIPS)
        r["Investment_cost"] = sum(r[f"New_{k}"] * v["inv"][k] for k in SHIPS)
        r["Operational_cost"] = sum(r[f"Stock_{k}"] * p["opex"][k] for k in SHIPS)
        wmult = 1.0 if y >= p["ys"] else float(sc["warmup_charter_cost_multiplier"])
        r["Charter_cost"] = sum(r[f"Charter_{k}"] * v["chcost"][k] * wmult for k in SHIPS)
        if y >= p["ys"]:
            E = {(k, f): val(v["E"][(y, k, f)]) for k in SHIPS for f in FUELS}
            mass = {(k, f): E[(k, f)] / fu.loc[f, "LCV_GJ_per_t"] for k in SHIPS for f in FUELS}
            Etot = sum(E.values())
            for f in FUELS:
                r[f"Energy_PJ_{f}"] = sum(E[(k, f)] for k in SHIPS) / 1e6
                r[f"Fuel_kt_{f}"] = sum(mass[(k, f)] for k in SHIPS) / 1e3
            r["Energy_PJ_total"] = Etot / 1e6
            r["Alt_fuel_share_energy"] = sum(E[(k, f)] for k in SHIPS for f in FUELS
                                             if fu.loc[f, "needs_capable_vessel"] == 1) / Etot
            r["Renewable_share_energy"] = sum(E[(k, f)] for k in SHIPS for f in FUELS
                                              if fu.loc[f, "fossil_carbon"] == 0) / Etot
            r["Biofuel_share_energy"] = sum(E[(k, "Bio")] for k in SHIPS) / Etot
            # which deployment limit binds: supply/bunkering ceilings vs capable vessels
            altf = [f for f in FUELS if fu.loc[f, "needs_capable_vessel"] == 1]
            r["Alt_supply_ceiling_share"] = sum(min(1.0, sum(p["ceil"][(y, k, f)] for f in altf)) * p["Ereq"][(y, k)]
                                                for k in SHIPS) / Etot
            r["Capable_energy_share"] = sum(min(p["Ereq"][(y, k)], p["e"][k] * val(v["capable"][(y, k)]))
                                            for k in SHIPS) / Etot
            r["CO2_TtW_Mt"] = sum(mass[(k, f)] * p["ef_co2"][f] for k in SHIPS for f in FUELS) / 1e6
            r["CO2_TtW_gross_Mt"] = sum(mass[(k, f)] * fu.loc[f, "Cf_CO2_TtW_t_per_t"] for k in SHIPS for f in FUELS) / 1e6
            r["GHG_TtW_ETS_MtCO2e"] = sum(mass[(k, f)] * p["ef_ets"][f] for k in SHIPS for f in FUELS) / 1e6
            r["GHG_WtW_MtCO2e"] = sum(E[(k, f)] * p["wtw"][f] for k in SHIPS for f in FUELS) / 1e9
            r["GHG_intensity_WtW_gCO2e_MJ"] = r["GHG_WtW_MtCO2e"] * 1e9 / Etot
            r["FuelEU_limit_gCO2e_MJ"] = p["limit"][y]
            bal = scope * sum(E[(k, f)] * (p["wtw"][f] - p["limit"][y]) for k in SHIPS for f in FUELS) / 1e9
            r["FuelEU_deficit_MtCO2e"] = max(0.0, bal)
            r["FuelEU_compliant"] = int(r["GHG_intensity_WtW_gCO2e_MJ"] <= p["limit"][y] + 1e-6)
            r["Fuel_cost"] = sum(mass[(k, f)] * p["price"][(f, y)] for k in SHIPS for f in FUELS) / 1e6
            if p["row"]["ets_mode"] == "full":
                r["ETS_cost"] = p["ets"][y] * p["phase"][y] * scope * r["GHG_TtW_ETS_MtCO2e"]
                r["ETS_cap_MtCO2e"] = np.nan
                r["ETS_excess_MtCO2e"] = np.nan
            elif p["row"]["ets_mode"] == "cap":
                exc = max(0.0, scope * r["GHG_TtW_ETS_MtCO2e"] - p["cap"][y] / 1e6)
                r["ETS_cap_MtCO2e"] = p["cap"][y] / 1e6
                r["ETS_excess_MtCO2e"] = exc
                r["ETS_cost"] = p["ets"][y] * exc
            else:
                r["ETS_cost"], r["ETS_cap_MtCO2e"], r["ETS_excess_MtCO2e"] = 0.0, np.nan, np.nan
            # FuelEU penalty always reported at the regulatory rate (also in compliance runs)
            r["FuelEU_penalty"] = (p["fueleu_eur_per_t"] * r["FuelEU_deficit_MtCO2e"]
                                   if p["row"]["fueleu_mode"] != "off" else 0.0)
            # CII ex-post: attained gross CO2 per unit transport work, index (2025 no-tech fleet = 1)
            for k in SHIPS:
                co2k = sum(mass[(k, f)] * fu.loc[f, "Cf_CO2_TtW_t_per_t"] for f in FUELS)
                rho = sh.loc[k, "mgo_share_of_fossil_energy"]
                ref = p["e_ref"][k] * ((1 - rho) * fu.loc["Oil", "Cf_CO2_TtW_t_per_t"] / fu.loc["Oil", "LCV_GJ_per_t"]
                                       + rho * fu.loc["RefPO", "Cf_CO2_TtW_t_per_t"] / fu.loc["RefPO", "LCV_GJ_per_t"])
                r[f"CII_index_{k}"] = co2k / p["req"][(y, k)] / ref
        r["Total_cost"] = sum(r.get(c, 0.0) for c in ("Investment_cost", "Operational_cost", "Charter_cost",
                                                      "Fuel_cost", "ETS_cost", "FuelEU_penalty"))
        rows.append(r)
    df = pd.DataFrame(rows)
    z = {y: z for y, z in COM["cii_z"].items()}
    df["CII_required_index"] = [(1 - z[y]) / (1 - z[2025]) if (y in z and y >= 2025) else np.nan for y in df.Year]
    tv = val(v["tv"])
    return df, tv


def summarise(country, scen, p, df, tv, secs):
    r = df[df.Year >= p["ys"]]
    yrs = r.Year.values
    out = {"country": country, "scenario": scen, "category": p["row"]["category"],
           "objective": p["row"]["objective"], "fueleu_mode": p["row"]["fueleu_mode"],
           "TtW_CO2_2025_Mt": r.CO2_TtW_Mt.iloc[0], "TtW_CO2_2050_Mt": r.CO2_TtW_Mt.iloc[-1],
           "WtW_GHG_2025_Mt": r.GHG_WtW_MtCO2e.iloc[0], "WtW_GHG_2050_Mt": r.GHG_WtW_MtCO2e.iloc[-1],
           "cum_TtW_CO2_Mt": r.CO2_TtW_Mt.sum(), "cum_ETS_GHG_Mt": r.GHG_TtW_ETS_MtCO2e.sum(),
           "cum_WtW_GHG_Mt": r.GHG_WtW_MtCO2e.sum(),
           "intensity_2030": float(r.loc[r.Year == 2030, "GHG_intensity_WtW_gCO2e_MJ"].iloc[0]),
           "intensity_2040": float(r.loc[r.Year == 2040, "GHG_intensity_WtW_gCO2e_MJ"].iloc[0]),
           "intensity_2050": r.GHG_intensity_WtW_gCO2e_MJ.iloc[-1],
           "FuelEU_noncompliant_years": int((r.FuelEU_compliant == 0).sum()),
           "FuelEU_first_noncompliant_year": (int(yrs[r.FuelEU_compliant.values == 0][0])
                                              if (r.FuelEU_compliant == 0).any() else None),
           "FuelEU_noncompliant_list": ",".join(str(int(y)) for y in yrs[r.FuelEU_compliant.values == 0]),
           "cum_FuelEU_deficit_Mt": r.FuelEU_deficit_MtCO2e.sum(),
           "renewable_share_2050": r.Renewable_share_energy.iloc[-1],
           "bio_share_2025": r.Biofuel_share_energy.iloc[0],
           "bio_share_2030": float(r.loc[r.Year == 2030, "Biofuel_share_energy"].iloc[0]),
           "bio_share_2050": r.Biofuel_share_energy.iloc[-1],
           "alt_share_2040": float(r.loc[r.Year == 2040, "Alt_fuel_share_energy"].iloc[0]),
           "fleet_2050": int(r.Stock_total.iloc[-1]), "newbuilds_2025_2050": int(r.New_total.sum()),
           "charter_vessel_years": int(r.Charter_total.sum())}
    for c in ("Investment_cost", "Operational_cost", "Charter_cost", "Fuel_cost", "ETS_cost", "FuelEU_penalty",
              "Total_cost"):
        out[f"cum_{c}_BEUR"] = r[c].sum() / 1e3
    out["terminal_value_BEUR"] = tv / 1e3
    out["cum_Total_cost_net_of_TV_BEUR"] = out["cum_Total_cost_BEUR"] - out["terminal_value_BEUR"]
    for rate in str(p["sc"]["npv_rates"]).split(";"):
        rr = float(rate)
        disc = (1 + rr) ** -(r.Year - p["ys"])
        out[f"NPV_total_cost_{int(rr * 100)}pct_BEUR"] = ((r.Total_cost * disc).sum()
                                                          - tv * (1 + rr) ** -(p["ye"] - p["ys"])) / 1e3
    out["solve_seconds"] = round(secs, 2)
    return out


# ---------------------------------------------------------------------------- checks
def check(p, df, tv, m, v):
    """Independent re-computation of balances; returns list of failed checks."""
    fails = []
    fu = p["fuels"]
    L = v["L"]
    tol = 1e-4
    # 1 stock balance and retirement
    for k in SHIPS:
        news = dict(zip(df.Year, df[f"New_{k}"]))
        for y in p["years"]:
            exp = p["S0"][(y, k)] + sum(news[w] for w in range(p["y0"] + 1, y + 1) if 0 <= y - w < L[k])
            if abs(exp - df.loc[df.Year == y, f"Stock_{k}"].iloc[0]) > 0.5:
                fails.append(f"stock balance {k} {y}")
        # retirement: every newbuild leaves after exactly L years, initial fleet follows S0
        if any(p["S0"][(y, k)] > p["S0"][(y - 1, k)] for y in p["years"][1:]):
            fails.append(f"initial fleet survival not monotone {k}")
    # 2 demand coverage, no unmet
    for k in SHIPS:
        if (df[f"Stock_{k}"] + df[f"Charter_{k}"] < df[f"Required_{k}"] - 1e-6).any():
            fails.append(f"demand coverage {k}")
        if df[f"Unmet_{k}"].abs().max() > 1e-6:
            fails.append(f"unmet demand used {k}")
    r = df[df.Year >= p["ys"]]
    for y in p["ryears"]:
        Ey = {(k, f): val(v["E"][(y, k, f)]) for k in SHIPS for f in FUELS}
        for k in SHIPS:
            if abs(sum(Ey[(k, f)] for f in FUELS) - p["Ereq"][(y, k)]) > tol * max(1, p["Ereq"][(y, k)]):
                fails.append(f"energy balance {k} {y}")
            for f in FUELS:
                if (y, k, f) in p["ceil"] and Ey[(k, f)] > p["ceil"][(y, k, f)] * p["Ereq"][(y, k)] * (1 + 1e-6) + 1:
                    fails.append(f"ceiling {k} {f} {y}")
            alt = sum(Ey[(k, f)] for f in FUELS if fu.loc[f, "needs_capable_vessel"] == 1)
            if alt > p["e"][k] * val(v["capable"][(y, k)]) * (1 + 1e-6) + 1:
                fails.append(f"capability {k} {y}")
    # 3 objective reproduces reported costs (undiscounted case)
    if float(p["sc"]["discount_rate_objective"]) == 0.0 and p["row"]["fueleu_mode"] != "hard":
        full = df.copy()
        rep = full.Total_cost.sum() - tv
        obj = val(v["total_cost"])
        if abs(rep - obj) > 1e-4 * abs(obj) + 1e-3:
            fails.append(f"objective {obj:.3f} != reported cost {rep:.3f}")
    # 4 intensity consistency
    chk = (r.GHG_WtW_MtCO2e * 1e9 / (r.Energy_PJ_total * 1e6) - r.GHG_intensity_WtW_gCO2e_MJ).abs().max()
    if chk > 1e-6:
        fails.append("intensity consistency")
    return fails


# ----------------------------------------------------------------------------- plots
def plot_combined(df, p, path, title):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    d = df[df.Year >= p["ys"]]
    y = d.Year.values
    fig, ax = plt.subplots(4, 2, figsize=(16, 18))
    names = {"C": "Container", "T": "Tanker", "B": "Bulk", "G": "General cargo", "O": "Other/passenger"}
    b = np.zeros(len(y))
    for k in SHIPS:
        ax[0, 0].bar(y, d[f"Stock_{k}"], bottom=b, label=names[k]); b += d[f"Stock_{k}"].values
    ax[0, 0].set_title("Fleet stock [vessels]"); ax[0, 0].legend(fontsize=8, loc="upper left")
    b = np.zeros(len(y))
    for k in SHIPS:
        ax[0, 1].bar(y, d[f"New_{k}"], bottom=b, label=names[k]); b += d[f"New_{k}"].values
    ax[0, 1].plot(y, d.Charter_total, "k--", label="charter-in / life-extended")
    ax[0, 1].set_title("Newbuilds per year [vessels]"); ax[0, 1].legend(fontsize=8)
    ax[1, 0].plot(y, d.Investment_cost, "o-", label="Investment")
    ax[1, 0].plot(y, d.Operational_cost, "s-", label="Operational")
    ax[1, 0].plot(y, d.Charter_cost, "^-", label="Charter-in")
    ax[1, 0].set_title("Investment and operating costs [M EUR, 2025]"); ax[1, 0].legend(fontsize=8)
    cols = {"Oil": "#4A4A4A", "RefPO": "#707070", "LPG": "#989898", "LNG": "#BAC4BA", "H2": "#7FB069",
            "NH3": "#5C8C4D", "MeOH": "#2E5522", "Bio": "#C9A227"}
    b = np.zeros(len(y))
    for f in FUELS:
        lab = {"Oil": "HFO", "RefPO": "MGO", "Bio": "Biodiesel"}.get(f, f)
        ax[1, 1].bar(y, d[f"Energy_PJ_{f}"], bottom=b, label=lab, color=cols[f]); b += d[f"Energy_PJ_{f}"].values
    ax[1, 1].set_title("Energy use by fuel [PJ]"); ax[1, 1].legend(fontsize=8, ncol=2)
    ax[2, 0].plot(y, d.Fuel_cost, "o-")
    ax[2, 0].set_title("Fuel cost [M EUR, 2025]")
    ax[2, 1].plot(y, d.CO2_TtW_Mt, label="TtW CO2 [Mt]")
    ax[2, 1].plot(y, d.GHG_TtW_ETS_MtCO2e, label="TtW GHG, ETS basis [MtCO2e]")
    ax[2, 1].plot(y, d.GHG_WtW_MtCO2e, label="WtW GHG, FuelEU basis [MtCO2e]")
    if d.ETS_cap_MtCO2e.notna().any():
        ax[2, 1].plot(y, d.ETS_cap_MtCO2e, "r--", label="illustrative cap")
    ax[2, 1].set_title("Emissions"); ax[2, 1].legend(fontsize=8)
    ax[3, 0].plot(y, d.GHG_intensity_WtW_gCO2e_MJ, "b-", label="fleet GHG intensity (WtW)")
    ax[3, 0].step(y, d.FuelEU_limit_gCO2e_MJ, "r--", where="post", label="FuelEU limit")
    ax[3, 0].fill_between(y, d.FuelEU_limit_gCO2e_MJ, d.GHG_intensity_WtW_gCO2e_MJ,
                          where=d.GHG_intensity_WtW_gCO2e_MJ > d.FuelEU_limit_gCO2e_MJ, color="red", alpha=.25,
                          step=None, label="deficit")
    ax[3, 0].set_title("GHG intensity of energy used [gCO2e/MJ]"); ax[3, 0].legend(fontsize=8)
    ax[3, 1].plot(y, d.ETS_cost, "o-", label="EU ETS")
    ax[3, 1].plot(y, d.FuelEU_penalty, "s-", label="FuelEU penalty")
    ax[3, 1].set_title("Regulatory costs [M EUR, 2025]"); ax[3, 1].legend(fontsize=8)
    for a in ax.flat:
        a.grid(True, ls="--", alpha=.5); a.set_xlabel("Year")
    fig.suptitle(title, fontsize=14, fontweight="bold")
    fig.tight_layout(rect=(0, 0, 1, 0.98))
    fig.savefig(path, dpi=200)
    plt.close(fig)


# ------------------------------------------------------------------------------ main
COM = None


def run(countries, scenarios, plots=True):
    global COM
    COM = load_common()
    allsum, checks = [], []
    for country in countries:
        cty = load_country(country)
        outdir = os.path.join(RESULTS, country)
        os.makedirs(os.path.join(outdir, "figures"), exist_ok=True)
        sheets = {}
        scs = scenarios or list(COM["scenarios"].index)
        for sc in scs:
            p = build_params(COM, cty, sc)
            m, v, secs = solve(p)
            df, tv = extract(p, m, v)
            fails = check(p, df, tv, m, v)
            checks.append({"country": country, "scenario": sc, "status": "PASS" if not fails else "FAIL",
                           "failed_checks": "; ".join(fails)})
            s = summarise(country, sc, p, df, tv, secs)
            allsum.append(s)
            sheets[sc] = df
            if plots:
                plot_combined(df, p, os.path.join(outdir, "figures", f"combined_{sc}.png"),
                              f"{country.capitalize()} - {sc}")
            print(f"{country:7s} {sc:20s} {secs:6.1f}s  WtW2025={s['WtW_GHG_2025_Mt']:6.2f} "
                  f"WtW2050={s['WtW_GHG_2050_Mt']:6.2f}  first-noncompl={s['FuelEU_first_noncompliant_year']}  "
                  f"cost={s['cum_Total_cost_BEUR']:7.1f}bn  checks={'PASS' if not fails else fails}")
        with pd.ExcelWriter(os.path.join(outdir, f"results_{country}_all_scenarios.xlsx")) as w:
            pd.DataFrame([x for x in allsum if x["country"] == country]).to_excel(w, "summary", index=False)
            for sc, df in sheets.items():
                df.to_excel(w, sc[:31], index=False)
    pd.DataFrame(allsum).to_csv(os.path.join(RESULTS, "summary_all.csv"), index=False)
    pd.DataFrame(checks).to_csv(os.path.join(RESULTS, "checks.csv"), index=False)
    return pd.DataFrame(allsum), pd.DataFrame(checks)


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description="MaritimeGCH v3")
    ap.add_argument("--country", nargs="*", default=["cyprus", "greece"])
    ap.add_argument("--scenario", nargs="*", default=None)
    ap.add_argument("--no-plots", action="store_true")
    a = ap.parse_args()
    run(a.country, a.scenario, plots=not a.no_plots)
