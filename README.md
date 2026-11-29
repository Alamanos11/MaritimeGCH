# MaritimeGCH — version 3

MaritimeGCH is an open-source fleet optimization model for maritime decarbonization, developed under the
UN SDSN Global Climate Hub. **Version 3 is an improved optimization model, applied to two countries: the
Greek-flagged and the Cyprus-flagged fleets (2025–2050).**

The model optimizes fleet renewal and fuel choice under shipping demand, yard capacity, fuel-deployment
ceilings, the EU ETS and FuelEU Maritime (well-to-wake GHG-intensity limits), in three optimization frames:
cost minimization, emission minimization and compliance-constrained optimization.

## Contents

| Path | |
|---|---|
| `maritimegch_v3.py` | the model (single file) |
| `data/` | inputs: `common/` (EU-wide and ship-type parameters), `cyprus/`, `greece/`, `scenarios.csv` (33 scenarios) |
| `results/` | results for all scenarios and both countries: Excel workbooks, figures, `summary_all.csv` |
| `tools/` | `verify_results.py` (independent check of all results), `make_paper_figures.py` (paper figures) |

## Run

```
pip install -r requirements.txt
python maritimegch_v3.py                                   # all scenarios, both countries
python maritimegch_v3.py --country cyprus --scenario base  # a single run
python tools/verify_results.py
python tools/make_paper_figures.py
```

Tested with Python 3.13 and PuLP 2.9 (CBC solver included).

## Reference

Nisiforou, O., Alamanos, A., Koundouri, P. The implementation gap: What two EU fleets reveal about scaling
maritime decarbonization under IMO and EU climate policy. *Marine Policy* (under review).

## Acknowledgement

We thank Mihalis M. Golias (Cyprus University of Technology) for his useful feedback on the model formulation.
