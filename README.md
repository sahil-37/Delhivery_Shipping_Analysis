# What drives delivery delay at Delhivery?

**Trips take twice as long as the routing engine says. How much of that is slow driving, how much is waiting, and which places should be fixed first?** I split 26,369 hub-to-hub legs into waiting and driving time, modelled what drives each, and tested the resulting list of slow hubs and corridors on a week of data the models had not seen.

📄 **[Full report (PDF)](docs/REPORT.pdf)** · 📝 **[Report on GitHub](docs/REPORT.md)** · 📊 **[Results tables](results/)**

![Where the time goes](figures/time_budget.png)

## In 30 seconds

| Finding | Evidence |
|---|---|
| **Trips drive for 2.1x the routing estimate** | Paired comparison of 14,817 trips; 95% interval 2.07 to 2.14 |
| **Waiting matters as much as slow driving** | 47,000 hours waiting during or between legs, against 48,300 hours of driving beyond the estimate |
| **Place matters more than vehicle type** | Specific hubs and corridors explain 52% of the variation in driving time; length, route type, hour, region and hub type together explain 16% |
| **97 hubs and corridors are reliably slow** | Picked on 15 days of data; 80% to 94% of those that could be checked were still 20%+ worse the next week |
| **Up to 1,400 trip-hours a week at stake** | 3.5% of all trip time in the held-out week, if flagged places matched similar ones |
| **A corrected estimate cuts error by two-thirds** | Driving-time error per leg falls from 108 to 36 minutes on the held-out week |

![Flagged hubs and corridors](figures/flagged_places.png)

## How it works

| Step | What happens | Where |
|---|---|---|
| **Rebuild the timeline** | GPS checkpoints count back from arrival, so each leg can be split into wait before departure, driving, and wait after arrival. This shows which hub a delay belongs to | [`data.py`](src/delhivery/data.py) |
| **Measure the gap** | Paired comparisons with effect sizes and a bootstrap over route schedules | [`gap.py`](src/delhivery/gap.py) |
| **Find the drivers** | Mixed model with crossed origin, destination and corridor effects. A custom sparse REML solver fits about 5,800 effects in seconds and is checked against statsmodels | [`mixed.py`](src/delhivery/mixed.py), [`drivers.py`](src/delhivery/drivers.py) |
| **Rank places** | Estimates shrunk toward average, flagged only at 90% probability of being 20%+ worse, then checked on the held-out week | [`ranking.py`](src/delhivery/ranking.py) |
| **Correct the estimate** | Four corrections compared with the raw routing estimate, trained on the first 15 days and tested on the last 7 | [`forecast.py`](src/delhivery/forecast.py) |

## Run it

```bash
pip install -r requirements.txt
python run_all.py     # rebuilds every table and figure from the committed data, offline, in about a minute
pytest -q             # 16 tests: time parts add up, solver against statsmodels, ranking on synthetic data
```

`python scripts/build_report.py` renders the PDF. It also needs pandoc and WeasyPrint.

## Limits

The data has no promised delivery time, so this measures time beyond a routing estimate, not late deliveries. It covers three weeks in 2018 and has no weather, traffic, load or cost data, so the findings are patterns to investigate and not proven causes. [Section 8 of the report](docs/REPORT.md#8-limits) has the full list.

## Background

This began as an R coursework project in 2023, kept in [`legacy/`](legacy/). The rebuild replaces its unpaired t-test and circular regression, and fixes a unit bug that affected 16% of trips. [Section 7 of the report](docs/REPORT.md#7-what-changed-from-the-2023-version) lists every change.

**Data:** the public Delhivery trip dataset, September to October 2018, stored compressed in [`data/`](data/).
