# Last-mile staffing planner

**How many packages will each delivery region get next week, how many couriers does that take, and how many new couriers must join?** I built a forecast, a staffing model, an Excel planner and a dashboard from 4.5 million real deliveries, then tested the plan on six weeks it had not seen.

📄 **[Full report (PDF)](docs/REPORT.pdf)** · 📝 **[Report in Markdown](docs/REPORT.md)** · 📗 **[Excel planner](results/staffing_planner.xlsx)** · 📊 **[Dashboard](dashboard/index.html)** (download and open in a browser)

![Dashboard](figures/dashboard.png)

## In 30 seconds

| Finding | Evidence |
|---|---|
| **Forecast error falls by about a quarter** | Average error per region and day is 16.7% for a weekly plan, against 21.7% for repeating last week. Updating daily brings it to 13.3% |
| **The same coverage takes 13% fewer courier-days** | Compared with repeating last week at 97% coverage. 95% interval 9.8% to 15.2%. Three cities, six test weeks |
| **Most of that comes from the forecast** | The forecast alone saves 9.3%. Shared floaters add the rest, if couriers can switch regions |
| **Surge days are the weak spot** | Error is 27% on days when volume jumps 20% or more, against 8% on other days |
| **Couriers are uneven inside the same zone** | 10 of 27 zones hold both a stretched region and a slack one |
| **8% to 16% of regular couriers are gone after four weeks** | Shanghai needs about 35 joiners and Hangzhou 34 just to staff next week's volume a month from now |

![Couriers needed for each level of coverage](figures/staffing_frontier.png)

## The Excel planner

Change a yellow cell, such as Shanghai's volume +15%, and the couriers, floaters and joiners update. It has 2,361 formulas and no macros. The tests recompute every one with a separate engine and compare it with the Python result.

| Sheet | What it shows |
|---|---|
| Inputs | Volume change by city, extra buffer, floater share, roster and retention |
| Forecast, Couriers, Floaters | Next week by region, zone and day |
| City plan | Totals by city, and joiners needed in four weeks |
| Forecast check | How the last six weekly plans compared with actual volume |

## How it works

| Step | What happens | Where |
|---|---|---|
| **Summarise** | DuckDB SQL turns 4.5 million delivery rows into five small tables | [`sql/`](sql/) |
| **Forecast** | Five methods compared week by week, using only what was known at the time. Settings were chosen on six earlier weeks | [`forecast.py`](src/lastmile/forecast.py) |
| **Staff** | Packages become couriers through each region's normal load. Region buffers are compared with floaters shared by 4 to 8 nearby regions | [`staffing.py`](src/lastmile/staffing.py) |
| **Supply** | Four-week retention gives the number of joiners needed | [`supply.py`](src/lastmile/supply.py) |
| **Deliver** | Excel planner and a self-contained dashboard | [`planner.py`](src/lastmile/planner.py), [`dashboard.py`](src/lastmile/dashboard.py) |

## Run it

```bash
pip install -r requirements.txt
python run_all.py     # rebuilds every result from the committed tables, offline, in under a minute
pytest -q             # 21 tests, including no use of future data and the workbook formulas
```

`python scripts/build_tables.py --clean` rebuilds the tables from the source data (a 290 MB download, deleted afterwards). `python scripts/build_report.py` renders the PDF and also needs pandoc and WeasyPrint.

## Limits

The data is a sample of deliveries, so the counts are not full city fleets. It has no costs, sign-ups or promised delivery times. "Covered" means a normal workload would have been enough, not that uncovered packages went undelivered. The floater result assumes couriers can switch regions at 85% of normal output, which the data cannot confirm. Chongqing is left out of the staffing result because its packages per courier jumped overnight in October. [Section 8 of the report](docs/REPORT.md#8-limits) has the full list.

**Data:** [LaDe-D](https://huggingface.co/datasets/Cainiao-AI/LaDe-D) by Cainiao, listed as Apache 2.0, May to October 2022. [`data/`](data/) holds summary tables made from it, with no package or courier records.
