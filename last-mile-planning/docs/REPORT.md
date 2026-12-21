---
title: "Planning couriers for the last mile"
subtitle: "Volume forecasts, staffing and driver supply from 4.5 million deliveries"
date: "December 2026"
---

## 1. Summary

This report uses deliveries from four Chinese cities, May to October 2022, to answer three weekly planning questions: how many packages will each region get, how many couriers does that take, and how many new couriers must join. Everything was tested on six weeks (20 September to 31 October) that were not used to choose any setting.

- **A better forecast cuts error by about a quarter.** Average error per region and day is 16.7% for a plan made once a week, against 21.7% for repeating last week. Updating the plan each evening brings it to 13.3%.
- **The same coverage takes 13% fewer courier-days** (95% interval 9.8% to 15.2%) with the forecast and a shared pool of floating couriers. The forecast alone gives 9.3%.
- **Surge days remain hard.** On days when a city's volume jumps by 20% or more, the weekly plan misses by 27%, against 8% on other days.
- **Workload is uneven between neighbours.** 27 regions look stretched and 28 have slack. Ten of the 27 planning zones contain both.
- **Turnover drives recruiting.** Between 8% and 16% of regular couriers are no longer working four weeks later.

**Recommended steps**

1. Plan from the forecast, and update it every evening. This is the largest gain and needs no change to how couriers work.
2. Even out workload inside the ten zones that have both a stretched and a slack region, starting with Shanghai 5, Hangzhou 7 and Hangzhou 8.
3. Pilot floaters in one or two zones before relying on them. Couriers almost never change region today, so their output in a new region is unknown.
4. Put known promotions into the plan by hand, using the volume inputs in the Excel planner. The forecast cannot see them coming.
5. Recruit about 35 couriers in Shanghai and 34 in Hangzhou over the next four weeks if volume holds.

## 2. Data

The source is LaDe-D, an open dataset of last-mile deliveries published by Cainiao. It has 4,514,661 deliveries over 230,315 courier-days in 172 regions of five cities. SQL reduces it to one row per region and day, plus small tables on courier retention.

![Packages per day by city](../figures/volume.png)

Four features of the data shaped the analysis:

- **Shanghai's lockdown** ended on 1 June, so earlier weeks there say little about normal demand. The machine learning model trains on forecasts made from mid-June onward.
- **Chongqing jumps on 13 October.** Packages rise 75% overnight and packages per courier go from 13 to 21, while the number of couriers rises only 8% and their hours barely change. That looks like more packages being recorded, not couriers suddenly working 60% faster. Chongqing's normal load uses only days after the jump, and the main staffing result leaves the city out.
- **Jilin** is dropped. It has four regions and 0.7% of packages, and it fades out during October.
- **It is a sample.** Counts show patterns and ratios, not the size of a full city fleet.

## 3. How many packages next week?

Five methods forecast each region one to seven days ahead. Each forecast uses only data available on the day it was made. The settings and the final method were chosen on six earlier weeks (9 August to 19 September).

| Method | Weekly plan | Next-day update |
|---|---:|---:|
| Same day last week | 21.7% | 21.7% |
| Average of last 7 days | 17.8% | 15.5% |
| Smoothed level x weekday pattern | 16.5% | 13.6% |
| Gradient boosting | 17.8% | 14.0% |
| **Blend of the last two (chosen)** | **16.7%** | **13.3%** |

*Average error per region and day on the test weeks: total absolute error divided by total packages.*

The blend was chosen on the earlier weeks and is reported as chosen, although simple smoothing did slightly better on the weekly plan in the test. The practical lesson is that **smoothing plus a weekday pattern gets most of the gain**, and machine learning adds little.

Errors partly cancel when regions are added up. At city level the daily error is 11.3% for the weekly plan and 8.7% with daily updates, against 15.0% for repeating last week. The weekly plan runs 5.4% low overall, or 3.3% low without Chongqing's jump.

![Weekly plan against actual volume, with the 80% range from earlier forecast errors](../figures/forecast_track.png)

**Where it fails.** On 19 of the 168 city-days in the test, volume was at least 20% above the previous week's average. The weekly plan missed by 27.0% on those days and 8.3% on the rest. The 80% range, built from past errors, contained 82% of actual days.

## 4. How many couriers does that take?

Each region has a **normal load**: its packages per courier-day over the last 28 days. Dividing the forecast by it gives the couriers needed. A package is **covered** if the planned couriers could deliver it at that load. Uncovered packages usually still get delivered, by couriers working longer.

Three ways of planning are compared at the same 97% coverage:

| Plan | Courier-days vs repeating last week | 95% interval |
|---|---:|---:|
| Repeat last week, each region holds spare couriers | baseline | |
| Forecast, each region holds spare couriers | -9.3% | -6.2% to -12.1% |
| Forecast, plus floaters shared across a zone | -13.0% | -9.8% to -15.2% |
| *With daily updates:* forecast, spare couriers | -13.8% | -9.3% to -17.6% |
| *With daily updates:* forecast, floaters | -16.1% | -11.5% to -19.8% |

*Shanghai, Hangzhou and Yantai, weekly plan unless stated. Intervals resample whole days. Including Chongqing gives 10.5% and 13.5% for the two weekly plans.*

![Extra couriers needed at each level of coverage](../figures/staffing_frontier.png)

**Floaters** are couriers not tied to one region. Each of the 27 zones groups 4 to 8 nearby regions and sends floaters to whichever regions run over that day. One region's quiet day then offsets another's busy one, so fewer spare couriers are needed.

**A rule set in advance.** The table finds each plan's cost at exactly 97% coverage after the fact. A real planner must set the buffer beforehand. On the six earlier weeks, floaters equal to 12% of region couriers were just enough for 97%. Applied to the test weeks, that rule covered 96.7%, with about 120 floaters a day across three cities.

**What the floater result depends on.** It assumes a floater delivers 85% of a normal load and is sent where needed once the day's volume is known. Neither can be checked here: couriers worked in more than one region on only 0.16% of courier-days. That is why a pilot comes before a rollout.

## 5. Which regions need attention?

A region is **stretched** if it is in the top third of its city for both packages per courier and hours per courier over the last 28 days. It has **slack** if it is in the bottom third for both.

![Workload and hours by region](../figures/region_pressure.png)

- 27 regions are stretched, 28 have slack and 102 are typical.
- Ten zones have at least one of each, so couriers could be rebalanced between neighbours.
- The labels are fairly stable. Of 24 regions stretched in the previous 28 days, 12 still were and none had moved to slack. Of 30 with slack, 20 still had it.

Some of the most stretched regions have only one to three couriers a day, such as Chongqing 134 and Chongqing 145. There a single absence matters more than the average load.

These labels show where to look, not why. Building density, distance and working patterns could all explain a high load.

## 6. How many couriers must join?

Regular couriers are those who worked at least three days in a week. This is how many were still working later, averaged over the last 12 weeks:

| City | After 1 week | After 4 weeks | After 8 weeks |
|---|---:|---:|---:|
| Shanghai | 94% | 84% | 73% |
| Hangzhou | 97% | 88% | 80% |
| Chongqing | 95% | 88% | 81% |
| Yantai | 97% | 92% | 84% |

Applying this to the current roster gives the joiners needed to staff next week's volume four weeks from now:

| City | Couriers needed | Regulars now | Expected to leave | Joiners needed |
|---|---:|---:|---:|---:|
| Shanghai | 598 | 669 | 106 | 35 |
| Hangzhou | 555 | 591 | 70 | 34 |
| Yantai | 99 | 103 | 9 | 5 |
| Chongqing (provisional) | 829 | 715 | 87 | 201 |

Without turnover, Shanghai, Hangzhou and Yantai would need no recruiting at all. Chongqing's number should not be acted on until the October jump is explained.

"Not working" means the courier no longer appears in the sample. Some may have moved to routes outside it, so real turnover could be lower.

## 7. Tools

**Excel planner** (`results/staffing_planner.xlsx`). Next week's forecast feeds live formulas for couriers by region, floaters by zone and joiners by city. Yellow cells change volume, buffers, floater share and retention. For example, a 15% promotion in Shanghai updates every sheet.

**Dashboard** (`dashboard/index.html`). One page with volume against forecast, workload, delivery speed, next week's plan, driver supply and the regions to look at. It filters by city and period and works offline.

**Checks.** 21 automated tests cover the data tables, the staffing rules on worked examples and the retention arithmetic. One replaces everything after the forecast date with random numbers and confirms the forecast does not change. Another recomputes all 2,361 workbook formulas with a separate engine and compares them with the Python results.

## 8. Limits

- **Sample of deliveries.** Courier counts are not real fleet sizes.
- **Six test weeks in one season.** Autumn 2022 included rising volume and several surges. Savings in a steadier period could be smaller.
- **Simple baseline.** The comparison is with repeating last week. A planner who already adjusts by judgement would save less.
- **No costs.** Savings are in courier-days, not money. Floaters may cost more per day.
- **No sign-up, complaint or absence data.** Joiners needed is a target, not a forecast of recruiting. Couriers are assumed to turn up as planned.
- **No promised delivery times.** Delivery within four hours is reported as a speed measure, not as on-time performance.
- **Normal load reflects current practice.** It does not show what a safe or efficient load would be.
- **Chongqing.** The recording change is inferred from the numbers and has not been confirmed with the data owner.

## 9. Source

LaDe-D, Cainiao, [huggingface.co/datasets/Cainiao-AI/LaDe-D](https://huggingface.co/datasets/Cainiao-AI/LaDe-D), listed under Apache 2.0. The repository contains summary tables derived from it, with no package or courier records. The exact version used is fixed in `scripts/build_tables.py`.
