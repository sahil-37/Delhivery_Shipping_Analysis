---
title: "What drives delivery delay at Delhivery?"
subtitle: "Where 150,000 trip-hours went, and which hubs and corridors to look at first"
date: "December 2026"
---

## 1. Summary

Delhivery is one of India's largest parcel carriers. This report uses 14,817 of its trips from 12 September to 3 October 2018 to ask where time is lost and which places lose more than they should.

- **A typical trip drives for 2.1 times the routing estimate** (95% interval 2.07 to 2.14). It is so consistent, with 99% of trips over, that much of the gap reflects an optimistic estimate and not poor driving.
- **Waiting matters as much as slow driving.** Vehicles spent 47,000 hours waiting during or between legs, against 48,300 hours of driving beyond the estimate. A further 14,700 hours passed between a trip being created and its first leg opening.
- **Place matters more than vehicle type.** Specific hubs and corridors explain 52% of the variation in driving time. Length, route type, hour, region and hub type together explain 16%.
- **97 places stand out as reliably slow.** They were picked using the first 15 days only. Among those with enough traffic to check in the following week, 80% to 94% were still at least 20% worse than comparable places.
- **Bringing those places to a typical level would save up to about 1,400 trip-hours a week,** or 3.5% of all trip time in the held-out week.
- **A corrected estimate cuts driving-time error by two-thirds,** from 108 to 36 minutes per leg on the held-out week.

**Recommended first steps:** review departures at Hubli and Aluva; review unloading at Hyderabad Shamshabad, Warangal and Kolkata Dankuni; review both at Rampur; check the roads and the estimates into Muzaffarpur; and replace the raw routing estimate with a corridor-corrected one when planning.

## 2. Data

Each raw row is a GPS checkpoint on a leg, meaning one hub-to-hub movement. There are 144,867 checkpoints, which make up 26,369 legs, 14,817 trips, 1,657 hubs and 2,783 corridors (ordered hub pairs).

**Splitting each leg into three parts.** The recorded driving time counts backwards from arrival. Adding it to the checkpoint's clock time therefore gives the arrival time, and every checkpoint on a leg agrees on that arrival to within one minute. This splits each leg into:

| Part | From | To |
|---|---|---|
| Wait before departure | Leg opened at the origin hub | First moving checkpoint |
| Driving | First moving checkpoint | Arrival, including any stops on the way |
| Wait after arrival | Arrival | Leg closed at the destination hub |

The split shows *which hub* a delay belongs to, which total trip time cannot.

**Known data issues.** 146 legs have no name for one of their hubs; they are kept and grouped as "Unknown". 47 legs imply speeds above 100 km/h, which is unlikely for trucks. They are kept too, and section 4 checks that extreme legs do not drive the results.

## 3. How big is the gap, and where does the time go?

![Where all trip hours went. Orange bars are waiting.](../figures/time_budget.png)

The routing estimate covers only 27% of total trip time. Driving beyond it takes 32%, and waiting takes the other 41%.

![Driving time compared with the estimate, by trip.](../figures/ratio_distribution.png)

Each trip is compared with its own estimate. Intervals resample whole route schedules, because trips on the same daily schedule are not independent.

| | Trips | Median ratio (95% interval) | Median extra minutes (95% interval) | Trips over estimate |
|---|---|---|---|---|
| All trips | 14,817 | 2.10 (2.07 to 2.14) | 81 (74 to 88) | 99.3% |
| Carting | 8,908 | 2.24 (2.18 to 2.30) | 43 (41 to 46) | 99.2% |
| Full truckload | 5,909 | 2.00 (1.96 to 2.03) | 212 (192 to 236) | 99.5% |

A significance test adds nothing here. The p-value is effectively zero and the matched-pairs effect size is 0.998 out of 1. What matters is the size of the gap and where it comes from.

## 4. What drives it?

Three models, one for each part of a leg, estimate the effect of leg length, route type, start hour, weekend, region, hub type and position in the trip. Each model also estimates a separate effect for every origin hub, destination hub and corridor.

![How much each group of factors explains.](../figures/variance_shares.png)

**Driving time**

- **Region:** compared with the South, legs starting in the Northeast take about 47% longer relative to the estimate, and legs starting in the East about 31% longer.
- **Hour:** legs that start between 16:00 and midnight run about 15% faster than those starting just after midnight. In a simpler model without hub effects the difference is 6% to 7%, so the direction is firmer than the size.
- **Route type:** the raw gap between carting and full truckload (2.24 against 2.00) mostly disappears. For similar legs, full truckload is about 5% faster, and the simpler model finds no difference. Carting looks slower mainly because of where it runs and how short its legs are.

**Waiting**

- **Type of hub:** compared with hubs coded D in their names, those coded H wait about five times as long before departure, and those coded HB about four times as long. This is partly by design, since large hubs appear to sort and consolidate loads.
- **Time of day:** waits before departure are about 26% longer for legs opened between 12:00 and 20:00.

Percentages for waits apply to the wait plus five minutes. The offset is needed because some waits are zero.

**Can the models be trusted?**

- **Outliers:** residuals have heavier tails than a normal distribution, especially for driving time (chart below). About 1% to 2% of legs lie more than three standard deviations out, so the intervals above are approximate.
- **Modelling choices:** dropping the most extreme 2% of legs, or changing the five-minute offset to 1 or 15, leaves hub and corridor rankings almost the same (rank correlations 0.98 to 0.99).
- **New data:** section 5 tests the rankings on a week the models have not seen. This is the check that matters most.

![Residuals against a normal distribution. Points on the line would be a perfect match.](../figures/residual_checks.png)

## 5. Which places are reliably worse?

A place is flagged when there is at least a 90% probability that it is 20% or more worse than comparable places. It also needs at least 10 legs in the training period (12 to 26 September). Estimates for places with little data are pulled toward average, so a few bad days are not enough to be flagged.

| | Flagged | Enough traffic to check | Still 20%+ worse in the held-out week | Same test, places not flagged | Hours at stake per week |
|---|---|---|---|---|---|
| Origin hubs (wait before departure) | 16 of 589 | 10 | 80% | 37% | 383 |
| Destination hubs (wait after arrival) | 23 of 594 | 18 | 94% | 23% | 601 |
| Corridors (driving time) | 58 of 788 | 33 | 85% | 10% | 449 |

"Enough traffic" means at least five legs in the held-out week. "Hours at stake" is the time saved in that week if each flagged place matched similar places. It is an upper limit: closing half the gap would save about half as much.

![The largest opportunities. Blue uses the first 15 days; orange is what happened in the following week.](../figures/flagged_places.png)

**Where to look first**

| Place | Problem | Compared with similar places (90% interval) | Hours at stake per week |
|---|---|---|---|
| Hubli Adargchi | Wait before departure | +293% (189 to 434) | 106 |
| Rampur Roshan Bagh | Wait after arrival, and before departure | +262% (165 to 394), and +97% (42 to 174) | 103 |
| Hyderabad Shamshabad | Wait after arrival | +96% (59 to 142) | 77 |
| Warangal Hunter Road | Wait after arrival | +123% (52 to 228) | 73 |
| Kolkata Dankuni | Wait after arrival | +129% (78 to 196) | 68 |
| Aluva Peedika | Wait before departure | +101% (47 to 174) | 62 |
| Jaynagar to Muzaffarpur | Driving time | +224% (182 to 272) | 59 |

Five of the 58 flagged corridors end at the same Muzaffarpur hub in Bihar. That suggests a shared cause, such as local roads, congestion near the hub or a routing map that is too optimistic there.

**A network-wide change in the last week.** Waits before departure rose about 17% on average from late September. The longest waits did not change. The very short ones disappeared: the 10th percentile went from 1.6 to 6.6 minutes. That pattern fits a change in how or when vehicles are scanned better than a real slowdown. Flagged places are compared with the network in the same week, so this does not affect the rankings.

## 6. Can the estimate be corrected?

Models were trained on 12 to 26 September and tested on trips created from 27 September to 3 October.

![Average error per leg on the held-out week.](../figures/forecast_error.png)

- **One multiplier fixes more than half of the driving-time error.** Doubling the estimate, roughly, cuts it from 108 to 49 minutes.
- **Hub and corridor effects cut it further, to 36 minutes.** That is 26% below the single multiplier (95% interval 22% to 31%). Leg features alone do not beat the multiplier.
- **Gradient boosting is slightly better for driving time (33 minutes) and about equal for the whole leg.** The hub and corridor model is easier to explain, and its effects are the same kind used in section 5.
- **For the whole leg, including waiting, the error falls from 135 to 57 minutes.**

All models still predict slightly too low on average, by 7 to 11 minutes for driving time with the best two, because a few legs run extremely long.

## 7. What changed from the 2023 version

The original coursework prepared the data carefully but asked questions with obvious or circular answers. Reviewing it also turned up errors in the calculations.

| 2023 version | Problem | Now |
|---|---|---|
| Tested whether trips exceed the estimate | The answer is obvious, and it compared total time *including waiting* with driving time only | Driving compared with driving, waiting measured separately |
| Unpaired t-test | Both numbers describe the same trip | Paired comparisons with effect sizes and intervals |
| "Processing buffer" feature | R switched from minutes to hours when the first wait was an hour or more, affecting 16% of trips | Explicit minutes, with tests that the parts add up |
| Removed round trips | 1,838 trips dropped, and 369 more had several possible start or end hubs | Every trip kept |
| Regressed the estimate's time on its own distance | Circular: it describes the routing engine, not deliveries | Removed |
| Compared R² for carting and truckload | Carting covers a narrower range of distances, which lowers R² by itself | One model that adjusts for length |

## 8. Limits

- **There is no promised delivery time in the data.** This report measures time beyond a routing estimate, not late deliveries.
- **These are patterns, not proven causes.** There is no data on weather, traffic, vehicle type, load or staffing. A flagged hub may have a good reason to be slow.
- **It covers three weeks in 2018.** Festival season, monsoon and later network changes are not represented, and the data may be only part of Delhivery's network.
- **Some driving may be counted as waiting.** The first checkpoint is usually, but not always, right at the origin hub.
- **Hub type codes are not defined in the data.** They are used as labels only.
- **Hours saved are not money saved.** No cost data is available.
