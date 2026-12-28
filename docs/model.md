# How the model works

This document explains how the project estimates the effect of WTA's June 2026
route changes on Western Washington University (WWU) students: why there is a
model, what goes in, what each step does, what it assumes and what comes out.

The findings are in the [README](../README.md). The main case of each step is
described first; the tests change one assumption at a time.

## Why use a model?

The question is: **which student areas gained or lost bus access to WWU at class
times after June 14, 2026?**

WTA's schedules show when each bus stops, but they cannot answer this alone:

- More trips at a stop do not always mean a shorter trip to class.
- A change matters more where many students live.
- A bus that is on time does not help if it is full.

I found no public data that would answer the question directly. The model fills
four gaps:

| Missing data | What the model uses instead |
|---|---|
| Where WWU students live | Census counts of all college students, housing, and the size and ages of each college |
| Each student's class times | Random schedules that match the enrollment of every class |
| How each student travels | A rule based on the travel time of each option |
| How many people are on each bus | A simulation that loads students onto the scheduled buses |

The model is for comparing two schedules under the same conditions. It is not a
forecast of ridership, and it does not say which schedule is better overall.

## Overview

```mermaid
flowchart TD
  gtfs["WTA schedules"] --> stops["Step 1: Compare service at each stop"]
  census["Census counts and housing"] --> homes["Step 2: Estimate where students live"]
  colleges["College sizes and ages"] --> homes
  gtfs --> times["Step 3: Find trip times to class"]
  streets["OpenStreetMap streets"] --> times
  classes["WWU class schedule"] --> times
  homes --> times
  homes --> buses["Step 4: Load the buses"]
  classes --> buses
  times -->|"same bus and street network"| buses
```

| Step | Question | Script |
|---|---|---|
| Prepare | Get and check the data | [`data_prep/prep_data.R`](../data_prep/prep_data.R) |
| 1 | Which stops gained or lost trips? | [`analysis/run_stop_change.R`](../analysis/run_stop_change.R) |
| 2 | Where do WWU students live? | [`analysis/run_student_allocation.R`](../analysis/run_student_allocation.R) |
| 3 | How early must they leave for class? | [`analysis/run_campus_access.R`](../analysis/run_campus_access.R) |
| 4 | When are the buses too full? | [`analysis/run_bus_capacity.R`](../analysis/run_bus_capacity.R) |

Two choices apply to every step:

- **The dates are April 15 and October 14, 2026.** Both are ordinary Wednesdays
  with WWU in session. The baseline is spring 2026, not fall 2025, because four
  stops on Electric Ave closed in February, before the change.
- **Only the buses change.** Student homes, class times and the number of riders
  are the same on both dates. A difference in the results can then come only
  from the schedules.

## Sources

| Data | Used for | Source and date |
|---|---|---|
| Bus schedules (GTFS) | Steps 1, 3 and 4 | [WTA](https://github.com/whatcomtrans/publicwtadata), through the [Mobility Database](https://mobilitydatabase.org/feeds/gtfs/mdb-284). Four files, September 2025 to February 2027 |
| Class schedule: times, buildings and enrollment | Steps 3 and 4 | [WWU Browse Classes](https://registration.banner.wwu.edu/StudentRegistrationSsb/ssb/term/termSelection?mode=search), December 2026. Instructor names are not kept |
| College students by home area | Step 2 | American Community Survey (ACS) 2020-2024, table B14007 |
| Students per household, by household type | Step 2 | ACS 2020-2024 person records (PUMS), areas 27301 and 27302 |
| Households by age of householder, renting or owning | Step 2 | 2020 Census, table H13 |
| People in student housing | Step 2 | 2020 Census, table P18 |
| Population centers of block groups | Steps 2, 3 and 4 | 2020 Census |
| College size, ages and location | Step 2 | IPEDS, through the [Urban Institute](https://educationdata.urban.org/). Ages are the mean of fall 2021 and fall 2023 |
| Students who live with parents, by type of college | Step 2 | NPSAS 2016, from an [AACC brief](https://files.eric.ed.gov/fulltext/ED606186.pdf) |
| Roads | Step 2 and maps | Census TIGER/Line 2024 |
| Streets, paths and class buildings | Steps 3 and 4 | [OpenStreetMap](https://www.openstreetmap.org/copyright), through [Geofabrik](https://download.geofabrik.de/north-america/us/washington.html), December 27, 2026 |
| Payment and cost per ride | Likely number of riders in step 4 | [WWU statement](https://transportation.wwu.edu/wwu-statement-potential-whatcom-transportation-wta-authority-rate-increases), December 2025 |
| Reasons for the change, and extra shuttles | Context | [WTA](https://engage.ridewta.com/changes) |

A block group is a small Census area. Whatcom County has 129.

## Process

### 1. Compare service at each stop

**Why:** it shows what WTA changed, before any modeling. This step only counts.

1. Load the schedules into a SQLite database. The [schema](../sql/schema.sql)
   rejects duplicate or missing records.
2. Count the trips that riders can board at each stop on each date, with a
   [SQL query](../sql/stop_service.sql). The last stop of a trip and drop-off
   only stops do not count.
3. Match the stops of the two dates. A closed stop and a new stop count as one
   moved stop if each is the other's nearest and they are at most 150 m apart.

### 2. Estimate where WWU students live

**Why:** the Census counts college students by area, but does not say which
college they attend. The counts are also weak: in about 90% of the block groups
with students, the margin of error is more than half of the count.

1. **Predict the students in each area** from its households. County rates give
   the students per household for 12 types, by age of householder and by renting
   or owning. Student housing is added separately.
2. **Blend the prediction with the Census count.** This is a Fay-Herriot small
   area model. Areas with less certain counts depend more on the prediction. On
   average, the Census count gets 56% of the weight.
3. **Correct for age.** Students under 25 are scaled to the number that the
   colleges report, because the Census missed many of them in 2020.
4. **Assign students to colleges.** Students in student housing go to the
   nearest college. The others go through a doubly constrained gravity model:
   closer colleges get more students, every area keeps its students, and every
   college gets its real size. Distance is by road.

The result is 14,838 WWU students, of whom about 3,000 live in student housing.
Students aged 25 or older who do not fit in a local college are left out.

### 3. Find trip times to class

**Why:** a student cares about when to leave home, not about trips at a stop.

1. **Count class starts.** Only in-person classes with a time, on the main
   campus, count. The destination is the center of 26 class buildings, weighted
   by enrollment.
2. **Join trips on the same bus.** WTA often ends a trip and starts the next one
   with the same bus at the same stop. Riders can stay on, but routing software
   sees a missed transfer. Trips are joined if the gap is at most 3 minutes.
3. **Find the fastest trip** from each block group for every departure minute,
   with `r5r`. Students can also walk all the way, up to the walking limit.
4. **Calculate the lead time:** the class start minus the last time to leave
   home. It is the average for arrivals from 0 to 15 minutes before class. With
   an hourly bus, being one minute late can mean leaving an hour earlier, and
   the average stops one such minute from deciding the result.
5. **Average over students and class starts,** weighted by enrollment.

### 4. Load the buses

**Why:** step 3 assumes that every bus has room. WTA says that class times at
WWU cause spikes in demand that overburden its routes.

1. **Find each student's first class.** Simulated students get random classes
   that do not overlap, until every class has its real enrollment. Each student
   makes one trip a day, to the first class. On Wednesday, about 13,600 of the
   14,838 students have a class.
2. **Split the students between walking, the bus and driving.** This is a logit
   model: an option that takes longer is less likely. Weights are then set so
   that the totals match a chosen number of bus riders and drivers. The model
   therefore decides *where* the riders live, not *how many* there are.
3. **Plan each rider's trip.** Riders take the last bus that is on time, with
   transfers if needed. When they choose a stop, one minute of walking counts as
   much as two minutes of waiting or riding. Nobody waits at a campus stop.
4. **Run the buses in time order.** Riders who came to the stop first board
   first. When a bus reaches its limit, the others are passed up. They then take
   the next bus or walk, whichever is faster, and can be passed up again.
5. **Repeat** for 500 to 6,000 riders a day, because the real number is not
   public.

The example day in the figures has 3,000 riders. About 7,200 other students walk
or bike, and 3,400 drive.

#### Likely number of riders

WWU pays WTA $600,000 a year, at 40 to 50 cents a ride. The other values are my
judgment.

| | Low | High |
|---|---:|---:|
| Rides per year | 1,200,000 | 1,500,000 |
| Share on class days | 75% | 90% |
| Class days per year | 150 | 150 |
| Share toward campus, not home | 50% | 50% |
| Boardings per trip | 1.15 | 1.10 |
| Share of trips that are to campus | 75% | 90% |
| **Student trips to campus per class day** | **about 2,000** | **about 3,700** |

## Assumptions

"Data" means that the value comes from a source above. "Judgment" means that I
chose it, because I found no data.

### Student homes

| Assumption | Value | Basis | Tested |
|---|---|---|---|
| Effect of distance on college choice | Falls 15% per km of road (decay 0.16) | Judgment | Half, double, and another shape |
| Odds of living with parents, two-year college students compared with WWU | 1.85 times | Data (national) | 1 and 7.4 times |
| All WWU students live in Whatcom County | | Judgment | No |
| Homes are at the population center of the block group | | Judgment | No |

### Trip times

| Assumption | Value | Basis | Tested |
|---|---|---|---|
| Longest walk to a stop, from a stop, or all the way | 30 minutes | Judgment | 20 and 45 minutes |
| Walking speed | 4.8 km per hour, without hills | Judgment | No |
| Arrival on campus | 0 to 15 minutes before class | Judgment | Exactly on time; 0 to 59 minutes |
| Destination | Center of the class buildings | Data | Old Main (north); Academic Instructional Center West (south) |
| Class times | Fall 2026 on both dates | Data | Spring 2026 |
| Buses run on time | | Judgment | No |

### Full buses

| Assumption | Value | Basis | Tested |
|---|---|---|---|
| Riders per bus | 60, seated and standing | Judgment | 45 |
| Riders per day | 500 to 6,000; likely 2,000 to 3,700 | Data and judgment | Full range |
| Students who drive | 25% | Judgment | 15% and 35% |
| Effect of travel time | 10 more minutes makes an option 2.7 times less likely | Judgment | Half and 1.5 times as strong |
| Everyone within this walk of campus walks | 10 minutes | Judgment | 15 minutes |
| Trips per student | One per day, to the first class | Judgment | No |
| Class days | No preference for classes on the same days | Judgment | Strong preference |
| Arrival at the stop | 3 minutes before the bus | Judgment | 8 minutes |
| Transfers | At stops within 250 m | Judgment | No |
| Choice of stop | One minute of walking counts as two minutes of other travel | Judgment | Counts as one |
| Other passengers | Not counted | No data | In part, by the 45 test |
| Extra shuttles for route 190 | Not counted, unless they are in the schedule | No data | In part, by adding buses |
| Riders do not change plans because buses are full | | Judgment | Yes |

## How much do the assumptions matter?

**Student homes.** The number of WWU students by road distance from campus:

| Distance | Main case | Range over 6 versions |
|---|---:|---:|
| Under 3 km | 8,198 | 7,911 to 8,616 |
| 3 to 6 km | 2,814 | 2,673 to 3,006 |
| 6 to 12 km | 1,484 | 1,264 to 1,591 |
| Over 12 km | 2,342 | 1,915 to 2,638 |

**Trip times.** The average lead time changes by -0.5 minutes in the main case.
Over all 14 versions, the change is between -1.0 and +0.6 minutes. The only
versions with longer trips use one end of campus as the destination.

**Full buses.** Share of riders passed up at least once, with 3,000 riders:

| Version | Before | After |
|---|---:|---:|
| **Main case** | **6.5%** | **17.1%** |
| Room for 45 riders | 13.3% | 23.5% |
| Students prefer classes on the same days | 7.8% | 19.9% |
| 15% of students drive | 12.7% | 22.9% |
| 35% of students drive | 4.9% | 13.6% |
| 41% of students in every area have no car | 9.2% | 22.7% |
| Everyone within a 15-minute walk walks | 6.4% | 16.1% |
| Travel time matters less | 5.8% | 16.5% |
| Travel time matters more | 7.4% | 17.6% |
| Riders arrive up to 30 minutes early | 4.0% | 12.0% |
| Riders wait 8 minutes at the stop | 8.1% | 17.5% |
| Riders take the latest bus from any stop | 8.5% | 19.9% |
| Riders avoid buses that are often full | 3.9% | 10.6% |

The size changes with the assumptions, but the direction does not: more riders
are passed up after the change in every version.

## Checks

- **Database:** the schema stops the load if a record is duplicated or points to
  a missing one. The dates are checked against WWU's calendar.
- **Student totals:** each college keeps its size, and each area keeps its
  students.
- **Simulated schedules:** every class has its exact enrollment, and no student
  has two classes at once. Other random seeds change the number of first classes
  at 10:00 by about 1%.
- **Bus model against `r5r`:** with unlimited room and the same rules, 98% of
  the lead times are within 3 minutes of `r5r`. One model finds a trip and the
  other does not in 8 of 3,096 cases on each date.
- **Repeat runs:** steps 3 and 4 give identical tables when they run again.

The scripts for the last three checks are not in the repository.

## Outputs

All tables are in [`output/tables`](../output/tables), and all figures are in
[`output/figures`](../output/figures).

| Step | File | Contents |
|---|---|---|
| 1 | `stop_change.csv` | Trips, hours and routes at each stop, before and after |
| 1 | `stop_change_map.png` | Map of the change |
| 2 | `wwu_students_tract.csv` | Estimated WWU students by tract, with the range |
| 2 | `wwu_before_after_map.png` | The estimate with and without housing data |
| 2 | `college_students_map.png`, `college_students_distance.png` | Census counts and estimates for each college |
| 3 | `campus_access_summary.csv` | Average lead times for each version |
| 3 | `campus_access_class_start.csv` | The same, by class start |
| 3 | `campus_access_block_group.csv` | The same, by home area |
| 3 | `campus_access_change.png` | Map of the change |
| 4 | `bus_capacity_summary.csv` | Riders passed up, late and walking, for each version and number of riders |
| 4 | `bus_capacity_class_start.csv` | The same for the example day, by class start |
| 4 | `bus_capacity_stops.csv` | Riders passed up at each stop on the example day |
| 4 | `bus_capacity_extra_buses.csv` | The effect of adding 1 to 6 buses |
| 4 | `bus_capacity_direct_buses.csv` | Direct buses to campus per hour, 8:00 to 17:00 |
| 4 | `class_days.csv` | Class seats and students on campus, by weekday |
| 4 | `travel_modes_block_group.csv` | Minutes and students for each way to travel, by home area |
| 4 | `bus_capacity.png`, `travel_modes.png` | Riders passed up; how students travel by distance |

Steps 1 to 3 also save GeoPackage files for ArcGIS. They are not in the
repository, but the scripts make them.

Important columns:

| Column | Meaning |
|---|---|
| `lead_before`, `lead_after` | Minutes from leaving home to the class start |
| `shorter_pct`, `longer_pct` | Share of class trips that changed by 5 minutes or more |
| `no_trip_before_pct`, `no_trip_after_pct` | Share of class trips without a way to arrive in time |
| `passed_up_pct` | Share of riders whom at least one full bus left behind |
| `late_pct` | Share of riders who arrive after the class starts |
| `walked_pct` | Share of riders who walked to campus after a full bus left them behind |
| `wwu_low`, `wwu_high` | Range over the 6 versions, without survey error |

## Limits

- **The results are not observed.** No step was checked against real ridership,
  because I found no public counts by stop or by trip.
- **The number of drivers and riders is uncertain.** It changes the share of
  riders passed up more than most other assumptions.
- **Small areas are uncertain.** Do not use the results for a single block
  group.
- **Only one Wednesday in each period is compared,** and only trips to campus.
- **The October schedule includes smaller changes from September.** The model
  does not separate them from June's.
- **Point Roberts and Lummi Island** have approximate road distances, and no
  usable trip to campus in the model.
- **Do not use the model to describe students on the Lummi Reservation.** It
  does not know that Northwest Indian College is a tribal college.

### What would improve it most

1. WTA passenger counts by trip and stop, mainly at Bellingham Station from 9:00
   to 10:00
2. WWU's survey of how students travel to campus
3. The number of WWU students by ZIP code
4. The schedule of the extra shuttles

## Methods used

- Conway, Byrd and van der Linden (2017).
  [Evidence-based transit and land use sketch planning](https://doi.org/10.3141/2653-06).
  The routing engine, R5.
- Fay and Herriot (1979).
  [Estimates of income for small places](https://doi.org/10.1080/01621459.1979.10482505).
  The small area model in step 2.
- Pereira and others (2021).
  [r5r: Rapid realistic routing on multimodal transport networks](https://doi.org/10.32866/001c.21262).
  The R package for steps 3 and 4.
- Wilson (1971).
  [A family of spatial interaction models](https://doi.org/10.1068/a030001).
  The gravity model in step 2.
