# Who gained or lost bus service around WWU in 2026?

On June 14, 2026, the Whatcom Transportation Authority (WTA) reorganized bus
service around Western Washington University (WWU) in Bellingham, Washington.
This project uses WTA's published schedules to compare weekday service at every
stop before and after the change, and to estimate the effect on WWU students.

- **Service moved more than it grew.** Total weekday trips rose 2%, from 1,215
  to 1,241. Stops on northern Samish Way and Lincoln St gained the most trips
  among streets near campus, while 19 stops lost all service.
- **Trip times to class barely changed.** The average student must leave home 45
  to 46 minutes before class on both dates.
- **Some buses may be too full before 10:00 classes.** In a simulation with
  3,000 student riders a day, full buses pass up 17% of riders after the change
  and 7% before. This does not include the extra shuttles that WTA planned.

![Map of the change in weekday bus trips at each WTA stop, spring to fall 2026](output/figures/stop_change_map.png)

## What changed

The comparison uses two ordinary Wednesdays with WWU in session: April 15 and
October 14, 2026. It counts the trips that riders can board at each stop.

| Change at the stop | Stops |
|---|---:|
| No change | 746 |
| More trips | 87 |
| Fewer trips | 39 |
| Lost all trips | 19 |
| New stop | 4 |
| Drop-off only now | 1 |

- **Northern Samish Way and most of Lincoln St gained.** Stops gained up to 33
  trips on Samish Way and up to 52 on Lincoln St. Samish Way stops farther
  south did not change, and riders can no longer board at two Lincoln St stops.
- **Edgemoor and Chuckanut Dr lost service.** Eleven stops there had 11 trips
  each and now have none. WTA described the Edgemoor loop as a low-ridership
  area in its [summary of the changes](https://engage.ridewta.com/changes).
- **The campus core stayed about the same,** with 249 trips before and 252
  after. The Viking Union stop closed and a new stop opened about 130 m away.
  The analysis treats this as a move, which is inferred from the schedules.

The full results are in
[`output/tables/stop_change.csv`](output/tables/stop_change.csv).

## Where WWU students live

A bus change matters most where riders live, but I found no public data on where
WWU students live. The Census counts college students by area and does not name
their college. This project estimates the WWU share.

![Maps of estimated WWU students by block group: from Census counts only, with housing and age data added, and the change between them](output/figures/wwu_before_after_map.png)

- **About 55% of WWU students live within 3 km of campus by road,** out of
  14,838 in the estimate. About 3,000 of them live in student housing.
- **Housing data corrects unreliable counts.** One block group near Lake Whatcom
  fell from 213 estimated WWU students to 98. Its Census count has a large
  margin of error, and few young renters live there.
- **Areas far from campus are the least certain.** The estimate beyond 12 km is
  2,342 students, but it ranges from 1,915 to 2,638 under other assumptions.

These are model estimates, not counts. The results by Census tract, with
ranges, are in
[`output/tables/wwu_students_tract.csv`](output/tables/wwu_students_tract.csv).

## Getting to class

### Trip time

For each class start, this compares how long before class students must leave
home, by walking or by bus.

- **The average fell from 45.8 to 45.3 minutes.** In 14 versions of the test,
  the change was between 1.0 minute shorter and 0.6 minutes longer.
- **About 91% of students live where the change is under 2 minutes.** The
  largest change is a gain of about 8 minutes near Yew St, for about 140
  students, but it does not hold in every version.
- **About 6% of students have no usable trip on either date,** because they live
  too far from a stop or a useful bus.

### Full buses

WTA says that class times at WWU cause
[spikes in demand that overburden its routes](https://engage.ridewta.com/changes).
This simulation loads the students onto each scheduled bus, with room for 60
riders. When a bus is full, the students still at the stop take the next bus or
walk, whichever is faster.

![Chart of the share of riders passed up by full buses before and after the change, and maps of the stops where it happens](output/figures/bus_capacity.png)

| Student riders per day | Passed up, before | Passed up, after |
|---|---:|---:|
| 2,000 | 1% | 13% |
| 3,000 | 7% | 17% |
| 3,500 | 9% | 20% |

With 3,000 riders a day:

- **The problem is before 10:00 classes.** Half of those riders are passed up
  after the change, compared with 17% before.
- **Most of it is downtown.** About 80% of the riders passed up are at
  Bellingham Station or on Billy Frank Jr St. Direct buses to campus from the
  station fell from 8 to 6 per hour. They rose from 2 to 4 on northern Samish
  Way and from 3 to 5 on Lincoln St.
- **Few students are late:** 2% after the change and 1% before. Most of the
  others find another bus or walk in time.
- **A few extra buses would help.** Six more in the day cut the share passed up
  from 17% to 5%.

The share passed up is higher after the change in all 12 tests of the
assumptions. WTA planned
[extra shuttles](https://engage.ridewta.com/changes) for when route 190 is full.
If they are not in the published schedule, the real result is better than this.

**The number of riders is a rough estimate.** In December 2025, WWU said that it
[pays WTA $600,000 a year, at 40 to 50 cents a ride](https://transportation.wwu.edu/wwu-statement-potential-whatcom-transportation-wta-authority-rate-increases).
That suggests 2,000 to 3,700 student trips to campus on a class day, after
assumptions about transfers, class days and trips to other places.

The results are in the `campus_access_*.csv` and `bus_capacity_*.csv` files in
[`output/tables`](output/tables).

## How it works

This is a short version. The [model document](docs/model.md) has the reasons,
sources, assumptions, checks and outputs of each step.

### Bus service

1. **Load:** four WTA schedule feeds, in the standard GTFS format, go into one
   SQLite database. Its [schema](sql/schema.sql) rejects duplicate or missing
   records.
2. **Measure:** a [SQL query](sql/stop_service.sql) counts trips at each stop
   and finds the first and last departure. It accounts for service exceptions
   and for stops where riders cannot board.
3. **Compare:** [R code](analysis/stop_change.R) matches stops between the two
   periods, including stops that appear to have moved up to 150 m.
4. **Map:** the results are saved as a map, a CSV file and a GeoPackage for
   ArcGIS.

The baseline is spring 2026, not fall 2025, because four stops on Electric Ave
lost service in February, before the June change.

### Student homes

1. **Correct the counts:** Census counts for small areas have large margins of
   error. The [model](analysis/student_allocation.R) blends each count with a
   prediction from the age of householders, and whether they rent or own.
2. **Split by age:** each college reports its students by age. WWU students are
   mostly under 25, and many older college students in the county attend other
   colleges.
3. **Assign colleges:** a gravity model assigns students to four local colleges.
   Closer colleges get more students, by road distance. Community college
   students are more likely to live with their parents.
4. **Test the assumptions:** the model runs with six sets of assumptions, and
   the table shows the lowest and highest result for each tract.

### Trip times to class

1. **Count class times:** the class schedule gives the enrollment of each
   in-person class by start time.
2. **Find trips:** [`r5r`](https://cran.r-project.org/package=r5r) finds the
   fastest trip to campus from each Census block group, with walks of up to 30
   minutes on OpenStreetMap streets. Riders can stay on a bus that starts a new
   trip at the end of its route.
3. **Compare:** the [code](analysis/campus_access.R) finds the last time to
   leave home for each class, before and after the change. It averages arrivals
   from 0 to 15 minutes before class.

### Bus capacity

1. **Find the first class of each student:** WWU does not publish individual
   schedules. [Simulated students](analysis/student_trips.R) get random classes
   that do not overlap and that match the enrollment of every class. Each
   student makes one trip a day, to the first class.
2. **Split walk, bus and drive:** an option that takes longer is less likely.
   Students within a 10-minute walk always walk, and most students more than an
   hour away on foot drive. The
   [chart](output/figures/travel_modes.png) shows the result.
3. **Load the buses:** the [model](analysis/bus_capacity.R) runs every bus in
   time order. Students who came to the stop first board first. The same
   students ride on both dates, so only the buses change.

## Run it yourself

You need:

- A recent version of R (4.1 or later)
- A free [Census API key](https://api.census.gov/data/key_signup.html)
- Java 21 (JDK) for the trips to class, for example from
  [Eclipse Temurin](https://adoptium.net/temurin/releases/?version=21)

1. Install the packages:

   ```r
   install.packages(c(
     "cli", "data.table", "DBI", "dplyr", "ggplot2", "httr2", "igraph",
     "patchwork", "purrr", "r5r", "rJava", "rlang", "RSQLite", "sf", "tibble",
     "tidycensus", "tigris", "zip"
   ))
   ```

2. Add your key to `~/.Renviron`, then restart R:

   ```
   CENSUS_API_KEY=your_key_here
   ```

3. Run the scripts from the top folder of the repository:

   ```sh
   Rscript data_prep/prep_data.R
   Rscript analysis/run_stop_change.R
   Rscript analysis/run_student_allocation.R
   Rscript analysis/run_campus_access.R
   Rscript analysis/run_bus_capacity.R
   ```

The first script downloads the Census and college files and builds the database.
The bus schedules, class schedules and streets are already in the repository.
Files that already exist are kept, so delete one to rebuild it. The last two
scripts take about a minute each, and need 4 GB of free memory. The first time,
`r5r` also downloads its routing engine.

| Folder | Contents |
|---|---|
| `data_prep/` | Scripts that download and load the data |
| `sql/` | Database schema and the stop service query |
| `analysis/` | Service comparison, student model, trips to class, maps and charts |
| `input_data/` | Bus schedules, class schedules, streets and WWU calendar dates |
| `output/` | Results |
| `docs/` | Full explanation of the model |

## Limits

- **Schedules are not ridership.** They do not show how many people ride or
  whether buses run on time. Passenger counts and vehicle location data would
  be needed for that.
- **Each period is one weekday.** Weekends, summer and finals week are not
  compared.
- **Fall 2026 includes later changes.** WTA also made smaller changes in
  September, and this comparison does not separate them from June's.
- **Full buses are simulated, not observed.** The real number of riders, the
  share of students who drive (25% here) and the way students choose are
  assumptions. Other passengers are not counted. With room for only 45 students
  on each bus, more are passed up on both dates.
- **Only trips to campus are covered.** The trip home may give a different
  result.
- **Student homes are estimated.** The effect of distance is an assumption,
  because I found no public data to measure it. The model also assumes that
  every enrolled student lives in the county.
- **The model is weak for small groups.** It does not know that Northwest Indian
  College is a tribal college, so do not use it to describe students on the
  Lummi Reservation.

## What comes next

1. Check the simulation with WTA's passenger counts, mainly at Bellingham
   Station between 9:00 and 10:00.
2. Extend the comparison to jobs and to different population groups.

## Data sources

| Data | Source |
|---|---|
| Bus schedules, September 2025 to February 2027 | [WTA](https://github.com/whatcomtrans/publicwtadata), through the [Mobility Database](https://mobilitydatabase.org/feeds/gtfs/mdb-284) |
| Class schedules | [WWU Browse Classes](https://registration.banner.wwu.edu/StudentRegistrationSsb/ssb/term/termSelection?mode=search), without instructor names |
| College students by home area | US Census Bureau, American Community Survey 2020-2024, table B14007 |
| Students by household type | US Census Bureau, American Community Survey 2020-2024, Public Use Microdata Sample |
| Households, student housing and population centers | US Census Bureau, 2020 Census |
| College headcounts, ages and locations | US Department of Education, IPEDS, through the [Urban Institute Education Data Portal](https://educationdata.urban.org/) |
| Students who live with parents, by type of college | US Department of Education, NPSAS 2016, from an [AACC brief](https://files.eric.ed.gov/fulltext/ED606186.pdf) |
| Roads and water | US Census Bureau, TIGER/Line 2024 |
| Streets, paths and class buildings | © [OpenStreetMap contributors](https://www.openstreetmap.org/copyright), Open Database License, through [Geofabrik](https://download.geofabrik.de/north-america/us/washington.html), December 27, 2026 |

WTA publishes its schedule files for download without a stated license.

This is an independent project. It is not affiliated with or endorsed by WTA or
WWU. It uses the Census Bureau Data API but is not endorsed or certified by the
Census Bureau.
