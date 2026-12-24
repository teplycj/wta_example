# Who gained or lost bus service around WWU in 2026?

On June 14, 2026, the Whatcom Transportation Authority (WTA) reorganized bus
service around Western Washington University (WWU) in Bellingham, Washington.
This project uses WTA's published schedules to compare weekday service at every
stop before and after the change.

**Main finding: service moved more than it grew.** Total weekday trips rose 2%,
from 1,215 to 1,241. Stops on northern Samish Way and Lincoln St gained the
most trips among streets near campus, while 19 stops lost all service.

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

## How it works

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

## Run it yourself

You need a recent version of R (4.1 or later) and a free
[Census API key](https://api.census.gov/data/key_signup.html).

1. Install the packages:

   ```r
   install.packages(c(
     "cli", "data.table", "DBI", "dplyr", "ggplot2", "httr2", "patchwork",
     "purrr", "RSQLite", "sf", "tibble", "tidycensus", "tigris"
   ))
   ```

2. Add your key to `~/.Renviron`, then restart R:

   ```
   CENSUS_API_KEY=your_key_here
   ```

3. Run both scripts from the top folder of the repository:

   ```sh
   Rscript data_prep/prep_data.R
   Rscript analysis/run_stop_change.R
   ```

The first script downloads the Census files and builds the database. The bus
and class schedules are already in the repository. Files that already exist are
kept, so delete one to rebuild it.

| Folder | Contents |
|---|---|
| `data_prep/` | Scripts that download and load the data |
| `sql/` | Database schema and the stop service query |
| `analysis/` | Comparison and map |
| `input_data/` | Bus schedules, class schedules and WWU calendar dates |
| `output/` | Results |

## Limits

- **Schedules are not ridership.** They do not show how many people ride or
  whether buses run on time. Passenger counts and vehicle location data would
  be needed for that.
- **Each period is one weekday.** Weekends, summer and finals week are not
  compared.
- **Fall 2026 includes later changes.** WTA also made smaller changes in
  September, and this comparison does not separate them from June's.
- **Trips at a stop are not the same as access.** More trips do not always mean
  a shorter journey, and a stop that lost service may be near one that did not.

## What comes next

The next question is which student areas gained or lost bus access to WWU at
class times. The plan is to:

1. Estimate where WWU students live, from Census counts of college students.
2. Compare walk-and-bus travel times to campus before and after, using
   departure times that match the class schedule.
3. Extend the comparison to jobs and to different population groups.

The class schedules and student counts for this work are already in the
pipeline, but the results above do not use them yet.

## Data sources

| Data | Source |
|---|---|
| Bus schedules, September 2025 to February 2027 | [WTA](https://github.com/whatcomtrans/publicwtadata), through the [Mobility Database](https://mobilitydatabase.org/feeds/gtfs/mdb-284) |
| Class schedules | [WWU Browse Classes](https://registration.banner.wwu.edu/StudentRegistrationSsb/ssb/term/termSelection?mode=search), without instructor names |
| College students by home area | US Census Bureau, American Community Survey 2020-2024, table B14007 |
| Roads and water | US Census Bureau, TIGER/Line 2024 |

This is an independent project. It is not affiliated with or endorsed by WTA or
WWU. It uses the Census Bureau Data API but is not endorsed or certified by the
Census Bureau.
