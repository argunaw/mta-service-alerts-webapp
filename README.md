# MTA Service Alerts Web App: Methodology

The MTA defines "On Time Performance" as "the percentage of scheduled train trips arriving at the terminal locations within five minutes of their scheduled arrival time during a 24-hour period." Trips that are cancelled or skip a stop en-route are considered not on-time. ([metrics.mta.info](https://metrics.mta.info/?home/))

One thing the very impressive MTA metrics website does not cover is service alerts. Average times across lines and end-to-end performance can smooth out the impacts of service issues, segments of the line that have these issues, and the stations most affected by service incidents. 90% on-time performance on a line, even at peak time, might look great on paper, but if thousands of people are impacted by a series of delays on a given day, it doesn't matter if most trains were on time. Customer perception and satisfaction is shaped by the frequency and severity of incidents.

This led me to explore the service alerts dataset. This dataset presented several challenges:

- **Header and description columns:** the header column contains the service alert text that makes up the bulk of the analysis. The description column contains additional information but is not always populated.
- **Affected routes:** the Affected column contains routes with a pipe delimiter that must be split to get to the line level. There is no column indicating which portions of the route are affected, and the field occasionally contains bus routes or invalid values that need to be cleaned.
- **Status label inconsistency:** as of June 2026, there are 289 distinct values for the status label column. Some contain pipe-delimited values and many appear to no longer be in use.
- **2012–2020 historical data:** this static dataset uses an older format with a distinct `status_id`. Updates (e.g. a train goes from stalled to resumed) have two rows with no timestamp or sequence number — sequence must be inferred from the alert text, and there is no way to determine how long an alert lasted. The Status Label field contains only 23 values that are neither pipe-delimited nor hyphenated and do not match the newer data well.

Because of the inconsistency in the status column, I included all service alerts in the NYC Subway System. Including only alerts marked "delay" ignores older terminology and alerts that would still indicate a train is delayed.

## Station Extraction

I also wanted to identify which stations and route segments were affected by each alert. This proved to be the most challenging part of the project. I did text analysis based on the incident description, using text parsing to find station names around prepositions, but had to quickly expand into transit-specific language including: skipping stops, rerouting, bypassing, and directional terms like "bound."

Since the text is unstructured, a simple join on station names fails. To properly extract station names from alert text, I created a token-based approach to fuzzy match a list of words associated with station names (street, parkway, etc.) and check for overlap with the GTFS stop file. This allows for a true station match.

## Severity

I created a severity weight (1–3) based on the intensity of the disruption:

- **Severe (3):** suspended, part-suspended, severe delays
- **Moderate (2):** reroute, delays, stops-skipped, express-to-local
- **Mild (1):** all other values

Service alert duration is based on whether subsequent updates show the conclusion of the problem. This is only available for data from 2020 onwards, as the older dataset does not include timestamps for updates.

## Summary & Trends

The Summary tab aggregates delays, weighted severity, and ranks stations by the number of times they appear in alerts. It allows comparison with prior time periods and drill-down into the nature of disruptions, grouped based on the most common words in the description and header columns.

The Trends tab shows delays over time by line with a year-over-year view, including broader alert groupings based on alert text and severity.

## Animation

The Animate tab allows users to see service alert slowdowns and cancellations overlaid on live train movements. Train positions are interpolated from GTFS trip waypoints based on the 2022 schedule, route, and stop data. Given the service reductions during COVID and the complexity of accounting for them, earlier GTFS snapshots were not incorporated.

---

### Data Sources

- **April 2020 – Present:** [MTA Service Alerts Beginning April 2020](https://data.ny.gov/Transportation/MTA-Service-Alerts-Beginning-April-2020/7kct-peq7/data_preview)
- **October 2012 – March 2020:** [MTA Service Alerts 2012-2020](https://data.ny.gov/Transportation/MTA-Service-Alerts-2012-2020/3h5b-5ktz/data_preview)
- **GTFS:** [MTA Developer Resources](https://www.mta.info/developers)

