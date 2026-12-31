-- FLIGHT DELAYS FROM NEW YORK, 2013 (SQL)
--
-- Question: when and where do flights run late?
--
-- Findings
--   * Later flights are late more often: 12.0% of 7am flights arrived
--     late, rising to 37.4% at 9pm.
--   * AirTran had the highest late rate (34.6%) and Virgin America the
--     lowest (18.7%), among airlines with at least 1,000 flights.
--   * February had the most cancellations, at 5.1% of flights.
--
-- Limits: one year, one city, and the data does not show what caused delays.
--
-- Definitions
--   late      = arrived 15 or more minutes after schedule
--   cancelled = no departure delay recorded (dep_delay is NULL)
--   Late rates only include flights with a recorded arrival delay.
--
-- Data: https://github.com/tidyverse/nycflights13 (336,776 flights)
-- To build the SQLite database, run this in R:
--   install.packages(c("nycflights13", "DBI", "RSQLite"))
--   db <- DBI::dbConnect(RSQLite::SQLite(), "flights.db")
--   for (t in c("flights", "airlines", "airports")) {
--     DBI::dbWriteTable(db, t, as.data.frame(getExportedValue("nycflights13", t)))
--   }
--   DBI::dbDisconnect(db)


-- Q1. How busy is each airport?
SELECT origin,
       COUNT(*) AS flights
FROM flights
GROUP BY origin
ORDER BY flights DESC;

-- Result:
--   origin  flights
--   EWR     120835
--   JFK     111279
--   LGA     104662


-- Q2. What share of flights is late at each airport?
-- CASE turns each flight into 1 (late) or 0 (not late).
-- The average of 1s and 0s is the share that are 1.
SELECT origin,
       ROUND(100.0 * AVG(CASE WHEN arr_delay >= 15 THEN 1 ELSE 0 END), 1) AS late_pct
FROM flights
WHERE arr_delay IS NOT NULL
GROUP BY origin
ORDER BY late_pct DESC;

-- Result:
--   origin  late_pct
--   EWR     26.3
--   JFK     23.7
--   LGA     23.1


-- Q3. Which airlines are late most often?
-- JOIN swaps the two-letter code for the airline's full name.
-- HAVING filters groups: it leaves out airlines with under 1,000 flights.
SELECT a.name AS airline,
       COUNT(*) AS flights,
       ROUND(100.0 * AVG(CASE WHEN f.arr_delay >= 15 THEN 1 ELSE 0 END), 1) AS late_pct
FROM flights AS f
JOIN airlines AS a ON f.carrier = a.carrier
WHERE f.arr_delay IS NOT NULL
GROUP BY a.name
HAVING COUNT(*) >= 1000
ORDER BY late_pct DESC;

-- Result:
--   airline                      flights  late_pct
--   AirTran Airways Corporation  3175     34.6
--   ExpressJet Airlines Inc.     51108    32.1
--   Envoy Air                    25037    27.9
--   JetBlue Airways              54049    27.0
--   Southwest Airlines Co.       12044    25.7
--   Endeavor Air Inc.            17294    25.6
--   United Air Lines Inc.        57782    22.5
--   American Airlines Inc.       31947    19.4
--   Delta Air Lines Inc.         47658    19.0
--   US Airways Inc.              19831    18.8
--   Virgin America               5116     18.7


-- Q4. Does the time of day matter?
SELECT hour AS scheduled_hour,
       COUNT(*) AS flights,
       ROUND(100.0 * AVG(CASE WHEN arr_delay >= 15 THEN 1 ELSE 0 END), 1) AS late_pct
FROM flights
WHERE arr_delay IS NOT NULL
GROUP BY hour
ORDER BY hour;

-- Result:
--   scheduled_hour  flights  late_pct
--   5               1940     10.5
--   6               25447    11.9
--   7               22475    12.0
--   8               26734    16.3
--   9               19931    17.1
--   10              16370    18.5
--   11              15689    18.5
--   12              17744    20.7
--   13              19457    23.7
--   14              21022    26.5
--   15              23082    30.3
--   16              22045    30.3
--   17              23667    33.5
--   18              21072    33.5
--   19              20507    34.9
--   20              16061    35.4
--   21              10503    37.4
--   22              2558     33.9
--   23              1042     30.1


-- Q5. Which months have the most cancellations?
SELECT month,
       COUNT(*) AS flights,
       SUM(CASE WHEN dep_delay IS NULL THEN 1 ELSE 0 END) AS cancelled,
       ROUND(100.0 * AVG(CASE WHEN dep_delay IS NULL THEN 1 ELSE 0 END), 1) AS cancelled_pct
FROM flights
GROUP BY month
ORDER BY cancelled_pct DESC;

-- Result:
--   month  flights  cancelled  cancelled_pct
--   2      24951    1261       5.1
--   12     28135    1025       3.6
--   6      28243    1009       3.6
--   7      29425    940        3.2
--   3      28834    861        3.0
--   4      28330    668        2.4
--   5      28796    563        2.0
--   1      27004    521        1.9
--   8      29327    486        1.7
--   9      27574    452        1.6
--   11     27268    233        0.9
--   10     28889    236        0.8


-- Q6. Which busy destinations have the highest late rate?
-- LEFT JOIN keeps a destination even if its name is missing.
SELECT f.dest,
       ap.name AS airport,
       COUNT(*) AS flights,
       ROUND(100.0 * AVG(CASE WHEN f.arr_delay >= 15 THEN 1 ELSE 0 END), 1) AS late_pct
FROM flights AS f
LEFT JOIN airports AS ap ON f.dest = ap.faa
WHERE f.arr_delay IS NOT NULL
GROUP BY f.dest, ap.name
HAVING COUNT(*) >= 2000
ORDER BY late_pct DESC
LIMIT 10;

-- Result:
--   dest  airport                            flights  late_pct
--   RIC   Richmond Intl                      2346     36.6
--   CVG   Cincinnati Northern Kentucky Intl  3725     30.2
--   JAX   Jacksonville Intl                  2623     30.2
--   MKE   General Mitchell Intl              2709     30.2
--   BNA   Nashville Intl                     6084     28.4
--   PWM   Portland Intl Jetport              2288     28.1
--   DEN   Denver Intl                        7169     27.4
--   IAD   Washington Dulles Intl             5383     27.4
--   STL   Lambert St Louis Intl              4142     27.1
--   CMH   Port Columbus Intl                 3326     26.9


-- Q7. Which airline has the highest late rate at each airport?
-- WITH makes a temporary table. RANK then numbers the airlines
-- inside each airport, with the highest late rate as number 1.
WITH airline_rates AS (
    SELECT f.origin,
           a.name AS airline,
           COUNT(*) AS flights,
           ROUND(100.0 * AVG(CASE WHEN f.arr_delay >= 15 THEN 1 ELSE 0 END), 1) AS late_pct
    FROM flights AS f
    JOIN airlines AS a ON f.carrier = a.carrier
    WHERE f.arr_delay IS NOT NULL
    GROUP BY f.origin, a.name
    HAVING COUNT(*) >= 1000
),
ranked AS (
    SELECT *,
           RANK() OVER (PARTITION BY origin ORDER BY late_pct DESC) AS position
    FROM airline_rates
)
SELECT origin, airline, flights, late_pct
FROM ranked
WHERE position = 1
ORDER BY origin;

-- Result:
--   origin  airline                      flights  late_pct
--   EWR     ExpressJet Airlines Inc.     41557    33.3
--   JFK     Envoy Air                    6838     28.0
--   LGA     AirTran Airways Corporation  3175     34.6
