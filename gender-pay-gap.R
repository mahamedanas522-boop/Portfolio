# UK GENDER PAY GAP, 2018 TO 2022 (R)
#
# Question: is the gap closing, and where is it widest?
#
# Findings
#   * Across all employers the gap looks flat: 9.4% in 2018, 9.7% in 2022.
#   * Among the 5,579 employers that reported every year, it fell from
#     11.2% to 10.0%.
#   * Construction (24.3%) and finance (23.0%) have the widest gaps.
#   * Women hold 54.7% of jobs in the lowest pay band, on average, and
#     40.5% in the highest.
#
# Limits
#   * This is not equal pay data: it does not compare people in the same job.
#   * 2020 has about a third fewer reports, because the deadline was not
#     enforced during the pandemic.
#
# Source: UK Gender Pay Gap Service, via TidyTuesday
# To run: install.packages(c("dplyr", "readr", "ggplot2"))

library(dplyr)
library(readr)
library(ggplot2)

# 1. Load ---------------------------------------------------------------

# The data downloads straight from its public source
data_url <- paste0(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/",
  "master/data/2022/2022-06-28/paygap.csv"
)
raw <- read_csv(data_url, show_col_types = FALSE)

# 2. Clean --------------------------------------------------------------

# Each employer reports once a year. A positive gap means the median man
# is paid more per hour than the median woman. The gap is shown as a
# percentage of the median man's pay.
paygap <- raw |>
  mutate(year = as.integer(format(due_date, "%Y"))) |>
  # 2023 had only just opened when the data was downloaded
  filter(year <= 2022) |>
  # A few employers filed twice in one year: keep the latest report
  arrange(desc(date_submitted)) |>
  distinct(employer_id, year, .keep_all = TRUE) |>
  rename(median_gap = diff_median_hourly_percent)

# sic_codes says what industry the employer is in. It can hold several
# codes, such as "1:84110". Code 1 only marks public bodies, so drop it,
# (even if repeated), then use the first code left. Its first two digits give the industry.
first_code <- sub("^(1:)+", "", paygap$sic_codes)
first_code <- sub(":.*", "", first_code)
first_code[first_code == "1"] <- NA
code_number <- as.integer(first_code)

paygap <- paygap |>
  mutate(
    division = code_number %/% 1000,
    sector = case_when(
      is.na(division)            ~ NA,
      division %in% 10:33        ~ "Manufacturing",
      division %in% 41:43        ~ "Construction",
      division %in% 45:47        ~ "Retail and wholesale",
      division %in% 49:53        ~ "Transport and storage",
      division %in% 55:56        ~ "Hotels and restaurants",
      division %in% 58:63        ~ "Information and tech",
      division %in% 64:66        ~ "Finance and insurance",
      division %in% 69:75        ~ "Professional and scientific",
      division %in% 77:82        ~ "Admin and support",
      division == 84             ~ "Public administration",
      division == 85             ~ "Education",
      division %in% 86:88        ~ "Health and social care",
      TRUE                       ~ "Other"
    )
  )

# 3. Has the gap changed over time? -------------------------------------

by_year <- paygap |>
  group_by(year) |>
  summarise(
    employers = n(),
    typical_gap = median(median_gap),
    pct_favouring_men = round(100 * mean(median_gap > 0), 1)
  )

# Different employers report each year, so check the trend again using
# only employers that reported in all five years.
same_employers <- paygap |>
  group_by(employer_id) |>
  filter(n() == 5) |>
  group_by(year) |>
  summarise(employers = n(), typical_gap = median(median_gap))

# 4. Which sectors have the widest gap? ---------------------------------

by_sector <- paygap |>
  filter(year == 2022, !is.na(sector), sector != "Other") |>
  group_by(sector) |>
  summarise(employers = n(), typical_gap = median(median_gap)) |>
  arrange(desc(typical_gap))

# 5. Where do women sit in the pay range? -------------------------------

# Employers split staff into four equal pay bands and report the
# percentage of women in each one.
by_band <- paygap |>
  filter(year == 2022) |>
  summarise(
    Lowest = mean(female_lower_quartile, na.rm = TRUE),
    `Lower middle` = mean(female_lower_middle_quartile, na.rm = TRUE),
    `Upper middle` = mean(female_upper_middle_quartile, na.rm = TRUE),
    Highest = mean(female_top_quartile, na.rm = TRUE)
  )
by_band <- tibble(
  pay_band = factor(names(by_band), levels = names(by_band)),
  pct_women = round(unlist(by_band), 1)
)

# 6. Charts -------------------------------------------------------------

blue <- "#257de0"
source_note <- "Source: UK Gender Pay Gap Service, via TidyTuesday"

clean_theme <- theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.caption = element_text(colour = "#666666"),
    plot.margin = margin(12, 16, 12, 12)
  )

both_lines <- bind_rows(
  mutate(by_year, group = "All employers"),
  mutate(same_employers, group = "Reported every year")
)

chart_year <- ggplot(both_lines, aes(year, typical_gap, colour = group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  # Label the first and last year only, to keep the chart clear
  geom_text(
    data = filter(both_lines, year %in% c(2018, 2022)),
    aes(label = sprintf("%.1f%%", typical_gap),
        vjust = ifelse(group == "All employers", 2, -1.1)),
    colour = "#191919"
  ) +
  scale_colour_manual(values = c("All employers" = "#f47230", "Reported every year" = blue)) +
  scale_y_continuous(limits = c(0, 13)) +
  labs(
    title = "The pay gap fell slowly among employers that reported every year",
    subtitle = "Median of employers' median hourly pay gaps, by year reports were due",
    x = NULL, y = "Pay gap (%)", colour = NULL, caption = source_note
  ) +
  clean_theme +
  theme(legend.position = "top", legend.justification = "left")

chart_sector <- ggplot(by_sector, aes(typical_gap, reorder(sector, typical_gap))) +
  geom_col(fill = blue, width = 0.65) +
  geom_text(aes(label = sprintf("%.1f%%", typical_gap)), hjust = -0.15) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Pay gap by sector, 2022",
    subtitle = "Median of employers' median hourly pay gaps",
    x = NULL, y = NULL, caption = source_note
  ) +
  clean_theme +
  theme(axis.text.x = element_blank(), panel.grid.major = element_blank())

chart_band <- ggplot(by_band, aes(pay_band, pct_women)) +
  geom_col(fill = blue, width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%", pct_women)), vjust = -0.6) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title = "Women's share of jobs falls as pay rises",
    subtitle = "Average % of women in each pay band across employers, 2022",
    x = "Pay band", y = "Women (%)", caption = source_note
  ) +
  clean_theme

# 7. Show the results ---------------------------------------------------

print(by_year)
print(same_employers)
print(by_sector, n = 20)
print(by_band)

print(chart_year)
print(chart_sector)
print(chart_band)
