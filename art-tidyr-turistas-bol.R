# Reshape your tables with tidyr in R: full example
# Requires R >= 4.1 (native pipe), dplyr >= 1.1.0 and tidyr >= 1.3.0
#
# One-time install (only if you don't have the packages yet):
# install.packages(c("readr", "tidyr", "dplyr", "ggplot2", "zoo", "scales"))

library(readr)   # Import .csv files
library(tidyr)   # Reshape tables
library(dplyr)   # Filter and summarise data
library(ggplot2) # Plots
library(zoo)     # Convert dates to quarters (as.yearqtr)
# scales is installed together with ggplot2; we call it as scales::label_comma()

# Run this script from the folder that contains turistas.csv
# (for example by opening that folder as an RStudio / Positron project).
# Avoid setwd() with absolute paths: they only work on your computer.

# ---- Import ---------------------------------------------------------------
tourists_data <- read_csv("turistas.csv")
head(tourists_data)

# ---- pivot_longer(): put the dates (column names) in one column ------------
# Every column except Nacionalidad is a month; we store the names in "Date"
# and the counts in "Tourists".
tourists_data <- tourists_data |>
  pivot_longer(
    cols = -Nacionalidad,
    names_to = "Date",
    values_to = "Tourists"
  )
head(tourists_data)

# ---- separate_wider_delim(): split the date into day, month and year -------
tourists_data <- tourists_data |>
  separate_wider_delim(
    cols = Date,
    delim = "/",
    names = c("day", "month", "year"),
    cols_remove = FALSE
  ) |>
  # "08" -> 2008 (as integer)
  mutate(year = 2000L + as.integer(year))
head(tourists_data)

# ---- Top 7 nationalities per year, 2016-2021 -------------------------------
top_tourists_2016_2021 <- tourists_data |>
  filter(year >= 2016) |>
  summarise(
    annual_tourists = sum(Tourists, na.rm = TRUE),
    .by = c(Nacionalidad, year)
  ) |>
  slice_max(annual_tourists, n = 7, by = year, with_ties = FALSE)

plot_2016_2021 <- ggplot(top_tourists_2016_2021) +
  geom_col(
    aes(x = year, y = annual_tourists, fill = Nacionalidad),
    alpha = 0.8
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Paired") +
  scale_x_continuous(breaks = 2016:2021) +
  scale_y_continuous(labels = scales::label_comma(big.mark = " ")) +
  labs(
    x = "",
    y = "",
    fill = "Nationality",
    title = "Travelers arriving by air in Bolivia, 2016-2021",
    subtitle = "Top 7 nationalities per year",
    caption = "Source: INE Bolivia"
  )
plot_2016_2021

# Save the plot. The format is taken from the file extension.
ggsave(
  filename = "travelers_2016_2021.png",
  plot = plot_2016_2021,
  width = 9, height = 5.5, dpi = 300,
  bg = "white"
)

# ---- unite() + quarters + pivot_wider() ------------------------------------
# Join month and year, convert to quarters, add up tourists per quarter and
# spread the quarters into columns.
tourists_quarterly <- tourists_data |>
  unite(month_year, c(month, year), sep = "-") |>
  mutate(
    # as.character() so pivot_wider() receives plain text column names
    quarter = as.character(as.yearqtr(month_year, format = "%m-%Y"))
  ) |>
  summarise(
    tourists_quarter = sum(Tourists, na.rm = TRUE),
    .by = c(Nacionalidad, quarter)
  )
head(tourists_quarterly)

tourists_quarterly <- tourists_quarterly |>
  pivot_wider(names_from = quarter, values_from = tourists_quarter)

head(tourists_quarterly)

# ---- Top 10 nationalities, first quarter of 2019 ---------------------------
top_tourists_q1_2019 <- tourists_quarterly |>
  select(Nacionalidad, q1_2019 = `2019 Q1`) |>
  slice_max(q1_2019, n = 10, with_ties = FALSE)

plot_q1_2019 <- ggplot(top_tourists_q1_2019) +
  geom_col(
    aes(
      x = reorder(Nacionalidad, -q1_2019), # bars sorted from highest to lowest
      y = q1_2019,
      fill = Nacionalidad
    ),
    alpha = 0.8
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Paired") +
  scale_y_continuous(labels = scales::label_comma(big.mark = " ")) +
  labs(
    x = "",
    y = "",
    fill = "Nationality",
    title = "Travelers arriving by air in Bolivia, first quarter of 2019",
    subtitle = "Top 10 nationalities",
    caption = "Source: INE Bolivia"
  )
plot_q1_2019

ggsave(
  filename = "travelers_q1_2019.png",
  plot = plot_q1_2019,
  width = 9, height = 5.5, dpi = 300,
  bg = "white"
)
