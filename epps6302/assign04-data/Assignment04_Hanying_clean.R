# EPPS 6302 Assignment 4
# Webscraping 1
# Hanying Bi
# Install dependencies once in the console, if needed.
# This script makes live requests; do not source it during website rendering.

library(rvest)
library(robotstxt)
library(WDI)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)

# 0. Check robots.txt permissions

wiki_url <- paste0(
  "https://en.wikipedia.org/wiki/",
  "List_of_countries_by_foreign-exchange_reserves"
)

stopifnot(isTRUE(robotstxt::paths_allowed(wiki_url)))

books_url <- "https://books.toscrape.com/"

stopifnot(isTRUE(robotstxt::paths_allowed(books_url)))

# 1. Warm up: Books to Scrape

books_page <- read_html(books_url)

# Extract book titles
titles <- books_page %>%
  html_elements("h3 a") %>%
  html_attr("title")

# Extract book prices
prices <- books_page %>%
  html_elements(".price_color") %>%
  html_text2()

# Extract book ratings
ratings <- books_page %>%
  html_elements(".star-rating") %>%
  html_attr("class")

# Combine into a dataframe
books_df <- tibble(
  title = titles,
  price = prices,
  rating = ratings
)

head(books_df)
dim(books_df)

# 1.b Scrape five pages

all_books <- books_df

for (i in 2:5) {
  
  page_url <- paste0(
    "https://books.toscrape.com/catalogue/page-",
    i, ".html"
  )
  
  if (!robotstxt::paths_allowed(page_url)) {
    stop("Scraping is not allowed.")
  }
  
  Sys.sleep(2)
  
  page <- read_html(page_url)
  
  page_data <- tibble(
    title = page %>%
      html_elements("h3 a") %>%
      html_attr("title"),
    
    price = page %>%
      html_elements(".price_color") %>%
      html_text2(),
    
    rating = page %>%
      html_elements(".star-rating") %>%
      html_attr("class")
  )
  
  all_books <- bind_rows(all_books, page_data)
}

head(all_books)
dim(all_books)


# Clean price and rating

all_books <- all_books %>%
  mutate(
    price = parse_number(price),
    rating = recode(
      rating,
      "star-rating One" = 1,
      "star-rating Two" = 2,
      "star-rating Three" = 3,
      "star-rating Four" = 4,
      "star-rating Five" = 5
    )
  )

head(all_books)
dim(all_books)
summary(all_books)

write_csv(
  all_books,
  "books_5pages.csv"
)

# 2.a Scrape Wikipedia foreign-exchange reserves

wiki_page <- read_html(wiki_url)

wiki_tables <- wiki_page %>%
  html_elements("table.wikitable") %>%
  html_table(fill = TRUE)

length(wiki_tables)

# Inspect available tables

lapply(wiki_tables, dim)

lapply(wiki_tables, names)

wiki_raw <- wiki_tables[[1]]

head(wiki_raw, 10)

names(wiki_raw)

dim(wiki_raw)

# 2.c Inspect the raw table

print(
  head(wiki_raw, 10),
  width = Inf
)

print(
  tail(wiki_raw, 10),
  width = Inf
)

# Rename columns for inspection

wiki_data <- wiki_raw
stopifnot(ncol(wiki_data) == 8,
          grepl("Including gold", wiki_data[[3]][1], fixed = TRUE),
          grepl("US$ million", wiki_data[[3]][2], fixed = TRUE))

names(wiki_data) <- c(
  "country",
  "continent",
  "reserves_1",
  "reserves_2",
  "reserves_3",
  "reserves_4",
  "date",
  "reference"
)


write_csv(
  wiki_data,
  "wiki_reserves_raw.csv"
)

# Inspect reserve columns and date format

print(
  head(wiki_data, 5),
  width = Inf
)



# 2.c Clean Wikipedia reserves data

wiki_clean <- wiki_data %>%
  slice(-c(1, 2)) %>%
  select(country, continent, reserves_1, date) %>%
  rename(
    reserves_million = reserves_1,
    date_raw = date
  ) %>%
  mutate(
    country = str_remove_all(
      country, "\\[[^]]*\\]|\\*"
    ),
    country = str_squish(country),
    reserves_million = parse_number(reserves_million),
    reserves_usd = reserves_million * 1000000
  ) %>%
  filter(
    !country %in% c("World", "Total")
  )

head(wiki_clean)

# Standardize reporting dates

wiki_clean <- wiki_clean %>%
  mutate(
    date = str_squish(date_raw),
    date = str_replace(
      date,
      "([A-Za-z]{3})[A-Za-z]+",
      "\\1"
    ),
    date = parse_date(
      date,
      format = "%d %b %Y",
      locale = locale("en")
    )
  )

# Identify invalid dates

wiki_clean %>%
  filter(is.na(date)) %>%
  select(country, date_raw, date)

# Inspect cleaned dataset

head(wiki_clean, 10)

dim(wiki_clean)

summary(wiki_clean)

table(format(wiki_clean$date, "%Y"),
      useNA = "ifany")

# Save cleaned data

write_csv(
  wiki_clean,
  "wiki_reserves_clean.csv"
)

# 2.b Scrape a different Wikipedia table

population_url <- paste0(
  "https://en.wikipedia.org/wiki/",
  "List_of_U.S._states_and_territories_by_population"
)

population_allowed <- robotstxt::paths_allowed(
  population_url
)

stopifnot(isTRUE(population_allowed))

population_page <- read_html(population_url)

population_tables <- population_page %>%
  html_elements("table.wikitable") %>%
  html_table(fill = TRUE)

length(population_tables)

lapply(population_tables, dim)

lapply(population_tables, names)

population_raw <- population_tables[[1]]

print(
  head(population_raw, 5),
  width = Inf
)

names(population_raw)

dim(population_raw)


# Clean the population table

population_data <- population_raw
stopifnot(ncol(population_data) == 10)

names(population_data) <- c(
  "rank",
  "state",
  "population_1",
  "population_2",
  "house_seats_1",
  "house_seats_2",
  "population_per_electoral_vote",
  "population_per_seat",
  "percent_us",
  "percent_ec"
)

stopifnot(grepl("2025", population_data$population_1[1]),
          grepl("2020", population_data$population_2[1]))
head(population_data, 5)

# Inspect the second header row

print(
  as.data.frame(t(population_data[1, ]))
)

write_csv(
  population_data,
  "wiki_population_raw.csv"
)

# Clean the population dataset

population_clean <- population_data %>%
  slice(-1) %>%
  select(
    state,
    population_1,
    population_2,
    house_seats_1
  ) %>%
  rename(
    population_2025 = population_1,
    population_2020 = population_2,
    house_seats = house_seats_1
  ) %>%
  mutate(
    state = str_remove_all(
      state, "\\[[^]]*\\]|\\*"
    ),
    state = str_squish(state)
  ) %>%
  filter(
    state %in% c(state.name, "District of Columbia")
  ) %>%
  mutate(
    population_2025 = parse_number(population_2025),
    population_2020 = parse_number(population_2020),
    house_seats = parse_number(house_seats)
  )

head(population_clean)
dim(population_clean)

write_csv(
  population_clean,
  "wiki_population_clean.csv"
)

# 3.a Download World Bank reserves data

wb_reserves <- WDI(
  country = "all",
  indicator = c(
    reserves_usd = "FI.RES.TOTL.CD"
  ),
  start = 2024,
  end = 2025,
  extra = TRUE
)

head(wb_reserves)

dim(wb_reserves)

names(wb_reserves)

# Clean World Bank data

wb_clean <- wb_reserves %>%
  filter(
    region != "Aggregates",
    !is.na(reserves_usd)
  ) %>%
  select(
    country,
    iso2c,
    iso3c,
    year,
    reserves_usd
  )

head(wb_clean)

dim(wb_clean)

table(wb_clean$year)

# Save World Bank data

write_csv(
  wb_reserves,
  "wb_reserves_raw.csv"
)

write_csv(
  wb_clean,
  "wb_reserves_clean.csv"
)


# 3.b Compare Wikipedia and World Bank data

wiki_compare <- wiki_clean %>%
  transmute(
    country = country,
    wiki_date = date,
    year = as.integer(format(date, "%Y")),
    wiki_reserves = reserves_usd
  )

wb_compare <- wb_clean %>%
  transmute(
    country = country,
    year = year,
    wb_reserves = reserves_usd
  )

stopifnot(!anyDuplicated(wb_compare[c("country", "year")]))


# Match by country and reporting year

reserves_comparison <- inner_join(
  wiki_compare,
  wb_compare,
  by = c("country", "year")
)

head(reserves_comparison)

dim(reserves_comparison)

table(reserves_comparison$year)

# Calculate differences

reserves_comparison <- reserves_comparison %>%
  mutate(
    difference = wiki_reserves - wb_reserves,
    difference_billion = difference / 1e9,
    absolute_difference = abs(difference),
    percent_difference = if_else(
      wb_reserves != 0,
      difference / wb_reserves * 100,
      NA_real_
    )
  )

# Countries with the largest differences

top_differences <- reserves_comparison %>%
  arrange(desc(absolute_difference)) %>%
  select(
    country,
    year,
    wiki_date,
    wiki_reserves,
    wb_reserves,
    difference_billion,
    percent_difference
  ) %>%
  slice_head(n = 10)

print(top_differences, width = Inf)

# Check unmatched observations

unmatched_wiki <- anti_join(
  wiki_compare,
  wb_compare,
  by = c("country", "year")
)

nrow(unmatched_wiki)

unmatched_wiki %>%
  select(country, year) %>%
  print(n = Inf)

# Save comparison results

write_csv(
  reserves_comparison,
  "reserves_comparison.csv"
)

write_csv(
  unmatched_wiki,
  "unmatched_wiki.csv"
)

write_csv(
  top_differences,
  "top_reserves_differences.csv"
)

dim(reserves_comparison)

table(reserves_comparison$year)

print(top_differences, width = Inf)


