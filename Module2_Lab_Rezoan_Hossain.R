# =========================
# IS-383 Module 2 Lab (Chapter 3)
# Name: Rezoan Hossain
# Problems: 10, 12, 14
# =========================

# ---- Libraries (TOP) ----
library(tidyverse)
library(readxl)
library(lubridate)

# ---- Quick check (TOP) ----
# This should show your Excel files in the Console when you run it:
list.files()

# =========================
# Problem 10: Fortune 500 (Profits vs Market Cap)
# File: fortune500.xlsx
# =========================

fortune <- read_excel("fortune500.xlsx")
names(fortune)


ggplot(fortune, aes(x = `Profits ($ million)`,
                    y = `Market Capitalization ($ million)`)) +
  geom_point() +
  labs(title = "Market Capitalization vs Profits",
       x = "Profits ($ million)",
       y = "Market Capitalization ($ million)")



ggplot(fortune, aes(x = `Profits ($ million)`,
                    y = `Market Capitalization ($ million)`)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Market Cap vs Profits (Trendline)",
       x = "Profits ($ million)",
       y = "Market Capitalization ($ million)")



cor_value <- cor(fortune$`Profits ($ million)`,
                 fortune$`Market Capitalization ($ million)`,
                 use = "complete.obs")
cor_value

model10 <- lm(`Market Capitalization ($ million)` ~ `Profits ($ million)`, data = fortune)
summary(model10)
coef(model10)


# =========================
# Problem 12: Auto Production
# File: autoproduction.xlsx
# =========================


auto_raw <- read_excel("autoproduction.xlsx", col_names = FALSE)
auto_raw


names(auto_raw) <- as.character(unlist(auto_raw[1, ]))
auto <- auto_raw[-1, ]

names(auto) <- c("Manufacturer", "Year1", "Year2", "Year3", "Year4", "Year5")
auto


auto_long <- auto %>%
  pivot_longer(cols = starts_with("Year"),
               names_to = "Year",
               values_to = "Production") %>%
  mutate(
    Year = as.integer(str_remove(Year, "Year")),
    Production = readr::parse_number(as.character(Production))
  )

auto_long


ggplot(auto_long, aes(x = Year, y = Production, color = Manufacturer, group = Manufacturer)) +
  geom_line() +
  geom_point() +
  labs(title = "Vehicle Production by Manufacturer",
       x = "Year",
       y = "Production (millions)")




ggplot(auto_long, aes(x = factor(Year), y = Production, fill = Manufacturer)) +
  geom_col(position = "dodge") +
  labs(title = "Vehicle Production (Clustered Bar Chart)",
       x = "Year",
       y = "Production (millions)")

leaders12 <- auto_long %>%
  group_by(Year) %>%
  slice_max(order_by = Production, n = 1, with_ties = FALSE)

leaders12




# =========================
# Problem 14: Beverage Distributor Revenue
# File: beveragedistributor.xlsx
# =========================




bev <- read_excel("beveragedistributor.xlsx")
names(bev)


bev <- bev %>%
  mutate(Date = case_when(
    inherits(Date, "Date") ~ Date,
    is.numeric(Date) ~ as.Date(Date, origin = "1899-12-30"),
    TRUE ~ as.Date(Date)
  ))


annual <- bev %>%
  mutate(Year = year(Date)) %>%
  group_by(Year) %>%
  summarise(Revenue = sum(`Sales (Thousands $)`), .groups = "drop")

annual

ggplot(annual, aes(x = Year, y = Revenue)) +
  geom_line() +
  geom_point() +
  labs(title = "Annual Revenue",
       x = "Year",
       y = "Revenue (Thousands $)")



quarterly <- bev %>%
  mutate(Qtr = paste0(year(Date), "-Q", quarter(Date))) %>%
  group_by(Qtr) %>%
  summarise(Revenue = sum(`Sales (Thousands $)`), .groups = "drop")

quarterly

ggplot(quarterly, aes(x = Qtr, y = Revenue, group = 1)) +
  geom_line() +
  geom_point() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Quarterly Revenue",
       x = "Quarter",
       y = "Revenue (Thousands $)")



ggplot(bev, aes(x = Date, y = `Sales (Thousands $)`)) +
  geom_line() +
  geom_point() +
  labs(title = "Monthly Revenue",
       x = "Month",
       y = "Revenue (Thousands $)")



highest_month <- bev %>% slice_max(`Sales (Thousands $)`, n = 1, with_ties = FALSE)
lowest_month  <- bev %>% slice_min(`Sales (Thousands $)`, n = 1, with_ties = FALSE)

highest_month
lowest_month
