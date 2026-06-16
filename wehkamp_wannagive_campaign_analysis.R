# Clear workspace
rm(list = ls())

# Load required libraries
library(readxl)       # Read Excel files
library(janitor)      # clean_names()
library(tidyverse)    # Data manipulation & visualization
library(lubridate)    # Date/time handling
library(skimr)        # Detailed data summary

# ==============================================================================
# 1. DATA IMPORT
# ==============================================================================

file_path <- "/Users/nhubui/Documents/SEM 2A/ASM1/rug_wannagive_case_2026_fixed_customer.xlsx"

# Import all sheets
wannagive_logging <- read_excel(file_path, sheet = "wannagive_logging")
coupons_logging   <- read_excel(file_path, sheet = "coupons_logging")
transactions      <- read_excel(file_path, sheet = "transactions")
customer_info     <- read_excel(file_path, sheet = "customer_info_20241202")

# Quick dimension overview
cat("Wannagive logging: ", nrow(wannagive_logging), "rows ×", ncol(wannagive_logging), "columns\n")
cat("Coupons logging:   ", nrow(coupons_logging), "rows ×", ncol(coupons_logging), "columns\n")
cat("Transactions:      ", nrow(transactions), "rows ×", ncol(transactions), "columns\n")
cat("Customer info:     ", nrow(customer_info), "rows ×", ncol(customer_info), "columns\n\n")

# ==============================================================================
# 2. DATA QUALITY ASSESSMENT
# ==============================================================================

# --- 2.1 Summary statistics ---
skim(wannagive_logging)
skim(coupons_logging)
skim(transactions)
skim(customer_info)

# --- 2.2 Missing values (%) ---
cat("\nMissing values (%):\n")
round(colSums(is.na(wannagive_logging)) / nrow(wannagive_logging) * 100, 2)
round(colSums(is.na(coupons_logging))   / nrow(coupons_logging)   * 100, 2)
round(colSums(is.na(transactions))      / nrow(transactions)      * 100, 2)
round(colSums(is.na(customer_info))     / nrow(customer_info)     * 100, 2)

# --- 2.3 Duplicate detection ---
cat("\nDuplicate rows check:\n")
cat("wannagive_logging full duplicates:", sum(duplicated(wannagive_logging)), "\n")
cat("coupons_logging   full duplicates:", sum(duplicated(coupons_logging)),   "\n")
cat("transactions      full duplicates:", sum(duplicated(transactions)),      "\n")
cat("customer_info     full duplicates:", sum(duplicated(customer_info)),     "\n")

# Investigate duplicates in coupons_log (found 3)
coupons_logging %>% 
  filter(duplicated(.) | duplicated(., fromLast = TRUE)) %>% 
  View()  

# Remove duplicate rows from coupons_log 
coupons_logging <- distinct(coupons_logging)

# ==============================================================================
# 3. STANDARDIZATION & KEY HARMONIZATION
# ==============================================================================
# Standardize column names → snake_case and rename customer ID column
wannagive_logging <- clean_names(wannagive_logging) %>% 
  rename(customer_id = unique_customer_id)

coupons_logging <- clean_names(coupons_logging) %>% 
  rename(customer_id = unique_customer_id)

transactions <- clean_names(transactions) %>% 
  rename(customer_id = unique_customer_id)

customer_info <- clean_names(customer_info) %>% 
  rename(customer_id = unique_customer_id) %>%
  mutate(customer_id = str_remove(customer_id, "^wehkamp:"),
         customer_id = str_trim(customer_id))
# Keep raw timestamp strings
wannagive_logging <- wannagive_logging %>% mutate(timestamp_utc_raw = timestamp)
coupons_logging   <- coupons_logging   %>% mutate(timestamp_utc_raw = timestamp)
transactions      <- transactions      %>% mutate(order_timestamp_local_raw = order_local_timestamp)

# ==============================================================================
# 4. TIMEZONE & DATE NORMALIZATION
# ==============================================================================

tz_nl <- "Europe/Amsterdam"   # CET / CEST (automatically handled)

# LOGGING TABLES (UTC → NL local time)
wannagive_logging <- wannagive_logging %>%
  mutate(
    timestamp_utc = ymd_hms(timestamp_utc_raw, tz = "UTC", quiet = TRUE, truncated = 3),
    timestamp_nl  = with_tz(timestamp_utc, tzone = tz_nl),
    date_nl       = as.Date(timestamp_nl),
    date_display  = format(date_nl, "%d-%m-%Y")
  )

coupons_logging <- coupons_logging %>%
  mutate(
    timestamp_utc = ymd_hms(timestamp_utc_raw, tz = "UTC", quiet = TRUE, truncated = 3),
    timestamp_nl  = with_tz(timestamp_utc, tzone = tz_nl),
    date_nl       = as.Date(timestamp_nl),
    date_display  = format(date_nl, "%d-%m-%Y")
  )

# TRANSACTIONS (already local time → parse with NL timezone)
transactions <- transactions %>%
  mutate(
    order_timestamp_local = ymd_hms(order_timestamp_local_raw, tz = tz_nl, quiet = TRUE, truncated = 3),
    date_nl               = as.Date(order_timestamp_local),
    date_display          = format(date_nl, "%d-%m-%Y"),
    coupon_code           = as.character(coupon_code)   # prevent logical type issues
  )

# ==============================================================================
# 5. DATE RANGE & OVERLAP CHECK
# ==============================================================================

date_summary <- tibble(
  dataset = c("wannagive_logging", "coupons_logging", "transactions"),
  min_date = c(min(wannagive_logging$date_nl, na.rm = TRUE),
               min(coupons_logging$date_nl,   na.rm = TRUE),
               min(transactions$date_nl,      na.rm = TRUE)),
  max_date = c(max(wannagive_logging$date_nl, na.rm = TRUE),
               max(coupons_logging$date_nl,   na.rm = TRUE),
               max(transactions$date_nl,      na.rm = TRUE))
)

cat("\nDate range per dataset:\n")
print(date_summary)

# Define campaign period
campaign_start <- as.Date("2024-12-03")
campaign_end   <- as.Date("2024-12-24")

#Filter to campaign period
wannagive_campaign <- wannagive_logging %>%
  filter(date_nl >= campaign_start & date_nl <= campaign_end)

coupons_campaign <- coupons_logging %>%
  filter(date_nl >= campaign_start & date_nl <= campaign_end)

transactions_campaign <- transactions %>%
  filter(date_nl >= campaign_start & date_nl <= campaign_end)

# ───────────────────────────────────────────────
# Q1: In total, how many unique participants were there for the Wannagive days?
# Customers who opened at least one card
# ───────────────────────────────────────────────
q1_participants <- wannagive_campaign %>%
  filter(event == "participate") %>%
  distinct(customer_id) %>%
  nrow()

cat("Q1 - Total unique participants:", q1_participants, "\n\n")


# ───────────────────────────────────────────────
# Q2: What was the open rate and how many opens were there per day?
# ───────────────────────────────────────────────

# Definition of "open":
# "Open" = participate (first open) OR collectable_interaction + action "opened" (re-open)
# Open rate = total opens / total unique enters 

# Filter all "open" events during campaign
opens <- wannagive_campaign %>%
  filter(
    event %in% c("participate", "collectable_interaction") &
      (action == "opened" | is.na(action))
  )

# Opens per day
opens_per_day <- opens %>%
  count(date_nl, name = "opens") %>%
  arrange(date_nl)

# Total opens during campaign
total_opens <- sum(opens_per_day$opens)

# Total unique entries (people who entered at least once in full data)
# Use the full wannagive_logging table here, not just campaign,because "enter" can happen before or after the main period
total_enters <- wannagive_logging %>%
  filter(event == "enter") %>%
  distinct(customer_id) %>%
  nrow()

# Overall open rate (total opens / total unique enters)
open_rate <- total_opens / total_enters

# Output results
cat("Q2 - Total opens during campaign (3-24 Dec 2024):", total_opens, "\n")
cat("Q2 - Total unique customers who entered at least once:", total_enters, "\n")
cat("Q2 - Overall open rate:", round(open_rate * 100, 1), "%\n\n")

# Show opens per day table
cat("Q2 - Opens per day during campaign:\n")
print(opens_per_day)

# Visualization: Line chart for trend (recommended for slide)
ggplot(opens_per_day, aes(x = date_nl, y = opens)) +
  geom_line(color = "#D81E05", linewidth = 1.2) +
  geom_point(color = "#D81E05", size = 3) +
  scale_x_date(date_breaks = "3 days", date_labels = "%d %b") +
  labs(
    title = "Q2 - Number of Card Opens per Day",
    subtitle = "Wannagive Days campaign (3–24 December 2024)",
    x = "Date (CET)",
    y = "Number of Opens"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# ───────────────────────────────────────────────
# Q3: Largest drop in opens + explanation
# ───────────────────────────────────────────────

opens_with_change <- opens_daily %>%
  mutate(
    opens_prev = lag(opens, 1),
    drop_abs   = opens - opens_prev,
    drop_pct   = round((opens - opens_prev) / opens_prev * 100, 1)
  ) %>%
  filter(!is.na(drop_abs))

largest_drop <- opens_with_change %>%
  slice_min(drop_abs, n = 1)

cat("Q3 - Largest absolute drop:", largest_drop$drop_abs, "opens\n")
cat("Date:", format(largest_drop$date_nl, "%d-%m-%Y"), "\n")
cat("From previous:", largest_drop$opens_prev, "->", largest_drop$opens, "\n")
cat("Percentage change:", largest_drop$drop_pct, "%\n\n")

# ───────────────────────────────────────────────
# Q4: Unique claims, claim rate, best performing cards
# Claim = collectable_interaction + action == "claimed"
# ───────────────────────────────────────────────

# Claims per day
claims_per_day <- wannagive_campaign %>%
  filter(event == "collectable_interaction" & action == "claimed") %>%
  count(date_nl, name = "claims") %>%
  arrange(date_nl)

# Unique claimers
unique_claimers <- wannagive_campaign %>%
  filter(event == "collectable_interaction" & action == "claimed") %>%
  distinct(customer_id) %>%
  nrow()

# Claim rate (unique claimers / participants)
claim_rate <- unique_claimers / q1_participants

cat("\nUnique customers who claimed at least once:", format(unique_claimers, big.mark = ","), "\n")
cat("Claim rate (% of participants):", round(claim_rate * 100, 1), "%\n")
cat("Total claims during campaign:", format(sum(claims_per_day$claims), big.mark = ","), "\n\n")

# Top claim days
cat("Top 5 days by number of claims:\n")
top_claim_days <- claims_per_day %>%
  arrange(desc(claims)) %>%
  head(5)
print(top_claim_days)


# ───────────────────────────────────────────────
# Q5: Which days have the most effect on the number of ordering customers and why?
# ───────────────────────────────────────────────

ordering_daily <- transactions_campaign %>%
  group_by(date_nl) %>%
  summarise(
    unique_orderers = n_distinct(customer_id),
    total_orders    = n(),
    total_demand    = sum(demand, na.rm = TRUE)
  ) %>%
  arrange(date_nl)

top_order_days <- ordering_daily %>%
  arrange(desc(unique_orderers)) %>%
  slice_head(n = 5)

cat("Q5 - Top 5 days by unique ordering customers during campaign:\n")
print(top_order_days)


# ==============================================================================
# Q6: How many customers achieved the ultimate streak of 22 cards opened?
# Show a distribution of cards opened and streaks.
# ==============================================================================

# Calculate maximum streak per customer
streaks_per_customer <- wannagive_campaign %>%
  group_by(customer_id) %>%
  summarise(
    max_streak = max(current_streak_value, na.rm = TRUE),
    .group = "drop"
  ) %>%
  filter(max_streak > 0)

# Number who achieved ultimate streak (22)
ultimate_22 <- streaks_per_customer %>%
  filter(max_streak > 22) %>%
  nrow()

cat("Q6 - Number of customers who achieved the ultimate streak of 22:", ultimate_22, "\n")
cat("Percentage of participants:", round(ultimate_22 / q1_participants * 100, 1), "%\n\n")

# Distribution of total unique cards opened (number of distinct days participated)
cards_opened_per_customer <- wannagive_campaign %>%
  filter(event == "participate") %>%
  group_by(customer_id) %>%
  summarise(
    cards_opened = n_distinct(date_nl),
    .groups = "drop"
  )

cards_distribution <- cards_opened_per_customer %>%
  count(cards_opened, name = "customers") %>%
  arrange(cards_opened)

cat("Q6 - Distribution of total unique cards opened:\n")
print(cards_distribution)

# Visualization: Bar chart - Cards opened distribution
ggplot(cards_distribution, aes(x = factor(cards_opened), y = customers)) +
  geom_bar(stat = "identity", fill = "#006633") +
  geom_text(aes(label = customers), vjust = -0.5, size = 3.5) +
  labs(
    title = "Q6 - Distribution of Total Unique Cards Opened",
    subtitle = "During the 22-day Wannagive campaign",
    x = "Number of Unique Cards Opened",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 10))


# ==============================================================================
# Q7: Can you find differences in customer segments with regards to their 
# open rate, claim rate and average streak length?
# ==============================================================================

# Segment customers use varibales from customer_info (gender, age, province, etc.)
# and compare:
# - Open rate (opens/ enters per segment)
# - Claim rate (unique claimers/ participants per segment)
# - Average streak length (max current_streak_value per customer)

# Prepare per-customer metrics
per_customer_metrics <- wannagive_logging %>%
  mutate(
    streak_num = suppressWarnings(as.numeric(as.character(current_streak_value))),
    streak_num = if_else(is.na(streak_num), 0, streak_num)
  ) %>%
  group_by(customer_id) %>%
  summarise(
    total_enters = sum(event == "enter", na.rm = TRUE),
    total_opens  = sum(event == "participate" | 
                         (event == "collectable_interaction" & action == "opened"), na.rm = TRUE),
    total_claims = sum(event == "collectable_interaction" & action == "claimed", na.rm = TRUE),
    max_streak   = max(streak_num, na.rm = TRUE),
    .groups = "drop"
  )

# Join with customer profile
segment_data <- per_customer_metrics %>%
  left_join(customer_info, by = "customer_id") %>%
  filter(!is.na(gender) | !is.na(age) | !is.na(province))

# --- By Gender (SIMPLIFIED) ---
q7_gender <- segment_data %>%
  filter(!is.na(gender)) %>%
  group_by(gender) %>%
  summarise(
    n_customers    = n(),
    total_enters   = sum(total_enters, na.rm = TRUE),
    total_opens    = sum(total_opens, na.rm = TRUE),
    total_claims   = sum(total_claims, na.rm = TRUE),
    avg_max_streak = mean(max_streak, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    open_rate_pct  = round(total_opens / total_enters * 100, 1),
    claim_rate_pct = round(if_else(total_opens > 0, total_claims / total_opens * 100, 0), 1)
  ) %>%
  arrange(desc(open_rate_pct))

cat("\n--- By Gender ---\n")
print(q7_gender)

# --- By Age Group (SIMPLIFIED) ---
q7_age <- segment_data %>%
  filter(!is.na(age)) %>%
  group_by(age) %>%
  summarise(
    n_customers    = n(),
    total_enters   = sum(total_enters, na.rm = TRUE),
    total_opens    = sum(total_opens, na.rm = TRUE),
    total_claims   = sum(total_claims, na.rm = TRUE),
    avg_max_streak = mean(max_streak, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    open_rate_pct  = round(total_opens / total_enters * 100, 1),
    claim_rate_pct = round(if_else(total_opens > 0, total_claims / total_opens * 100, 0), 1)
  ) %>%
  arrange(desc(open_rate_pct))

cat("\n--- By Age Group ---\n")
print(q7_age)

# --- By Province (Top 10) (SIMPLIFIED) ---
q7_province <- segment_data %>%
  filter(!is.na(province)) %>%
  group_by(province) %>%
  summarise(
    n_customers    = n(),
    total_enters   = sum(total_enters, na.rm = TRUE),
    total_opens    = sum(total_opens, na.rm = TRUE),
    total_claims   = sum(total_claims, na.rm = TRUE),
    avg_max_streak = mean(max_streak, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    open_rate_pct  = round(total_opens / total_enters * 100, 1),
    claim_rate_pct = round(if_else(total_opens > 0, total_claims / total_opens * 100, 0), 1)
  ) %>%
  arrange(desc(n_customers)) %>%
  head(10)

cat("\n--- By Province (Top 10 by customer count) ---\n")
print(q7_province)

# Visualization: Average streak by age group
ggplot(q7_age, aes(x = reorder(age, avg_max_streak), y = avg_max_streak)) +
  geom_col(fill = "#D81E05", width = 0.6) +
  geom_text(aes(label = round(avg_max_streak, 2)), hjust = -0.2, size = 3.5) +
  coord_flip() +
  labs(
    title = "Average Maximum Streak by Age Group",
    x = "Age Group",
    y = "Average Max Streak Length"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14))

# Visualization: Open rate by gender
ggplot(q7_gender, aes(x = gender, y = open_rate_pct, fill = gender)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(open_rate_pct, "%")), vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("V" = "#D81E05", "M" = "#006633", "O" = "#999999")) +
  labs(
    title = "Open Rate (%) by Gender",
    x = "Gender",
    y = "Open Rate (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "none"
  )
# ==============================================================================
# Q8: How is the chosen coupon distribution (for their coupon choice at the end)
# for the customers that reach the ultimate streak?
# ==============================================================================
# Step 1: Identify customers who reached ultimate streak (>=22)
ultimate_customers <- wannagive_campaign %>%
  group_by(customer_id) %>%
  summarise(
    max_streak = max(as.numeric(as.character(current_streak_value)), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(max_streak >= 22) %>%
  pull(customer_id)

cat("Q8 - Number of customers who reached ultimate streak (>=22):", length(ultimate_customers), "\n")

# Step 2: Find their coupon selections (action == "selected")
coupon_choices <- wannagive_logging %>%
  filter(
    action == "selected",
    customer_id %in% ultimate_customers
  ) %>%
  # Use collectable_value or card to identify which coupon was chosen
  # (usually collectable_value contains "NIEUWJAARSKORTINGx")
  mutate(
    chosen_coupon = card
  ) %>%
  group_by(chosen_coupon) %>%
  summarise(
    customers = n_distinct(customer_id),
    .groups = "drop"
  ) %>%
  mutate(
    pct_of_ultimate = round(customers / length(ultimate_customers) * 100, 1)
  ) %>%
  arrange(desc(customers))

# Step 3: Translate coupon names to English and create clean labels
coupon_choices_translated <- coupon_choices %>%
  mutate(
    # Clean translation
    coupon_english = case_when(
      str_detect(chosen_coupon, "€25") ~ "€25 off (min. €100 spend)",
      str_detect(chosen_coupon, "€20") ~ "€20 off (min. €80 spend)",
      str_detect(chosen_coupon, "€15") ~ "€15 off (min. €60 spend)",
      str_detect(chosen_coupon, "€10") ~ "€10 off (min. €30 spend)",
      str_detect(chosen_coupon, "€5")  ~ "€5 off (no minimum)",
      TRUE ~ chosen_coupon  # fallback
    ),
    # Short label for chart
    coupon_short = case_when(
      str_detect(chosen_coupon, "€25") ~ "€25 / €100",
      str_detect(chosen_coupon, "€20") ~ "€20 / €80",
      str_detect(chosen_coupon, "€15") ~ "€15 / €60",
      str_detect(chosen_coupon, "€10") ~ "€10 / €30",
      str_detect(chosen_coupon, "€5")  ~ "€5 / €0",
      TRUE ~ chosen_coupon
    ),
    # Label with count and percentage
    label_text = paste0(customers, "\n(", pct_of_ultimate, "%)")
  ) %>%
  arrange(desc(customers))

# Print translated table
cat("\nQ8 - Coupon choices (English translation):\n")
print(coupon_choices_translated %>% 
        select(coupon_english, customers, pct_of_ultimate))

# Visualization: Horizontal bar chart
ggplot(coupon_choices_translated, 
       aes(x = reorder(coupon_short, customers), y = customers)) +
  geom_col(fill = "#D81E05", width = 0.7) +
  geom_text(aes(label = label_text), 
            hjust = -0.1, size = 4, fontface = "bold", color = "#333333") +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.3)),
    breaks = seq(0, 80, 20)
  ) +
  labs(
    title = "Coupon Choices Among Ultimate Streak Customers",
    subtitle = paste("Among", length(ultimate_customers), 
                     "customers who achieved 22-day streak"),
    x = "Coupon Tier\n(Discount / Minimum Spend)",
    y = "Number of Customers",
    caption = "Source: Wannagive logging (action = 'selected')"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 8)),
    plot.subtitle = element_text(size = 12, color = "#666666", margin = margin(b = 15)),
    axis.title.x = element_text(face = "bold", size = 12, margin = margin(t = 10)),
    axis.title.y = element_text(face = "bold", size = 12, margin = margin(r = 10)),
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.text.x = element_text(size = 10),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "#EEEEEE", linewidth = 0.5),
    plot.caption = element_text(size = 9, color = "#999999", hjust = 0, margin = margin(t = 15)),
    plot.margin = margin(15, 25, 15, 15)
  )

# ==============================================================================
# Q9: Influence on order frequency and demand per customer (SIMPLIFIED)
# ==============================================================================

cat("\n\n════════════════════════════════════════════════════════════════════════\n")
cat("Q9: INFLUENCE ON ORDER FREQUENCY AND DEMAND\n")
cat("════════════════════════════════════════════════════════════════════════\n")

# Define periods
before_period_start <- campaign_start - 365
before_period_days <- as.numeric(campaign_start - before_period_start)
campaign_days <- as.numeric(campaign_end - campaign_start) + 1

# Count customers and orders in each period
before_summary <- transactions %>%
  filter(date_nl >= before_period_start, date_nl < campaign_start) %>%
  summarise(
    unique_customers = n_distinct(customer_id),
    total_orders = n(),
    total_demand = sum(demand, na.rm = TRUE),
    avg_orders_per_customer = total_orders / unique_customers,
    avg_demand_per_customer = total_demand / unique_customers,
    daily_order_rate = total_orders / before_period_days,
    daily_demand_rate = total_demand / before_period_days
  )

during_summary <- transactions %>%
  filter(date_nl >= campaign_start, date_nl <= campaign_end) %>%
  summarise(
    unique_customers = n_distinct(customer_id),
    total_orders = n(),
    total_demand = sum(demand, na.rm = TRUE),
    avg_orders_per_customer = total_orders / unique_customers,
    avg_demand_per_customer = total_demand / unique_customers,
    daily_order_rate = total_orders / campaign_days,
    daily_demand_rate = total_demand / campaign_days
  )

# Calculate changes
cat("\n=== OVERALL PLATFORM METRICS ===\n")
cat("\nBEFORE Campaign (365 days):\n")
cat("  Unique customers:           ", format(before_summary$unique_customers, big.mark = ","), "\n")
cat("  Total orders:               ", format(before_summary$total_orders, big.mark = ","), "\n")
cat("  Total demand:               ", format(round(before_summary$total_demand, 0), big.mark = ","), "\n")
cat("  Avg orders per customer:    ", round(before_summary$avg_orders_per_customer, 2), "\n")
cat("  Daily order rate:           ", round(before_summary$daily_order_rate, 1), "orders/day\n")
cat("  Daily demand rate:          ", round(before_summary$daily_demand_rate, 1), "units/day\n")

cat("\nDURING Campaign (22 days):\n")
cat("  Unique customers:           ", format(during_summary$unique_customers, big.mark = ","), "\n")
cat("  Total orders:               ", format(during_summary$total_orders, big.mark = ","), "\n")
cat("  Total demand:               ", format(round(during_summary$total_demand, 0), big.mark = ","), "\n")
cat("  Avg orders per customer:    ", round(during_summary$avg_orders_per_customer, 2), "\n")
cat("  Daily order rate:           ", round(during_summary$daily_order_rate, 1), "orders/day\n")
cat("  Daily demand rate:          ", round(during_summary$daily_demand_rate, 1), "units/day\n")

cat("\nCHANGE (During vs Before):\n")
cat("  Daily orders:    ", 
    sprintf("%+.1f", during_summary$daily_order_rate - before_summary$daily_order_rate),
    " (", sprintf("%+.1f%%", ((during_summary$daily_order_rate / before_summary$daily_order_rate) - 1) * 100), ")\n")
cat("  Daily demand:    ", 
    sprintf("%+.1f", during_summary$daily_demand_rate - before_summary$daily_demand_rate),
    " (", sprintf("%+.1f%%", ((during_summary$daily_demand_rate / before_summary$daily_demand_rate) - 1) * 100), ")\n")

# Focus on PARTICIPANTS who also ordered
cat("\n=== AMONG CAMPAIGN PARTICIPANTS ===\n")

# Get list of participant IDs (not just count)
participant_ids <- wannagive_campaign %>%
  filter(event == "participate") %>%
  distinct(customer_id) %>%
  pull(customer_id)

# Orders by participants
participant_before <- transactions %>%
  filter(
    customer_id %in% participant_ids,
    date_nl >= before_period_start, 
    date_nl < campaign_start
  ) %>%
  summarise(
    customers_who_ordered = n_distinct(customer_id),
    total_orders = n(),
    total_demand = sum(demand, na.rm = TRUE)
  )

participant_during <- transactions %>%
  filter(
    customer_id %in% participant_ids,
    date_nl >= campaign_start, 
    date_nl <= campaign_end
  ) %>%
  summarise(
    customers_who_ordered = n_distinct(customer_id),
    total_orders = n(),
    total_demand = sum(demand, na.rm = TRUE)
  )

cat("\nParticipants who ordered BEFORE campaign:", 
    format(participant_before$customers_who_ordered, big.mark = ","),
    "(", round(participant_before$customers_who_ordered / length(participant_ids) * 100, 1), "% of participants)\n")

cat("Participants who ordered DURING campaign:", 
    format(participant_during$customers_who_ordered, big.mark = ","),
    "(", round(participant_during$customers_who_ordered / length(participant_ids) * 100, 1), "% of participants)\n")

cat("\nOrders per day among participants:\n")
cat("  Before: ", round(participant_before$total_orders / before_period_days, 2), "orders/day\n")
cat("  During: ", round(participant_during$total_orders / campaign_days, 2), "orders/day\n")
cat("  Change: ", sprintf("%+.1f%%", 
                          ((participant_during$total_orders / campaign_days) / (participant_before$total_orders / before_period_days) - 1) * 100), "\n")

# Visualization: Daily order rate comparison
comparison_viz <- tibble(
  Period = c("Before\n(365 days)", "During\n(22 days)"),
  Daily_Orders = c(before_summary$daily_order_rate, during_summary$daily_order_rate),
  Daily_Demand = c(before_summary$daily_demand_rate, during_summary$daily_demand_rate)
)

ggplot(comparison_viz, aes(x = Period, y = Daily_Orders, fill = Period)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(Daily_Orders, 1)), 
            vjust = -0.5, size = 5, fontface = "bold") +
  scale_fill_manual(values = c("#999999", "#D81E05")) +
  labs(
    title = "Daily Order Rate: Before vs During Campaign",
    subtitle = "Orders per day across entire platform",
    x = NULL,
    y = "Orders per Day"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )

cat("\n=== CONCLUSION ===\n")
cat("The campaign shows a ", 
    round(((during_summary$daily_order_rate / before_summary$daily_order_rate) - 1) * 100, 1),
    "% increase in daily order rate during the campaign period.\n")