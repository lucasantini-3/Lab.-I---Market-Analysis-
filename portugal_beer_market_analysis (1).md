---
title: "Beer Market in Portugal — Lab I Market Analysis (Figures & Code)"
author: "Kaliola Zhanserik, Magri Pietro, Santini Luca, Vaia Lara"
date: "`r Sys.Date()`"
output:
  github_document:
    toc: true
    toc_depth: 2
  html_document:
    toc: true
    toc_float: true
    theme: flatly
    code_folding: show
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(
  echo = TRUE,
  warning = FALSE,
  message = FALSE,
  fig.width = 9,
  fig.height = 5.5,
  fig.path = "figures/"
)

# Load required packages
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggrepel)
library(eurostat)

# ------------------------------------------------------------------------------
# DATA FILE PATHS (Update these relative paths to match your repository layout)
# ------------------------------------------------------------------------------
# Tip: Put your Excel files in a "data/" folder inside the repository.
size_file          <- "data/MarketSize16-25.xlsx"
comp_file          <- "data/CompanyShares16-25.xlsx"

# Data files for Figures 11 & 12
file_fig11_gdp     <- "data/portugal_gdp_beer.xlsx"
file_fig12_comp    <- "data/beer_quantity_implied_prices.xlsx"

# Data files for Figures 18 & 19 (Super Bock Group)
file_fig18_top2    <- "data/CompanyShares16-25.xlsx"
file_fig19_mkt_val <- "data/POR Beer % growth.xlsx"
file_fig19_sb_val  <- "data/SB Beer % growth.xlsx"
file_fig19_sb_vol  <- "data/Beet Total Volume SB .xlsx"

# Helper function to read Euromonitor Passport exports (Geography header)
read_passport <- function(file) {
  raw <- read_excel(file, col_names = FALSE, col_types = "text")
  h <- which(raw[[1]] == "Geography")[1]
  d <- raw[(h + 1):nrow(raw), ]
  nm <- as.character(unlist(raw[h, ]))
  nm[is.na(nm)] <- "x"
  names(d) <- make.unique(nm)
  d
}

# Helper function to read Passport growth/volume exports (Category header)
load_passport_data <- function(path) {
  raw <- read_excel(path, sheet = 1, col_names = FALSE)
  header_row <- which(apply(raw, 1, function(r) any(grepl("Category", r, ignore.case = TRUE))))[1]
  colnames(raw) <- as.character(raw[header_row, ])
  raw[(header_row + 1):nrow(raw), ]
}

# Helper function to extract numeric year from Eurostat datasets
prep_eurostat <- function(df) {
  if ("TIME_PERIOD" %in% names(df)) df <- rename(df, time = TIME_PERIOD)
  df %>% mutate(year = as.integer(format(as.Date(time), "%Y")))
}
```

## Overview

This repository contains the reproducible R code and generated figures accompanying the report **Beer Market in Portugal (Lab. I - Market Analysis, A.A. 2026/2027)**. Every section below corresponds directly to its figure number in the submitted PDF.

---

## Figures 1–6 (Population & Economy)

*R scripts for Figures 1–6 were not included in this build. Paste them here if you would like them rendered in the repository.*

* **Figure 1:** Population of Portugal (Eurostat, 2026e)
* **Figure 2:** Portugal's Age Composition (Eurostat, 2026e)
* **Figure 3:** GDP per Capita Growth (Eurostat, 2026f)
* **Figure 4:** GDP Annual Comparison (Eurostat, 2026f)
* **Figure 5:** Unemployment Rate, People Aged 17-74 (Eurostat, 2026g)
* **Figure 6:** Tourists arrivals (Eurostat, 2026d)

---

## Figure 7: Beer Value and Volume, Index 2016 = 100 (Euromonitor International, 2026c)

```{r load-size-data}
data_size <- read_passport(size_file)
```

```{r figure-7}
series <- data_size %>%
  filter(Geography == "Portugal", Category == "Beer",
         `Data Type` %in% c("Total Volume", "Total Value RSP")) %>%
  select(`Data Type`, `2016`:`2025`) %>%
  pivot_longer(`2016`:`2025`, names_to = "year", values_to = "x") %>%
  mutate(year = as.integer(year), x = as.numeric(x)) %>%
  group_by(`Data Type`) %>%
  mutate(index = 100 * x / x[year == 2016]) %>%
  ungroup() %>%
  mutate(series = ifelse(`Data Type` == "Total Volume", "Volume", "Value"))

knitr::kable(series, digits = 2, caption = "Figure 7 Data: Total Value and Volume Index (2016 = 100)")

ggplot(series, aes(year, index, colour = series)) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey55") +
  geom_line(linewidth = 1) +
  geom_point(size = 2.8) +
  scale_colour_manual(values = c(Value = "#C8641E", Volume = "#2F76B5")) +
  scale_x_continuous(breaks = 2016:2025) +
  labs(title = "Portugal: beer value and volume, index",
       subtitle = "2016 = 100; value at constant 2025 prices",
       x = NULL, y = "Index (2016 = 100)", colour = NULL,
       caption = "Source: Euromonitor International, Passport (Beer, Portugal)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
```

---

## Figure 8: Beer Implied Price per Liter (Euromonitor International, 2026c)

```{r figure-8}
price <- data_size %>%
  filter(Geography == "Portugal", Category == "Beer",
         `Data Type` %in% c("Total Volume", "Total Value RSP")) %>%
  select(`Data Type`, `2016`:`2025`) %>%
  pivot_longer(`2016`:`2025`, names_to = "year", values_to = "x") %>%
  mutate(year = as.integer(year), x = as.numeric(x)) %>%
  pivot_wider(names_from = `Data Type`, values_from = x) %>%
  mutate(price = `Total Value RSP` / `Total Volume`)

knitr::kable(price %>% mutate(price = round(price, 2)), caption = "Figure 8 Data: Implied Price per Litre (EUR)")

ggplot(price, aes(year, price)) +
  geom_line(colour = "#3F6FAE", linewidth = 1) +
  geom_point(colour = "#3F6FAE", size = 3.5, alpha = 0.7) +
  scale_x_continuous(breaks = 2016:2025) +
  scale_y_continuous(labels = function(x) paste0("\u20ac", format(x, nsmall = 1))) +
  labs(title = "Portugal: implied price per litre",
       subtitle = "Total value RSP / total volume; constant 2025 EUR",
       x = NULL, y = "Constant 2025 EUR per litre",
       caption = "Source: Euromonitor International, Passport (Beer, Portugal)") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(size = 7))
```

---

## Figure 9: Cross-Country Market Structure & Pricing Power

```{r figure-9}
COUNTRIES <- c("Portugal", "Spain", "Italy", "Germany")
YEAR <- "2025"
TYPE_REGEX <- "^Beer \\| Total Value RSP$"

# Panel B: off-trade price per litre and RSP/MSP
size_cc <- data_size %>%
  filter(Geography %in% COUNTRIES, Category == "Beer",
         `Data Type` %in% c("Off-trade Value RSP", "Off-trade Volume",
                            "Total Value RSP", "Total Value MSP")) %>%
  select(country = Geography, type = `Data Type`, x = all_of(YEAR)) %>%
  mutate(x = as.numeric(x)) %>%
  pivot_wider(names_from = type, values_from = x) %>%
  transmute(country,
            price = `Off-trade Value RSP` / `Off-trade Volume`,
            wedge = `Total Value RSP` / `Total Value MSP`)

# Panel A: HHI and CR2 from company shares
comp <- read_passport(comp_file)
name_col <- names(comp)[sapply(comp, function(x) any(grepl("Super Bock", x)))][1]
year_cols <- names(comp)[grepl("^[0-9]{4}$", names(comp))]
info_cols <- setdiff(names(comp), c(year_cols, "Geography", name_col))
comp$info <- apply(comp[, info_cols, drop = FALSE], 1,
                   function(r) paste(r[!is.na(r)], collapse = " | "))

shares <- comp %>%
  filter(Geography %in% COUNTRIES, grepl(TYPE_REGEX, info, ignore.case = TRUE)) %>%
  transmute(country = Geography,
            company = .data[[name_col]],
            share = as.numeric(.data[[YEAR]]),
            info) %>%
  filter(!is.na(share),
         !grepl("other|private label|unknown|total", company, ignore.case = TRUE))

if (max(shares$share) <= 1) shares$share <- shares$share * 100

hhi <- shares %>%
  group_by(country) %>%
  arrange(desc(share), .by_group = TRUE) %>%
  summarise(hhi = sum(share^2), cr2 = sum(head(share, 2)))

panelA <- paste0("A. Supply Concentration (HHI & CR2, ", YEAR, ")")
panelB <- paste0("B. Off-Trade Retail Price & Markup Wedge (", YEAR, ")")

d_cc <- bind_rows(
  hhi %>% transmute(country, panel = panelA, x = hhi,
                    label = paste0("HHI: ", format(round(hhi), big.mark = ","),
                                   " (CR2: ", sprintf("%.1f", cr2), "%)")),
  size_cc %>% transmute(country, panel = panelB, x = price,
                        label = paste0("\u20ac", sprintf("%.2f", price),
                                       "/L (RSP/MSP: ", sprintf("%.2f", wedge), "x)")))

d_cc$country <- factor(d_cc$country, levels = rev(COUNTRIES))
d_cc$panel   <- factor(d_cc$panel, levels = c(panelA, panelB))

room <- tibble(panel = factor(c(panelA, panelB), levels = levels(d_cc$panel)),
               x = c(7000, 6.5),
               country = factor("Portugal", levels = rev(COUNTRIES)))

thr1 <- tibble(panel = factor(panelA, levels = levels(d_cc$panel)), x = 1500)
thr2 <- tibble(panel = factor(panelA, levels = levels(d_cc$panel)), x = 2500)

ggplot(d_cc, aes(x, country)) +
  geom_col(aes(fill = country == "Portugal"), width = 0.55) +
  geom_text(aes(label = label), hjust = -0.05, size = 3.8,
            fontface = "bold", colour = "#1A2238") +
  geom_blank(data = room) +
  geom_vline(data = thr1, aes(xintercept = x), inherit.aes = FALSE,
             colour = "#68758D", linewidth = 0.8) +
  geom_vline(data = thr2, aes(xintercept = x), inherit.aes = FALSE,
             colour = "#B8323A", linewidth = 0.8, linetype = "dotted") +
  facet_wrap(~ panel, scales = "free_x") +
  scale_fill_manual(values = c("TRUE" = "#B8323A", "FALSE" = "#68758D"),
                    guide = "none") +
  labs(title = paste0("Cross-Country Market Structure & Pricing Power (", YEAR, ")"),
       subtitle = "Dashed/dotted lines in Panel A mark regulatory HHI thresholds (1,500 = Moderate; 2,500 = Highly Concentrated)",
       x = NULL, y = NULL,
       caption = paste0("Source: Euromonitor International (", basename(size_file),
                        " & ", basename(comp_file), ").")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0, size = 12, colour = "#1A2238"),
        axis.text.y = element_text(face = "bold", size = 12, colour = "#1A2238"),
        plot.title = element_text(face = "bold", size = 16, colour = "#1A2238"),
        plot.subtitle = element_text(size = 10, colour = "#5B6783"),
        plot.title.position = "plot",
        plot.caption = element_text(size = 8, colour = "#5B6783"))
```

---

## Figure 10: Price and Quantity

```{r figure-10}
pq <- price %>%
  mutate(volume = `Total Volume`,
         phase  = case_when(
           year <= 2019 ~ "2016-2019: pre-pandemic growth",
           year == 2020 ~ "2020: pandemic shock",
           year <= 2022 ~ "2021-2022: recovery",
           TRUE         ~ "2023-2025: plateau"))

ggplot(pq, aes(volume, price)) +
  geom_path(colour = "grey55", linewidth = 0.6) +
  geom_point(aes(colour = phase), size = 4) +
  geom_text_repel(aes(label = year), size = 4.2, colour = "grey20",
                  min.segment.length = 0, box.padding = 0.5) +
  scale_colour_manual(values = c("2016-2019: pre-pandemic growth" = "#3A7CB8",
                                 "2020: pandemic shock"           = "#D2672B",
                                 "2021-2022: recovery"            = "#55A868",
                                 "2023-2025: plateau"             = "#7B6FB5")) +
  scale_y_continuous(labels = function(x) paste0("\u20ac", format(x, nsmall = 1))) +
  labs(title = "Portugal: beer volume and implied price per litre",
       subtitle = "Each point is one year; path shows the order of years",
       x = "Total volume (million litres)",
       y = "Implied price per litre (constant 2025 EUR)",
       colour = NULL,
       caption = "Source: Euromonitor International, Passport. Price = total value RSP / total volume, constant 2025 prices.") +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, size = 8))
```

---

## Figure 11: Real GDP per capita and Beer Consumption per capita

```{r figure-11}
data_fig11 <- read_excel(file_fig11_gdp)
names(data_fig11) <- c("Year", "GDP", "Beer")

data_fig11$Year <- as.numeric(data_fig11$Year)
data_fig11$GDP  <- as.numeric(data_fig11$GDP)
data_fig11$Beer <- as.numeric(data_fig11$Beer)
data_fig11 <- data_fig11[complete.cases(data_fig11), ]
data_fig11 <- data_fig11[order(data_fig11$Year), ]

plot(data_fig11$Year, data_fig11$GDP, type = "n", ylim = c(95, 120), xlim = c(2016, 2025),
     xaxt = "n", xlab = "", ylab = "",
     main = "Portugal: real GDP per capita and beer consumption per capita",
     cex.main = 1.3, font.main = 2, cex.axis = 1.1, las = 1, bty = "o")

axis(1, at = 2016:2025)
abline(h = 100, col = "gray65", lty = 2)
lines(data_fig11$Year, data_fig11$GDP, type = "o", col = "#287486", lwd = 1.5, pch = 16, cex = 0.8)
lines(data_fig11$Year, data_fig11$Beer, type = "o", col = "#99600D", lwd = 1.5, pch = 16, cex = 0.8)
mtext("Index (2016 = 100)", side = 2, line = 2.8, cex = 1.1)
legend("bottomright", legend = c("Real GDP per capita", "Beer litres per resident"),
       col = c("#287486", "#99600D"), lty = 1, lwd = 1.5, pch = 16, bty = "n", cex = 1.0, inset = 0.03)
mtext("Sources: Euromonitor Passport, INE/PORDATA, OECD (2025 GDP growth approximate)", side = 1, line = 4, cex = 0.75)
```

---

## Figure 12: Implied Price per liter of Alcoholic Drinks

```{r figure-12}
data_fig12 <- read_excel(file_fig12_comp)
names(data_fig12) <- c("Year", "BeerPrice", "WinePrice", "RTDPrice", "BeerQuantity")
data_fig12 <- data_fig12 %>% mutate(across(everything(), as.numeric)) %>% arrange(Year)

data_fig12_long <- data_fig12 %>%
  pivot_longer(cols = c(BeerPrice, WinePrice, RTDPrice, BeerQuantity),
               names_to = "Variable", values_to = "Value")
data_fig12_long$Variable <- factor(data_fig12_long$Variable,
                                   levels = c("BeerPrice", "WinePrice", "RTDPrice", "BeerQuantity"))

ggplot(data_fig12_long, aes(x = Year, y = Value, color = Variable, group = Variable, linetype = Variable, shape = Variable)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.8) +
  scale_color_manual(
    values = c("BeerPrice" = "#2454C5", "WinePrice" = "#963B24", "RTDPrice" = "#8616D6", "BeerQuantity" = "black"),
    labels = c("Implied price: Beer", "Implied price: Wine", "Implied price: RTDs", "Quantity: Beer")
  ) +
  scale_linetype_manual(values = c("BeerPrice" = "solid", "WinePrice" = "solid", "RTDPrice" = "solid", "BeerQuantity" = "dashed")) +
  scale_shape_manual(values = c("BeerPrice" = 15, "WinePrice" = 16, "RTDPrice" = 18, "BeerQuantity" = 17)) +
  scale_x_continuous(breaks = 2016:2025) +
  scale_y_continuous(breaks = seq(90, 150, 10), limits = c(85, 155)) +
  labs(title = "Beer quantity and implied prices of comparable alcoholic drinks",
       subtitle = "Portugal, index 2016 = 100; Beer quantity is the black dashed line",
       x = "", y = "Index (2016 = 100)", color = "", linetype = "", shape = "",
       caption = "Source: Euromonitor Passport. Implied prices = Total Value RSP / Total Volume.") +
  theme_minimal() +
  theme(plot.title = element_text(size = 15, face = "bold"),
        plot.subtitle = element_text(size = 11),
        axis.title.y = element_text(size = 11),
        axis.text = element_text(size = 10, color = "black"),
        legend.position = "bottom",
        legend.direction = "horizontal",
        legend.text = element_text(size = 9),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "gray85"),
        plot.caption = element_text(size = 9, color = "gray40", hjust = 1))
```

---

## Figure 13: Number of enterprises in Portugal, Index 2016 = 100 (Eurostat, 2026a,b)

```{r fetch-eurostat}
# Fetch Eurostat datasets once and reuse across Figures 13–17
sbs_legacy_raw <- get_eurostat("sbs_na_ind_r2", filters = list(geo = "PT")) %>% prep_eurostat()
sbs_ebs_raw    <- get_eurostat("sbs_ovw_act", filters = list(geo = "PT")) %>% prep_eurostat()
hicp_raw       <- get_eurostat("prc_hicp_aind", filters = list(geo = "PT")) %>% prep_eurostat()
```

```{r figure-13}
sectors_ent <- c(C     = "C - Manufacturing",
                 C10   = "C10 - Food products",
                 C11   = "C11 - Beverages",
                 C1105 = "C1105 - Beer")

legacy_ent <- sbs_legacy_raw %>%
  filter(indic_sb == "V11110", nace_r2 %in% names(sectors_ent), year <= 2020)

ebs_ent <- sbs_ebs_raw %>%
  filter(indic_sbs == "ENT_NR", nace_r2 %in% names(sectors_ent), year >= 2021)

firms <- bind_rows(
  transmute(legacy_ent, year, nace_r2, n = values, source = "legacy"),
  transmute(ebs_ent,    year, nace_r2, n = values, source = "ebs")) %>%
  filter(year >= 2016) %>%
  mutate(sector = factor(sectors_ent[nace_r2], levels = sectors_ent)) %>%
  group_by(sector) %>%
  mutate(index = 100 * n / n[year == 2016]) %>%
  ungroup()

bridge <- filter(firms, year %in% c(2020, 2021))

ggplot(firms, aes(year, index, colour = sector)) +
  geom_hline(yintercept = 100, colour = "grey60") +
  geom_line(aes(group = interaction(sector, source)), linewidth = 1.2) +
  geom_line(data = bridge, aes(group = sector), linetype = "dashed", linewidth = 1.2) +
  geom_point(size = 2.8) +
  scale_colour_manual(values = c("C - Manufacturing"  = "#2F4D7E",
                                 "C10 - Food products" = "#5E8B3A",
                                 "C11 - Beverages"     = "#C49A2B",
                                 "C1105 - Beer"        = "#C4622D")) +
  scale_x_continuous(breaks = 2016:2024) +
  labs(title = "Number of enterprises, Portugal (index 2016 = 100)",
       x = "Year", y = "Index (2016 = 100)", colour = NULL,
       caption = "Source: Eurostat SBS (legacy sbs_na_ind_r2 to 2020, EBS sbs_ovw_act from 2021). Dashed = framework change.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0))
```

---

## Figure 14: Average Person Employed per Enterprise (Eurostat, 2026a,b)

```{r figure-14}
sectors_avg <- c(C1105 = "Beer (11.05)",
                 C11   = "Beverages (11)",
                 C10   = "Food products (10)")

legacy_avg <- sbs_legacy_raw %>%
  filter(indic_sb %in% c("V11110", "V16110"),
         nace_r2 %in% names(sectors_avg), year <= 2020) %>%
  mutate(indicator = ifelse(indic_sb == "V11110", "enterprises", "persons"))

ebs_avg <- sbs_ebs_raw %>%
  filter(indic_sbs %in% c("ENT_NR", "EMP_NR"),
         nace_r2 %in% names(sectors_avg), year >= 2021) %>%
  mutate(indicator = ifelse(indic_sbs == "ENT_NR", "enterprises", "persons"))

avg <- bind_rows(select(legacy_avg, year, nace_r2, indicator, values),
                 select(ebs_avg,    year, nace_r2, indicator, values)) %>%
  filter(year >= 2016) %>%
  pivot_wider(names_from = indicator, values_from = values) %>%
  mutate(sector = factor(sectors_avg[nace_r2], levels = sectors_avg),
         avg = persons / enterprises)

ggplot(avg, aes(year, avg, colour = sector)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 2016:2024) +
  scale_y_continuous(labels = function(x) format(x, nsmall = 1)) +
  labs(title = "Average persons employed per enterprise - Portugal",
       x = NULL, y = "Persons per enterprise", colour = NULL,
       caption = "Source: Eurostat, Structural Business Statistics (sbs_na_ind_r2, 2016-2020; sbs_ovw_act, 2021 onwards)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title.position = "plot",
        plot.caption = element_text(size = 8, colour = "grey45"))
```

---

## Figure 15: Cost Structure of Beer Production (Eurostat, 2026a,b)

```{r figure-15}
names_ind <- c(V12120 = "output",    VAL_OUT_MEUR      = "output",
               V13110 = "purchases", PUR_MEUR          = "purchases",
               V20110 = "energy",    PUR_NRG_MEUR      = "energy",
               V13310 = "personnel", EXPN_SAL_BEN_MEUR = "personnel")

legacy_cost <- sbs_legacy_raw %>%
  filter(nace_r2 == "C1105", indic_sb %in% names(names_ind), year <= 2020) %>%
  transmute(year, indicator = unname(names_ind[indic_sb]), value = values)

ebs_cost <- sbs_ebs_raw %>%
  filter(nace_r2 == "C1105", indic_sbs %in% names(names_ind), year >= 2021) %>%
  transmute(year, indicator = unname(names_ind[indic_sbs]), value = values)

costs <- bind_rows(legacy_cost, ebs_cost) %>%
  filter(year >= 2016) %>%
  pivot_wider(names_from = indicator, values_from = value) %>%
  mutate(`Other purchases (inputs, packaging, services)` = 100 * (purchases - energy) / output,
         `Energy`          = 100 * energy / output,
         `Personnel costs` = 100 * personnel / output) %>%
  mutate(`Remainder (surplus and other costs)` =
           100 - `Other purchases (inputs, packaging, services)` - `Energy` - `Personnel costs`) %>%
  select(year, starts_with("Other"), Energy, `Personnel costs`, starts_with("Remainder")) %>%
  pivot_longer(-year, names_to = "item", values_to = "pct") %>%
  mutate(item = factor(item, levels = c("Other purchases (inputs, packaging, services)",
                                        "Energy", "Personnel costs",
                                        "Remainder (surplus and other costs)")),
         label = ifelse(pct >= 5, paste0(round(pct), "%"), ""))

ggplot(costs, aes(factor(year), pct, fill = item)) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = label), colour = "white", size = 4,
            position = position_stack(vjust = 0.5, reverse = TRUE)) +
  geom_vline(xintercept = 5.5, linetype = "dashed", colour = "grey30", linewidth = 0.7) +
  annotate("text", x = 5.5, y = 104, label = "framework change",
           size = 3.6, colour = "grey30") +
  scale_fill_manual(values = c("Other purchases (inputs, packaging, services)" = "#447DB5",
                               "Energy"                                        = "#CB6A2C",
                               "Personnel costs"                               = "#E0AA37",
                               "Remainder (surplus and other costs)"           = "#9AA0A5")) +
  guides(fill = guide_legend(nrow = 2, byrow = FALSE)) +
  labs(title = "Beer production: cost structure, Portugal",
       subtitle = "Percentage of output value; goods bought for resale are excluded",
       x = NULL, y = "% of output value", fill = NULL,
       caption = "Source: Eurostat SBS (sbs_na_ind_r2 up to 2020, sbs_ovw_act from 2021). Energy is shown separately from other purchases.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        legend.key.size = unit(0.9, "cm"),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, size = 8))
```

---

## Figure 16: Wage, Productivity and Consumer Prices (Eurostat, 2026a,b)

```{r prep-fig16-17}
coicop_col <- intersect(c("coicop", "coicop18"), names(hicp_raw))[1]
hicp <- hicp_raw %>%
  filter(unit == "INX_A_AVG", .data[[coicop_col]] == "CP00") %>%
  transmute(year, hicp = values) %>%
  mutate(hicp = 100 * hicp / hicp[year == 2016])

codes <- c(V12150 = "va",        AV_MEUR         = "va",
           V16110 = "persons",   EMP_NR          = "persons",
           V16130 = "employees", SAL_NR          = "employees",
           V13320 = "wages",     WAGE_MEUR       = "wages",
           V15150 = "invest",    GRSINV_MAC_MEUR = "invest")

legacy_wi <- sbs_legacy_raw %>%
  filter(nace_r2 == "C1105", indic_sb %in% names(codes), year <= 2020) %>%
  transmute(year, indicator = unname(codes[indic_sb]), value = values)

ebs_wi <- sbs_ebs_raw %>%
  filter(nace_r2 == "C1105", indic_sbs %in% names(codes), year >= 2021) %>%
  transmute(year, indicator = unname(codes[indic_sbs]), value = values)

d_wi <- bind_rows(legacy_wi, ebs_wi) %>%
  filter(year >= 2016) %>%
  pivot_wider(names_from = indicator, values_from = value) %>%
  left_join(hicp, by = "year") %>%
  mutate(wage         = wages / employees,
         productivity = va / persons,
         invest_real  = invest / (hicp / 100))
```

```{r figure-16}
idx <- d_wi %>%
  transmute(year,
            `Average wage`    = 100 * wage / wage[year == 2016],
            `Productivity`    = 100 * productivity / productivity[year == 2016],
            `Consumer prices` = hicp) %>%
  pivot_longer(-year, names_to = "series", values_to = "index")

ends <- idx %>% filter(year == 2024) %>%
  mutate(label = paste(series, round(index)))

cols <- c("Productivity" = "#4A80B5", "Average wage" = "#CB6A2C", "Consumer prices" = "grey50")

ggplot(idx, aes(year, index, colour = series, linetype = series)) +
  geom_hline(yintercept = 100, colour = "grey75") +
  geom_vline(xintercept = 2020.5, linetype = "dashed", colour = "grey50") +
  annotate("text", x = 2020.5, y = 127.5, label = "framework change",
           size = 3, colour = "grey40") +
  geom_line(linewidth = 1.2) +
  geom_text(data = ends, aes(x = 2024.2, label = label), hjust = 0, size = 4.2) +
  scale_colour_manual(values = cols) +
  scale_linetype_manual(values = c("Productivity" = "solid", "Average wage" = "solid",
                                   "Consumer prices" = "dashed")) +
  scale_x_continuous(breaks = 2016:2024) +
  coord_cartesian(xlim = c(2016, 2024), ylim = c(88, 130), clip = "off") +
  labs(title = "Beer: wage, productivity and consumer prices",
       subtitle = "Portugal, index 2016 = 100",
       x = NULL, y = "Index (2016 = 100)",
       caption = "Source: Eurostat SBS (legacy up to 2020, EBS from 2021) and HICP.\nWage = wages and salaries per employee; productivity = value added per person employed.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, size = 8, colour = "grey35"),
        plot.margin = margin(10, 110, 10, 10))
```

---

## Figure 17: Gross Investment in Machinery and Equipment (Eurostat, 2026a,b)

```{r figure-17}
ggplot(d_wi, aes(year, invest_real)) +
  geom_vline(xintercept = 2020.5, linetype = "dashed", colour = "grey50") +
  annotate("text", x = 2020.5, y = 58, label = "framework change",
           size = 3.5, colour = "grey40") +
  geom_line(colour = "#CB6A2C", linewidth = 1.5) +
  geom_point(colour = "#CB6A2C", size = 4) +
  geom_text(aes(label = sprintf("%.1f", invest_real)), vjust = -1.2,
            size = 4.2, colour = "grey25") +
  scale_x_continuous(breaks = 2016:2024) +
  scale_y_continuous(breaks = c(0, 20, 40, 60)) +
  coord_cartesian(ylim = c(0, 62)) +
  labs(title = "Beer: gross investment in machinery and equipment",
       subtitle = "Portugal, million euro at constant 2016 prices",
       x = NULL, y = "Million euro (2016 prices)",
       caption = "Source: Eurostat SBS (sbs_na_ind_r2 up to 2020, sbs_ovw_act from 2021).\nNominal values deflated with the consumer price index (HICP).") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, size = 8, colour = "grey35"))
```

---

## Figure 18: Top 2 Portugal beer companies' market shares (Euromonitor International, 2026b)

```{r figure-18}
raw_top2 <- read_excel(file_fig18_top2, sheet = 1, col_names = FALSE)
header_row_top2 <- which(apply(raw_top2, 1, function(row) any(grepl("Company Name", row, ignore.case = TRUE))))[1]
colnames(raw_top2) <- as.character(raw_top2[header_row_top2, ])
clean_top2 <- raw_top2[(header_row_top2 + 1):nrow(raw_top2), ]

top2_names <- c("Super Bock Group SGPS SA", "SCC - Sociedade Central de Cervejas e Bebidas SA")

df_top2 <- clean_top2 %>%
  filter(`Company Name` %in% top2_names) %>%
  select(Company = `Company Name`, `2017`:`2025`) %>%
  mutate(
    Company = case_when(
      Company == "Super Bock Group SGPS SA" ~ "Super Bock Group",
      Company == "SCC - Sociedade Central de Cervejas e Bebidas SA" ~ "SCC",
      TRUE ~ Company
    )
  ) %>%
  mutate(across(`2017`:`2025`, as.numeric)) %>%
  pivot_longer(cols = `2017`:`2025`, names_to = "Year", values_to = "Share") %>%
  mutate(Year = as.numeric(Year)) %>%
  group_by(Company) %>%
  arrange(Year) %>%
  mutate(YoY_Change = (Share - lag(Share)) / lag(Share) * 100) %>%
  ungroup() %>%
  mutate(Company = factor(Company, levels = c("Super Bock Group", "SCC")))

ggplot(df_top2, aes(x = Year)) +
  geom_hline(yintercept = 50, linetype = "dotted", color = "gray50", linewidth = 0.8) +
  geom_col(aes(y = Share, fill = Company), position = "stack", width = 0.6, alpha = 0.85) +
  geom_text(
    aes(y = Share, label = paste0(round(Share, 1), "%"), group = Company),
    position = position_stack(vjust = 0.65),
    color = "white",
    fontface = "bold",
    size = 5.5,
    family = "Times New Roman"
  ) +
  scale_fill_manual(values = c("Super Bock Group" = "#EDAA9A", "SCC" = "#B5CEFF")) +
  labs(
    x = "Year",
    y = "Share (%)",
    fill = "Company (Volume Share)"
  ) +
  theme_minimal(base_size = 12, base_family = "Times New Roman") +
  theme(
    axis.title = element_text(face = "bold", family = "Times New Roman"),
    axis.text = element_text(family = "Times New Roman"),
    legend.title = element_text(face = "bold", family = "Times New Roman"),
    legend.text = element_text(family = "Times New Roman"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )
```

---

## Figure 19: GSM Super Bock

```{r figure-19}
data_mkt_v  <- load_passport_data(file_fig19_mkt_val)
data_sb_v   <- load_passport_data(file_fig19_sb_val)
data_volume <- load_passport_data(file_fig19_sb_vol)

target_categories <- c("Dark Beer", "Lager", "Non/Low Alcohol Beer", "Stout")

df_mkt <- data_mkt_v %>%
  filter(Category %in% target_categories) %>%
  mutate(
    Pct_Growth   = as.numeric(`2020 - 2025 %`) / 100,
    Abs_Growth   = as.numeric(`2020 - 2025 Absolute`),
    Market_CAGR  = as.numeric(`2020 - 2025 CAGR %`),
    Mkt_2025_EUR = (Abs_Growth / Pct_Growth) + Abs_Growth
  ) %>%
  group_by(Category) %>%
  summarise(
    Market_CAGR  = mean(Market_CAGR, na.rm = TRUE),
    Mkt_2025_EUR = mean(Mkt_2025_EUR, na.rm = TRUE),
    .groups = "drop"
  )

df_sb <- data_sb_v %>%
  filter(Category %in% target_categories, grepl("Super Bock", `Company Name`, ignore.case = TRUE)) %>%
  mutate(
    Pct_Growth  = as.numeric(`2020 - 2025 %`) / 100,
    Abs_Growth  = as.numeric(`2020 - 2025 Absolute`),
    SB_2025_EUR = (Abs_Growth / Pct_Growth) + Abs_Growth
  ) %>%
  group_by(Category) %>%
  summarise(SB_2025_EUR = sum(SB_2025_EUR, na.rm = TRUE), .groups = "drop")

df_vol <- data_volume %>%
  filter(Category %in% target_categories, grepl("Super Bock", `Company Name`, ignore.case = TRUE)) %>%
  mutate(Volume_2025 = as.numeric(`2025`)) %>%
  group_by(Category) %>%
  summarise(Volume_2025 = sum(Volume_2025, na.rm = TRUE), .groups = "drop")

df_bcg <- df_mkt %>%
  inner_join(df_sb, by = "Category") %>%
  left_join(df_vol, by = "Category") %>%
  mutate(Market_Share_2025 = (SB_2025_EUR / Mkt_2025_EUR) * 100)

total_mkt_cagr <- as.numeric(data_mkt_v %>% filter(Category == "Beer") %>% pull(`2020 - 2025 CAGR %`))[1]
mean_share     <- mean(df_bcg$Market_Share_2025, na.rm = TRUE)

ggplot(df_bcg, aes(x = Market_Share_2025, y = Market_CAGR, size = Volume_2025)) +
  geom_hline(yintercept = total_mkt_cagr, linetype = "dashed", color = "#7F8C9B", linewidth = 0.6) +
  geom_vline(xintercept = mean_share, linetype = "dashed", color = "#7F8C9B", linewidth = 0.6) +
  annotate("text", x = 75, y = 21.0, label = "Star", family = "Times New Roman", size = 5, color = "#7F8C9B") +
  annotate("text", x = 75, y = 4.5, label = "Cash cow", family = "Times New Roman", size = 5, color = "#7F8C9B") +
  annotate("text", x = 5, y = 21.0, label = "Question mark", family = "Times New Roman", size = 5, color = "#7F8C9B", hjust = 1) +
  annotate("text", x = 5, y = 4.5, label = "Dog", family = "Times New Roman", size = 5, color = "#7F8C9B", hjust = 1) +
  geom_point(color = "#0E6655", alpha = 0.85) +
  scale_size_continuous(name = "SB 2025 Volume\n(million litres)", range = c(3.5, 18), breaks = c(5, 50, 150, 250)) +
  geom_text_repel(
    aes(label = Category),
    family = "Times New Roman",
    color = "#4A5568",
    size = 4,
    box.padding = 0.7,
    point.padding = 0.6,
    segment.color = "#A0AEC0",
    segment.size = 0.3,
    show.legend = FALSE
  ) +
  scale_x_reverse(limits = c(82, 0), breaks = seq(80, 0, by = -20)) +
  scale_y_continuous(limits = c(3, 22.5), breaks = seq(5, 20, by = 5), labels = function(y) sprintf("%.1f", y)) +
  labs(
    title = "Super Bock beer portfolio: market share and retail-value growth",
    subtitle = sprintf("Dashed lines: average category share (%.1f%%) and total Portuguese beer-market CAGR (%.1f%%)", mean_share, total_mkt_cagr),
    x = "Super Bock retail-value market share in Portugal, 2025 (%)",
    y = "Market retail-value CAGR, 2020–2025 (%)",
    caption = "Source: Euromonitor Passport. Bubble size indicates Super Bock 2025 total volume (million litres)."
  ) +
  theme_minimal(base_size = 12, base_family = "Times New Roman") +
  theme(
    plot.title = element_text(face = "bold", size = 16, color = "#1B365D", family = "Times New Roman", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 11.5, color = "#5C7080", family = "Times New Roman", margin = margin(b = 14)),
    plot.caption = element_text(size = 9, color = "#6C7A89", family = "Times New Roman", hjust = 1, margin = margin(t = 12)),
    axis.title.x = element_text(face = "bold", size = 13, color = "#1B365D", family = "Times New Roman", margin = margin(t = 10)),
    axis.title.y = element_text(face = "bold", size = 13, color = "#1B365D", family = "Times New Roman", margin = margin(r = 10)),
    axis.text = element_text(size = 11, color = "#1B365D", family = "Times New Roman"),
    legend.title = element_text(face = "bold", size = 10, color = "#1B365D", family = "Times New Roman"),
    legend.text = element_text(size = 10, color = "#1B365D", family = "Times New Roman"),
    legend.position = "right",
    panel.grid.major = element_line(color = "#E5E9F0", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    plot.margin = margin(20, 25, 15, 20)
  )
```

---

## Figure 20: Super Bock products

```{r figure-20}
website_portfolio <- data.frame(
  Brand_Family = c(
    rep("Super Bock", 5),
    rep("Seleção 1927", 3),
    "Coruja",
    "Carlsberg",
    "Cristal",
    "Cheers"
  ),
  Product = c(
    "Super Bock Original", "Super Bock Stout", "Super Bock Abadia", 
    "Super Bock 0.0%", "Super Bock Glúten-Free",
    "1927 Munich Dunkel", "1927 Bavaria Weiss", "1927 Japanese Rice Lager",
    "Coruja IPA",
    "Carlsberg",
    "Cristal",
    "Cheers 0.0%"
  ),
  Positioning_X = c(
    35, 50, 65, 40, 35,
    88, 86, 84,
    80,
    75,
    15,
    15
  ),
  Alcohol_Style_Y = c(
    45, 65, 75, 5, 43,
    78, 68, 55,
    70,
    48,
    42,
    5
  )
)

brand_family_palette <- c(
  "Super Bock"   = "#E53935",
  "Seleção 1927" = "#4A148C",
  "Coruja"       = "#9C27B0",
  "Carlsberg"    = "#004D40",
  "Cristal"      = "#1E88E5",
  "Cheers"       = "#8BC34A"
)

ggplot(website_portfolio, aes(x = Positioning_X, y = Alcohol_Style_Y, fill = Brand_Family)) +
  geom_hline(yintercept = 20, linetype = "dashed", color = "gray60", linewidth = 0.6) +
  geom_vline(xintercept = 50, linetype = "dashed", color = "gray60", linewidth = 0.6) +
  geom_point(size = 4.8, shape = 21, stroke = 0.8, color = "black") +
  geom_text_repel(
    aes(label = Product),
    family = "Times New Roman",
    fontface = "bold",
    size = 3.5,
    box.padding = 0.4,
    point.padding = 0.3,
    max.overlaps = 25
  ) +
  scale_fill_manual(values = brand_family_palette, name = "Brand / Family Color") +
  scale_x_continuous(limits = c(0, 100), breaks = c(0, 100), labels = c("Mainstream", "Premium")) +
  scale_y_continuous(limits = c(0, 95), breaks = c(0, 100), labels = c("Non-Alcoholic (0.0%)", "High Alcohol")) +
  labs(
    title = "Super Bock Group Multi-brand Portfolio (Website Products Only)",
    subtitle = "Brand Family Colors represent umbrella brands | Dots represent individual website products",
    x = "Market Positioning (Mainstream  ──►  Premium)",
    y = "Alcohol Content & Style (Non-Alcoholic 0.0%  ──►  High Alcohol)"
  ) +
  theme_minimal(base_size = 12, base_family = "Times New Roman") +
  theme(
    plot.title = element_text(face = "bold", size = 14, family = "Times New Roman"),
    plot.subtitle = element_text(family = "Times New Roman", size = 10, color = "gray30"),
    axis.title = element_text(face = "bold", family = "Times New Roman"),
    axis.text = element_text(face = "bold", family = "Times New Roman"),
    legend.title = element_text(face = "bold", family = "Times New Roman"),
    legend.text = element_text(family = "Times New Roman"),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )
```