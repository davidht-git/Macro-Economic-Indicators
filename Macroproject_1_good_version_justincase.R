# ---- Packages ----
library(tidyverse)
library(imputeTS)   # interpolation
library(scales)     # nice axis labels

# ---- 
# Country, IndicatorName, Year, Value
usa      <- read_csv("usa_panel_long.csv", show_col_types = FALSE)
ethiopia <- read_csv("ethiopia_panel_long.csv", show_col_types = FALSE)
india    <- read_csv("india_panel_long.csv", show_col_types = FALSE)

datasets <- list(USA = usa, Ethiopia = ethiopia, India = india)

# function to print graphs of each indicator for each country
safe_name <- function(x) gsub("^_|_$", "", gsub("[^A-Za-z0-9]+", "_", x))

choose_y_labeller <- function(ind_name, vals) {
  nm <- tolower(ind_name)
  max_abs <- max(abs(vals), na.rm = TRUE)
  
  if (grepl("%|percent", nm))             return(label_percent(accuracy = 0.1, scale = 1))
  if (grepl("usd|\\$|current us|constant us|gdp \\(current", nm))
    return(label_dollar())
  if (grepl("per 1,?000|per 1000", nm))  return(label_number(accuracy = 0.1, big.mark = ","))
  if (grepl("per 100,?000|per 100k", nm))return(label_number(accuracy = 1,   big.mark = ","))
  if (max_abs >= 1e6)                     return(label_number_si(accuracy = 0.1))
  if (max_abs < 1)                        return(label_number(accuracy = 0.001))
  label_comma()
}

pad_limits <- function(vals, pad_prop = 0.05) {
  rng <- range(vals, na.rm = TRUE)
  if (!is.finite(diff(rng)) || diff(rng) == 0) {
    # ensure some spread if flat series
    spread <- abs(rng[1]) * 0.1 + 1
    return(c(rng[1] - pad_prop * spread, rng[2] + pad_prop * spread))
  }
  c(rng[1] - pad_prop * diff(rng), rng[2] + pad_prop * diff(rng))
}

# output folder
base_dir <- "plots/time_series"
dir.create(base_dir, showWarnings = FALSE, recursive = TRUE)
#main loop
for (country in names(datasets)) {
  dat <- datasets[[country]] %>%
    mutate(
      Year  = as.integer(Year),
      Value = suppressWarnings(as.numeric(Value))
    ) %>%
    filter(!is.na(IndicatorName), !is.na(Year)) %>%
    arrange(IndicatorName, Year)
  
  indicators <- unique(dat$IndicatorName)
  country_dir <- file.path(base_dir, tolower(country))
  dir.create(country_dir, showWarnings = FALSE, recursive = TRUE)
  
  for (ind in indicators) {
    df <- dat %>% filter(IndicatorName == ind)
    if (nrow(df) == 0) next
    
    # complete yearly
    yr_min <- min(df$Year, na.rm = TRUE)
    yr_max <- max(df$Year, na.rm = TRUE)
    df_comp <- df %>%
      complete(Year = seq(yr_min, yr_max, 1)) %>%
      arrange(Year) %>%
      mutate(
        orig_na     = is.na(Value),
        Value_interp= na_interpolation(Value, option = "linear"),
        imputed     = orig_na & !is.na(Value_interp)
      )
    
    # axis settings
    x_breaks <- seq(yr_min, yr_max, 1)                 
    y_lab    <- choose_y_labeller(ind, df_comp$Value_interp)
    y_lims   <- pad_limits(df_comp$Value_interp)
    
    # plots graphs
    p <- ggplot(df_comp, aes(Year, Value_interp)) +
      geom_line(linewidth = 1.1) +
      geom_point(aes(shape = imputed), size = 2) +
      scale_shape_manual(
        name = "Point type",
        values = c(`FALSE` = 16, `TRUE` = 1),
        labels = c(`FALSE` = "Observed", `TRUE` = "Interpolated")
      ) +
      scale_x_continuous(breaks = x_breaks, expand = expansion(mult = c(0.01, 0.01))) +
      scale_y_continuous(labels = y_lab, limits = y_lims, expand = expansion(mult = c(0.02, 0.06))) +
      labs(
        title = paste(country, "—", ind),
        subtitle = "Observed points solid; interpolated points hollow",
        x = "Year",
        y = NULL
      ) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        plot.title  = element_text(face = "bold")
      )
    
    # saves files as PNG
    out_file <- file.path(country_dir, paste0(safe_name(ind), ".png"))
    ggsave(out_file, plot = p, width = 9, height = 5.2, dpi = 300)
  }
}

message("✅ Done. PNGs saved in: ", normalizePath(base_dir))



#############################



# ---- Packages ----
library(tidyverse)
library(imputeTS)
library(scales)

# ---- Load data ----
usa      <- read_csv("usa_panel_long.csv", show_col_types = FALSE)
ethiopia <- read_csv("ethiopia_panel_long.csv", show_col_types = FALSE)
india    <- read_csv("india_panel_long.csv", show_col_types = FALSE)

datasets <- list(USA = usa, Ethiopia = ethiopia, India = india)

# ---- Helpers ----
safe_name <- function(x) gsub("^_|_$", "", gsub("[^A-Za-z0-9]+", "_", x))

# find the GDP per capita growth indicator by name
find_gdppc_growth_name <- function(df) {
  nms <- unique(df$IndicatorName)
  # typical WDI name is "GDP per capita growth (annual %)"
  hit <- nms[grepl("gdp\\s*per\\s*capita\\s*growth|per\\s*capita\\s*growth.*annual|gdp.*pc.*growth",
                   nms, ignore.case = TRUE)]
  if (length(hit) > 0) hit[[1]] else NA_character_
}

# format y-axis for growth percentages
percent_axis <- label_percent(accuracy = 0.1, scale = 1)

# Create output files
out_scatter_dir <- "plots/correlations/scatter"
out_ts_dir      <- "plots/correlations/lines"
dir.create(out_scatter_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_ts_dir, recursive = TRUE, showWarnings = FALSE)

# ---- (1) Scatter plots: each variable vs GDP per capita growth, per country ----
for (country in names(datasets)) {
  dat <- datasets[[country]] %>%
    mutate(
      Year  = as.integer(Year),
      Value = suppressWarnings(as.numeric(Value))
    ) %>%
    filter(!is.na(IndicatorName), !is.na(Year)) %>%
    arrange(IndicatorName, Year)
  
  # identify GDP per capita growth series
  gdpg_name <- find_gdppc_growth_name(dat)
  if (is.na(gdpg_name)) {
    message("⚠️ No GDP per capita growth series found for ", country, ". Skipping scatter plots.")
    next
  }
  
  # interpolate GDP per capita growth over full year span
  yr_min <- min(dat$Year, na.rm = TRUE)
  yr_max <- max(dat$Year, na.rm = TRUE)
  gdpg <- dat %>%
    filter(IndicatorName == gdpg_name) %>%
    select(Year, gdpg = Value) %>%
    complete(Year = seq(yr_min, yr_max, 1)) %>%
    arrange(Year) %>%
    mutate(gdpg = na_interpolation(gdpg, option = "linear"))
  
  # loop through each other indicator
  indicators <- setdiff(unique(dat$IndicatorName), gdpg_name)
  cdir <- file.path(out_scatter_dir, tolower(country))
  dir.create(cdir, recursive = TRUE, showWarnings = FALSE)
  
  for (ind in indicators) {
    xser <- dat %>%
      filter(IndicatorName == ind) %>%
      select(Year, x = Value) %>%
      complete(Year = seq(yr_min, yr_max, 1)) %>%
      arrange(Year) %>%
      mutate(x = na_interpolation(x, option = "linear"))
    
# join and keep overlapping years
    plotdf <- gdpg %>% inner_join(xser, by = "Year") %>%
      filter(is.finite(gdpg), is.finite(x))
    
# skip if not enough data
    if (nrow(plotdf) < 4) next
    
    # compute Pearson r
    r_val <- suppressWarnings(cor(plotdf$x, plotdf$gdpg, use = "complete.obs"))
    r_txt <- if (is.na(r_val)) "r = NA" else sprintf("r = %.3f", r_val)
    
    # chooses best x indicator
    x_max <- max(abs(plotdf$x), na.rm = TRUE)
    x_lab <- if (x_max >= 1e6) label_number_si(accuracy = 0.1) else
      if (x_max < 1)   label_number(accuracy = 0.001) else
        label_comma()
    
    p <- ggplot(plotdf, aes(x = x, y = gdpg)) +
      geom_point(alpha = 0.85, size = 2) +
      geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
      scale_x_continuous(labels = x_lab) +
      scale_y_continuous(labels = percent_axis) +
      labs(
        title = paste(country, "—", ind, "vs GDP per capita growth"),
        subtitle = paste("Linear fit; ", r_txt, " | N =", nrow(plotdf)),
        x = ind,
        y = "GDP per capita growth (annual %)"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold")
      )
    #saves files
    ggsave(
      filename = file.path(cdir, paste0(safe_name(ind), "_vs_gdppc_growth.png")),
      plot = p, width = 9, height = 6, dpi = 300
    )
  }
}

message("✅ Scatter plots saved in: ", normalizePath(out_scatter_dir))

# function for one comparison line graph: GDP per capita growth for all three countries 
gdpg_all <- purrr::imap_dfr(datasets, function(df, cname) {
  df %>%
    mutate(
      Year  = as.integer(Year),
      Value = suppressWarnings(as.numeric(Value))
    ) %>%
    filter(!is.na(IndicatorName), !is.na(Year)) %>%
    { 
      nm <- find_gdppc_growth_name(.)
      if (is.na(nm)) return(tibble(Country = character(), Year = integer(), gdpg = numeric()))
      .
    } %>%
    filter(IndicatorName == find_gdppc_growth_name(.)) %>%
    select(Year, gdpg = Value) %>%
    complete(Year = seq(min(Year, na.rm = TRUE), max(Year, na.rm = TRUE), 1)) %>%
    arrange(Year) %>%
    mutate(
      gdpg = na_interpolation(gdpg, option = "linear"),
      Country = cname
    )
})

if (nrow(gdpg_all) > 0) {
  yr_min_all <- min(gdpg_all$Year, na.rm = TRUE)
  yr_max_all <- max(gdpg_all$Year, na.rm = TRUE)
  
  p2 <- ggplot(gdpg_all, aes(x = Year, y = gdpg, color = Country)) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 1.6) +
    scale_x_continuous(breaks = seq(yr_min_all, yr_max_all, 1),
                       expand = expansion(mult = c(0.01, 0.01))) +
    scale_y_continuous(labels = percent_axis) +
    labs(
      title = "GDP per capita growth (annual %) — India, Ethiopia, USA",
      x = "Year",
      y = "Annual % growth"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
      plot.title = element_text(face = "bold"),
      legend.position = "bottom"
    )
  
  ggsave(
    filename = file.path(out_ts_dir, "gdppc_growth_all_countries.png"),
    plot = p2, width = 10, height = 6, dpi = 300
  )
  
  message("✅ Comparison time series saved to: ", normalizePath(out_ts_dir))
} else {
  message("⚠️ Could not build the 3-country growth plot (no GDP per capita growth series found).")
}


##########################

#oecd section



library(tidyverse)
library(scales)

# Load the OECD panel with codes as column names
oecd <- read_csv("OECD_panel_wide_codes.csv")

# Make a folder for plots if it doesn’t exist
if(!dir.exists("plots/oecd")) dir.create("plots/oecd", recursive = TRUE)

# Identify which columns are numeric variables (indicators)
indicator_vars <- setdiff(names(oecd), c("Country Name", "Country Code", "Year"))

# Mapping from codes to readable labels (for axis titles)
name_map <- c(
  "NY.GDP.PCAP.KD.ZG" = "GDP per capita growth (annual %)",
  "BX.KLT.DINV.WD.GD.ZS" = "FDI inflows (% of GDP)",
  "SL.UEM.TOTL.ZS" = "Unemployment rate (%)",
  "NY.GDP.DEFL.KD.ZG" = "Inflation, GDP deflator (annual %)"
)

# Loop over each variable and generate a line plot
for (var in indicator_vars) {
  p <- ggplot(oecd, aes(x = Year, y = .data[[var]])) +
    geom_line(color = "steelblue", linewidth = 1.2) +
    geom_point(color = "black", size = 2) +
    # Every year on x-axis
    scale_x_continuous(
      breaks = seq(min(oecd$Year, na.rm = TRUE),
                   max(oecd$Year, na.rm = TRUE),
                   by = 1)
    ) +
    # Format y-axis nicely for numbers
    scale_y_continuous(labels = label_number(accuracy = 0.1)) +
    labs(
      title = paste("OECD:", name_map[[var]]),
      x = "Year",
      y = name_map[[var]]
    ) +
    theme_minimal(base_size = 14) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  # Save each plot as PNG
  ggsave(
    filename = paste0("plots/oecd/", var, "_plot.png"),
    plot = p,
    width = 9,
    height = 6,
    dpi = 300
  )
}



##### correlation graphs for oecd
# Make output folder
if(!dir.exists("plots/correlations/scatter/oecd")) {
  dir.create("plots/correlations/scatter/oecd", recursive = TRUE)
}

# Define variables
gdp_var <- "NY.GDP.PCAP.KD.ZG"   # GDP per capita growth
indicator_vars <- setdiff(names(oecd), c("Country Name", "Country Code", "Year", gdp_var))

# renames them
name_map <- c(
  "NY.GDP.PCAP.KD.ZG" = "GDP per capita growth (annual %)",
  "BX.KLT.DINV.WD.GD.ZS" = "FDI inflows (% of GDP)",
  "SL.UEM.TOTL.ZS" = "Unemployment rate (%)",
  "NY.GDP.DEFL.KD.ZG" = "Inflation, GDP deflator (annual %)"
)

# Generate scatter plots
for (var in indicator_vars) {
  df <- oecd %>%
    select(Year, all_of(c(gdp_var, var))) %>%
    drop_na()
  
  if (nrow(df) > 2) {  # only plot if enough data
    p <- ggplot(df, aes(x = .data[[var]], y = .data[[gdp_var]])) +
      geom_point(color = "darkblue", size = 2) +
      geom_smooth(method = "lm", se = FALSE, color = "red", linewidth = 1) +
      labs(
        title = paste("OECD:", name_map[[var]], "vs", name_map[[gdp_var]]),
        x = name_map[[var]],
        y = name_map[[gdp_var]]
      ) +
      theme_minimal(base_size = 14)
    
    ggsave(
      filename = paste0("plots/correlations/scatter/oecd/", var, "_vs_GDPpc_growth.png"),
      plot = p,
      width = 9,
      height = 6,
      dpi = 300
    )
  }
}



# ============================
# India plots by period (1991–2007, 2008–2024)
# Saves one PNG per indicator per period
# ============================

suppressPackageStartupMessages({
  library(tidyverse)
  library(imputeTS)
  library(scales)
  library(fs)
  library(stringr)
})

# ---- Helpers ----

# Find first file that exists from a list
find_first_existing <- function(cands) {
  for (p in cands) if (file.exists(p)) return(p)
  stop("Couldn't find India CSV. Tried: ", paste(cands, collapse = ", "))
}

# Pick a column by candidate names (case-insensitive); return original-case match
pick_col <- function(nms, candidates) {
  hit <- intersect(tolower(nms), tolower(candidates))
  if (length(hit) == 0) stop("Could not find any of: ", paste(candidates, collapse=", "))
  nms[match(hit[1], tolower(nms))]
}

# Read India panel with flexible headers
read_india <- function(path) {
  df  <- readr::read_csv(path, show_col_types = FALSE)
  nms <- names(df)
  
  country_col   <- pick_col(nms, c("country","countryname","country_name"))
  ind_name_col  <- pick_col(nms, c("indicatorname","indicator_name","indicator"))
  ind_code_col  <- pick_col(nms, c("indicatorcode","indicator_code","code"))
  year_col      <- pick_col(nms, c("year","date"))
  value_col     <- pick_col(nms, c("value","val","values","observation","obs"))
  
  df %>%
    rename(
      country        = all_of(country_col),
      indicator      = all_of(ind_name_col),
      indicator_code = all_of(ind_code_col),
      year           = all_of(year_col),
      value          = all_of(value_col)
    ) %>%
    mutate(
      year  = as.integer(as.character(year)),
      value = suppressWarnings(as.numeric(value))
    )
}

# Make filenames
safe_name <- function(x) gsub("^_|_$", "", gsub("[^A-Za-z0-9]+", "_", x))

# Robust y-axis labeller: percent if the name includes "%", else commas with smart precision
choose_y_labeller <- function(ind_name, vals) {
  nm <- tolower(ind_name)
  max_abs <- suppressWarnings(max(abs(vals), na.rm = TRUE))
  if (grepl("%|percent", nm)) {
    return(label_percent(accuracy = 0.1, scale = 1))
  }
  # numeric labels with commas; adjust precision by magnitude
  if (is.finite(max_abs) && max_abs < 1) {
    return(label_number(accuracy = 0.001, big.mark = ","))
  } else if (is.finite(max_abs) && max_abs < 1000) {
    return(label_number(accuracy = 0.1, big.mark = ","))
  } else {
    return(label_number(accuracy = 1, big.mark = ","))
  }
}

# ---- File + output dirs ----
india_path <- find_first_existing(c("india.csv", "india_panel_long.csv",
                                    "data/india.csv", "data/india_panel_long.csv"))
out_root   <- "plots/india"
dir_create(out_root, recurse = TRUE)

# ---- Load & subset India ----
raw <- read_india(india_path)
india <- raw %>%
  filter(tolower(country) %in% c("india","in")) %>%
  filter(!is.na(year), dplyr::between(year, 1991, 2024)) %>%
  mutate(
    indicator = if_else(is.na(indicator) | indicator == "", indicator_code, indicator)
  )

# ---- Plotter for a time window ----
plot_period <- function(dat, start_year, end_year, out_dir) {
  dir_create(out_dir, recurse = TRUE)
  
  dat_prepped <- dat %>%
    filter(dplyr::between(year, start_year, end_year)) %>%
    group_by(indicator_code, indicator) %>%
    complete(year = seq.int(start_year, end_year, by = 1)) %>%
    arrange(year, .by_group = TRUE) %>%
    mutate(value_imputed = na_interpolation(value, option = "linear")) %>%
    ungroup()
  
  inds <- dat_prepped %>%
    group_by(indicator_code, indicator) %>%
    summarize(non_na = sum(is.finite(value_imputed)), .groups = "drop") %>%
    filter(non_na >= 2)
  
  message("Indicators total: ", dplyr::n_distinct(dat$indicator),
          " | plotted: ", nrow(inds),
          " | skipped: ", dplyr::n_distinct(dat$indicator) - nrow(inds))
  
  for (i in seq_len(nrow(inds))) {
    ic  <- inds$indicator_code[i]
    inm <- inds$indicator[i]
    df_i <- dat_prepped %>% filter(indicator_code == ic)
    
    y_lab <- choose_y_labeller(inm, df_i$value_imputed)
    
    p <- ggplot(df_i, aes(x = year, y = value_imputed)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = seq(start_year, end_year, by = 1)) +
      scale_y_continuous(labels = y_lab) +
      labs(
        title = paste0("India: ", inm, " (", start_year, "–", end_year, ")"),
        subtitle = if (any(is.na(df_i$value))) "Missing values linearly interpolated" else NULL,
        x = "Year",
        y = inm
      ) +
      theme_minimal(base_size = 12) +
      theme(
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        plot.title  = element_text(face = "bold")
      )
    
    fname <- str_glue("{out_dir}/{safe_name(inm)}__{ic}_{start_year}_{end_year}.png")
    ggsave(filename = fname, plot = p, width = 10, height = 6, dpi = 300)
  }
}

# ---- Run for the two periods ----
plot_period(india, 1991, 2007, file.path(out_root, "1991_2007"))
plot_period(india, 2008, 2024, file.path(out_root, "2008_2024"))

message("✅ Saved plots to:\n- ", file.path(out_root, "1991_2007"),
        "\n- ", file.path(out_root, "2008_2024"))




































