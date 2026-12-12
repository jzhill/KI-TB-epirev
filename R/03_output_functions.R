# Title and Description --------------------------------------------
# Output functions for KI TB epi analysis
# Focus: Case Notification Rates (CNR) over time
# Author: Jeremy Hill
# Last modified: 2026-01-19
#
# Design:
# - Functions only (no file I/O unless you call a loader helper)
# - Safe to source from Quarto or scripts
# - Tidyverse-first
 
# Packages --------------------------------------------------------
library(here)
library(tidyverse)
library(lubridate)
library(scales)
library(qs2)
library(flextable)
library(officer)




# Label dictionary ---------------------------

# Use this to convert raw codes to report-ready labels
label_ki_tb <- function(x) {
  case_match(x,
             "st" ~ "South Tarawa",
             "oi" ~ "Outer Islands",
             "kiribati" ~ "Kiribati (National)",
             "male" ~ "Male",
             "female" ~ "Female",
             "total" ~ "Total",
             "ptb" ~ "Pulmonary TB",
             "eptb" ~ "Extrapulmonary TB",
             "bc" ~ "Bacteriologically Confirmed",
             "cd" ~ "Clinically Diagnosed",
             "dstb" ~ "No drug resistance identified",
             "drtb" ~ "Drug-resistant TB",
             "btc" ~ "Betio Town Council",
             "tuc" ~ "Teinainano Urban Council",
             "etc" ~ "Eutan Tarawa Council",
             "unclassified" ~ "Unclassified",
             "not recorded" ~ "Not Recorded",
             .default = str_to_title(x)
  )
}




# Themes and Styling ---------------------------------------------------


# Standard ggplot theme for Kiribati TB Reports
theme_ki_tb <- function(base_size = 11) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      panel.grid.minor = element_blank(),
      
      # Add a light border to facets
      strip.background = element_rect(fill = "grey95", color = "grey80"),
      strip.text = element_text(face = "bold", size = rel(0.9)),
      
      # Legend at the bottom is standard for epi reports
      legend.position = "bottom",
      plot.title = element_text(face = "bold", hjust = 0),
      plot.subtitle = element_text(size = rel(0.9), color = "grey30"),
      axis.title = element_text(size = rel(0.9))
    )
}



# Professional look for MS Word/PowerPoint
style_ki_table <- function(x, caption = NULL) {
  x <- x %>%
    font(fontname = "Arial", part = "all") %>%
    fontsize(size = 9, part = "all") %>%
    bold(part = "header") %>%
    border_remove() %>%
    hline_top(border = fp_border(width = 1.5), part = "header") %>%
    hline_bottom(border = fp_border(width = 0.75), part = "header") %>%
    hline_bottom(border = fp_border(width = 1.5), part = "body") %>%
    padding(padding = 2, part = "all") %>%
    autofit()
  
  if (!is.null(caption)) {
    x <- set_caption(x, caption = caption)
  }
  
  return(x)
}


# Data Loaders -------------------


# Load annual population data (Harmonized Helper)

get_annual_pop_est <- function(path, build_script, build_if_missing = TRUE) {
  if (!file.exists(path)) {
    if (!build_if_missing) stop("File not found: ", path)
    message("Building denominators via: ", build_script)
    source(build_script)
  }
  return(qs_read(path))
}


# Limit register data to only complete years for annualised outputs
# Good for removing current year notifications

get_complete_register_years <- function(
    reg_clean,
    min_year = 1998,
    max_year = 2024
) {
  reg_clean %>%
    mutate(reg_year = as.integer(reg_year)) %>%
    filter(!is.na(reg_year)) %>%
    pull(reg_year) %>%
    range(na.rm = TRUE) %>%
    {\(x) seq(max(x[1], min_year), min(x[2], max_year))}()
}



# Demographic summary table (ST / OI / All) -------------------

# Generates a standardized summary of the TB cohort
# Operates on the main reg_clean df
# Allows the user to specify whether the table will count empty values for each column or drop them
# Returns a list: $data (raw tibble), $ft (flextable), $metadata (counts/years)


build_demo_table_stoi <- function(
    reg_clean,
    year_min = 1998,
    year_max = 2025,
    include_unknown_rows = TRUE
) {
  
  # Internal Helpers 
  
  get_st_oi_pvalue <- function(st_n, st_denom, oi_n, oi_denom) {
    if (is.na(st_denom) || is.na(oi_denom) || st_denom == 0 || oi_denom == 0) return(NA_real_)
    
    # Use prop.test for Chi-squared test of proportions
    res <- suppressWarnings(prop.test(x = c(st_n, oi_n), n = c(st_denom, oi_denom)))
    return(res$p.value)
  }
  
  # Creates stars for significance
  format_p_stars <- function(p) {
    if (is.na(p)) return(""); 
    if (p < 0.001) return("***"); 
    if (p < 0.01) return("**"); 
    if (p < 0.05) return("*"); return("")
  }
  
  # Helper: format "n (x.x%)" with correct denominator
  
  format_cell <- function(n, denom) {
    if (is.na(denom) || denom <= 0) return(as.character(n))
    sprintf("%s (%.1f%%)", format(n, big.mark = ","), 100 * n / denom)
  }
  
  # Data Preparation
  # df_all is the analytic cohort
  # Includes: All registered TB cases within the specified year range.
  # Note: 'NR' (Not Recorded) values for geographic location are KEPT here 
  # to serve as the correct denominator for national-level proportions.
  
  df_all <- reg_clean %>%
    mutate(
      reg_year = suppressWarnings(as.integer(as.character(reg_year)))
    ) %>%
    filter(!is.na(reg_year), reg_year >= year_min, reg_year <= year_max)
  
  # Identify count for footnote before filtering for the ST/OI cohort
  n_unclassified_geo <- nrow(df_all %>% filter(oi_st == "unclassified"))
  
  # df_stoi is the Geographic Comparison Cohort
  # Includes: Only cases with a confirmed location in South Tarawa (ST) or Outer Islands (OI).
  # Excludes: Cases marked 'NR' or 'Unknown' for location.
  # Usage: Used for the two columns comparing ST and OI
  
  df_stoi <- df_all %>%
    filter(!is.na(oi_st), oi_st %in% c("st", "oi"))
  
  # Denominators for each geographic column
  
  denom_st <- nrow(df_stoi %>% filter(oi_st == "st"))
  denom_oi <- nrow(df_stoi %>% filter(oi_st == "oi"))
  denom_all <- nrow(df_all)
  
  # Block Builder Engine
  
  # This internal helper takes one variable and creates the summary rows for the table.
  # It handles the "All" cohort and the "ST/OI" cohort separately to ensure
  # we are using the correct denominators for each.
  
  tab_one <- function(var, levels = NULL, block) {
    
    # NSE Setup: Convert the column name (e.g., sex_clean) into a symbol 
    # so we can use it inside tidyverse functions with '!!'
    
    var_sym <- rlang::ensym(var)
    
    # Nested Helper: Standardize cleaning logic across both cohorts 
    # This prevents "logic drift" between the National and Regional columns.
    
    process_vals <- function(dat, use_stoi_filter = FALSE) {
      d <- dat %>%
        transmute(
          value = as.character(!!var_sym),
          
          # For processing the regional st/oi cohorts
          group = if(use_stoi_filter) as.character(oi_st) else "all"
        ) %>%
        
        mutate(
          
          # Handling of NA, Unclassified, NR
          # Convert any "" to actual NAs
          value = case_when(
            is.na(value) | value == "" ~ "not recorded",  # Truly blank
            value == "unclassified" ~ "unclassified",     # Algorithmic failure
            TRUE ~ value                                  # Valid clinical data
          )
        )
      
      # Unknowns: applies toggle to filter out missing values if parameter is FALSE
      
      if (!include_unknown_rows) {
        d <- d %>% filter(!(value %in% c("not recorded", "unclassified")))
      }
      return(d)
    }
    
    # Execute the cleaning logic for both groups
    # 'vals_all' uses the full register (National)
    # 'vals_stoi' uses the filtered register (South Tarawa / Outer Islands)
    
    vals_all  <- process_vals(df_all)
    vals_stoi <- process_vals(df_stoi, use_stoi_filter = TRUE)
    
    # Aggregate counts
    n_all <- vals_all %>% 
      count(value, name = "All_n")
    n_stoi <- vals_stoi %>%
      count(group, value, name = "n") %>%
      pivot_wider(names_from = group, values_from = n, values_fill = 0) %>%
      # Logic change: pivot keys are now lowercase 'st' and 'oi'
      rename(ST_n = any_of("st"), OI_n = any_of("oi"))
    
    # Ensure columns exist even if one region has 0 cases for this entire block
    if (!"ST_n" %in% names(n_stoi)) n_stoi$ST_n <- 0L
    if (!"OI_n" %in% names(n_stoi)) n_stoi$OI_n <- 0L
    
    # Join OI/ST counts to counts for all 
    res <- n_all %>%
      left_join(n_stoi, by = "value") %>%
      mutate(across(ends_with("_n"), ~replace_na(., 0L))) %>%
      
      # Calculate P-values (ST vs OI only)
      mutate(
        p_raw = map2_dbl(ST_n, OI_n, ~get_st_oi_pvalue(.x, denom_st, .y, denom_oi)),
        p_fmt = if_else(p_raw < 0.001, "<0.001", sprintf("%.3f", p_raw)),
        sig   = map_chr(p_raw, format_p_stars)
      )
    
    # Handle Levels and Ordering
    all_found_values <- unique(res$value)
    standard_levels  <- setdiff(all_found_values, c("unclassified", "not recorded"))

    # Factor variables (e.g. age groups): keep the factor's own (natural) order, not alphabetical
    src_levels <- levels(df_all[[rlang::as_name(var_sym)]])
    if (!is.null(src_levels)) {
      standard_levels <- c(intersect(src_levels, standard_levels), setdiff(standard_levels, src_levels))
    }
    final_ordering   <- c(standard_levels, "unclassified", "not recorded")
    
    res <- res %>%
      mutate(value = factor(value, levels = final_ordering)) %>%
      arrange(value)
    
    # 6. Final Formatting
    res %>% 
      transmute(
        Attribute = block, 
        Group     = paste0("  ", label_ki_tb(as.character(value))),
        All       = format_cell(All_n, denom_all), 
        ST        = format_cell(ST_n, denom_st), 
        OI        = format_cell(OI_n, denom_oi),
        P         = replace_na(p_fmt, ""), 
        Sig       = sig,
        # Numeric columns for the companion CSV (dropped before the flextable is built)
        All_n, ST_n, OI_n, p_value = p_raw
      )
  }
  
  # Table Construction 
  
  # All cases
  all_cases <- tibble(
    Attribute = "All cases", 
    Group = "Total registered cases",
    All = format(denom_all, big.mark = ","), 
    ST = format(denom_st, big.mark = ","), 
    OI = format(denom_oi, big.mark = ","),
    P = "", 
    Sig = "",
    All_n = denom_all, ST_n = denom_st, OI_n = denom_oi, p_value = NA_real_
  )
  
  # Sex, age, registration category, PTB/EPTB
  sex_tab <- tab_one(sex_clean, block = "Sex")
  age_tab <- tab_one(age_group_new, block = "Age group")
  cat_tab <- tab_one(cat_clean, block = "Category")
  disease_tab <- tab_one(ptb_eptb, block = "Disease type")
  
  # Bacteriology/DRTB derived columns
  df_all <- df_all %>%
    mutate(
      
      bc_status = case_when(
        bc_cd_dx_comp == "bc" ~ "bc",
        bc_cd_dx_comp == "cd" ~ "cd",
        bc_cd_dx_comp == "unclassified" ~ "unclassified",
        TRUE ~ "not recorded"
      ),
      
      drtb_status = case_when(
        drtb_clean == "drtb" ~ "drtb",
        drtb_clean == "dstb" ~ "dstb",
        drtb_clean == "unclassified" ~ "unclassified",
        TRUE ~ "not recorded"
      )
    )
  
  # Bacteriology and DRTB - add '_status'  columns to df_stoi from df_all idempotently
  df_stoi <- df_stoi %>%
    select(-any_of(c("bc_status", "drtb_status"))) %>%
    left_join(select(df_all, tb_id, bc_status, drtb_status), by = "tb_id")
  
  # Bacteriology, DRTB
  bac_tab <- tab_one(bc_status, block = "Bacteriology")
  dr_tab  <- tab_one(drtb_status, block = "Drug Resistance")
  
  # Outcomes with specific logic for "Treatment successful"
  # We use the raw labels to filter, then let the block engine handle the rest
  outcome_tab_raw <- tab_one(outcome_clean, block = "Outcome") %>%
    mutate(Group = case_when(
      str_detect(Group, "Cured") ~ "    Cured",
      str_detect(Group, "Completed") ~ "    Completed",
      TRUE ~ Group
    ))
  
  # Create the "Treatment successful" summary row
  # This sums 'Cured' and 'Treatment completed' (Levels 1 and 2)
  # Note: Uses the raw counts from df_all and df_stoi to ensure correct p-value calculation
  success_stats <- df_all %>%
    mutate(is_success = outcome_clean %in% c("cured", "completed")) %>%
    group_by(group = "all") %>%
    summarise(n = sum(is_success, na.rm = TRUE), .groups = "drop") %>%
    bind_rows(
      df_stoi %>%
        mutate(is_success = outcome_clean %in% c("cured", "completed")) %>%
        group_by(group = oi_st) %>%
        summarise(n = sum(is_success, na.rm = TRUE), .groups = "drop")
    ) %>%
    pivot_wider(names_from = group, values_from = n) %>%
    rename(All_n = all, ST_n = st, OI_n = oi)
  
  success_row <- success_stats %>%
    mutate(
      p_raw = map2_dbl(ST_n, OI_n, ~get_st_oi_pvalue(.x, denom_st, .y, denom_oi)),
      p_fmt = if_else(p_raw < 0.001, "<0.001", sprintf("%.3f", p_raw)),
      sig_stars = map_chr(p_raw, format_p_stars)
    ) %>%
    transmute(
      Attribute = "Outcome", 
      Group = "  Treatment successful",
      All = format_cell(All_n, denom_all), 
      ST = format_cell(ST_n,  denom_st), 
      OI = format_cell(OI_n,  denom_oi),
      P = p_fmt, 
      Sig = sig_stars,
      All_n, ST_n, OI_n, p_value = p_raw
    )
  
  # Combine success row with the rest of the outcome table
  # We adjust the individual rows to look like sub-categories
  outcome_tab <- bind_rows(success_row, outcome_tab_raw)
  
  # Final Assembly
  
  final_df_num <- bind_rows(
    all_cases, 
    sex_tab, 
    age_tab, 
    cat_tab, 
    disease_tab, 
    bac_tab, 
    dr_tab, 
    outcome_tab)
  
  # Formatted table (feeds the flextable) and numeric table (feeds the companion CSV)
  final_df <- final_df_num %>% select(Attribute, Group, All, ST, OI, P, Sig)

  data_numeric <- final_df_num %>%
    transmute(
      attribute = Attribute, group = str_trim(Group),
      all_n = All_n, all_denom = denom_all,
      st_n = ST_n,   st_denom = denom_st,
      oi_n = OI_n,   oi_denom = denom_oi,
      p_value_st_vs_oi = p_value
    )

  ft_obj <- final_df %>%
    as_grouped_data(groups = "Attribute") %>%
    as_flextable(hide_grouplabel = TRUE) %>%
    set_header_labels(Group = "Attribute", All = "Total*", ST = "South Tarawa", OI = "Outer Islands", P = "p-value**", Sig = "") %>%
    add_footer_lines(paste0("* n unclassified geography = ", n_unclassified_geo)) %>%
    add_footer_lines("** p-value indicates difference in proportions between South Tarawa and Outer Islands (Chi-squared test). Significance: * p<0.05, ** p<0.01, *** p<0.001.") %>%
    style_ki_table(caption = paste("Demographic and clinical characteristics of TB cases,", year_min, "–", year_max)) %>% 
    align(j = 2:5, align = "center", part = "all") %>%
    width(j = 5, width = 0.7) %>%
    width(j = 6, width = 0.3) %>%
    bold(i = ~ !is.na(Attribute)) # Bold the block headers
  
  return(list(
    data = final_df, 
    data_numeric = data_numeric,
    ft = ft_obj, 
    metadata = list(
      years = c(year_min, year_max), 
      n_total = denom_all,
      n_st = denom_st,
      n_oi = denom_oi,
      n_unclassified_geo = n_unclassified_geo
    )
  ))
}




# CNR Calculation and Plotting -----------------------------------------

## Tables -------------

build_cnr_tables <- function(
    reg_clean, 
    pop_est_data, 
    geo_levels = c("national", "division", "oi_st", "island", "council", "village"), 
    exclude_geos = c("unclassified"),
    year_start = 1998,
    year_end = 2024
) {
  
  years_range <- year_start:year_end
  
  # Map pop-geo-names to reg-column-names
  reg_col_mapping <- c(
    "national"="kiribati", 
    "division"="division", 
    "oi_st"="oi_st", 
    "island"="island",  
    "council"="tarawa_council", 
    "village"="st_village"
  )
  
  process_tier <- function(tier_name) {
    
    # Get populations for specified geos
    pops <- pop_est_data %>% 
      filter(geo == tier_name, year %in% years_range, !(name %in% exclude_geos))
    
    reg_col <- reg_col_mapping[tier_name]
    cases_raw <- reg_clean %>% filter(reg_year %in% years_range)
    
    # National keeps every case; sub-national tiers drop excluded (unclassified) geographies
    if (tier_name == "national") {
      cases_raw <- cases_raw %>% mutate(target_name = "kiribati")
    } else {
      cases_raw <- cases_raw %>%
        filter(!(island %in% exclude_geos)) %>%
        mutate(target_name = str_to_lower(as.character(.data[[reg_col]])))
    }
    
    # Get cases for specified geos, then aggregate
    cases <- cases_raw %>%
      group_by(year = reg_year, name = target_name, sex = str_to_lower(sex_clean)) %>%
      summarise(cases = n(), .groups = "drop")
    
    cases_total <- cases %>% group_by(year, name) %>% summarise(cases = sum(cases), .groups = "drop") %>% mutate(sex = "total")
    
    # Join cases to pops in long format for specified geos
    full_join(pops, bind_rows(cases, cases_total), by = c("year", "name", "sex")) %>%
      mutate(cases = replace_na(cases, 0), cnr = (cases / population) * 100000) %>%
      filter(!is.na(population)) %>% arrange(name, year, sex)
  }
  
  map(set_names(geo_levels), process_tier)
}

## Plots -------------

build_cnr_plots <- function(
    cnr_list, 
    sex_mode = "total",     # total, split, all
    facet_by_geo = TRUE, 
    national_ref = NULL     # pass cnr_list$national here
) {
  
  make_plot <- function(df, tier_label) {
    if (is.null(df)) return(NULL)
    
    # 1. Prepare Main Plot Data
    plot_data <- df %>%
      filter(case_when(
        sex_mode == "total" ~ sex == "total",
        sex_mode == "split" ~ sex %in% c("male", "female"),
        sex_mode == "all"   ~ sex %in% c("male", "female", "total"),
        TRUE ~ TRUE
      )) %>%
      mutate(
        pretty_name = label_ki_tb(name), 
        pretty_sex  = label_ki_tb(sex)
      )
    
    p <- ggplot(plot_data, aes(x = year, y = cnr))
    
    # 2. Add National Reference (as a ghosted background layer)
    # This plots the national total behind the sub-regional data
    if (!is.null(national_ref)) {
      ref_line_data <- national_ref %>% filter(sex == "total")
      p <- p + geom_line(
        data = ref_line_data, 
        aes(x = year, y = cnr), 
        color = "grey80", linewidth = 0.8, linetype = "dashed", inherit.aes = FALSE
      )
    }
    
    # 3. Apply Aesthetics based on Sex Mode
    if (sex_mode == "total") {
      p <- p + 
        geom_line(aes(color = pretty_name), linewidth = 1) + 
        geom_point(aes(color = pretty_name))
      
    } else if (sex_mode %in% c("split", "all")) {
      # Use color for sex and potentially linetype/size to distinguish 'Total'
      p <- p + 
        geom_line(aes(color = pretty_sex, linetype = pretty_sex, linewidth = pretty_sex)) + 
        geom_point(aes(color = pretty_sex), size = 1.5) +
        scale_linewidth_manual(values = c("Male" = 0.8, "Female" = 0.8, "Total" = 1.2)) +
        scale_linetype_manual(values = c("Male" = "solid", "Female" = "solid", "Total" = "dotted")) +
        scale_color_manual(values = c(
          "Male" = "#2c7bb6",   # Blue
          "Female" = "#d7191c", # Red
          "Total" = "#404040"   # Dark Grey
        ))
    }
    
    # 4. Final Formatting
    p <- p + theme_ki_tb() + 
      labs(
        title = paste("TB CNR:", label_ki_tb(tier_label)), 
        subtitle = paste("Mode:", str_to_title(sex_mode), 
                         if(!is.null(national_ref)) "| Dashed grey: National Total" else ""), 
        y = "Rate per 100,000", x = "Year", 
        color = NULL, linetype = NULL, linewidth = NULL
      )
    
    if (facet_by_geo) {
      p <- p + facet_wrap(~pretty_name)
    }
    
    return(p)
  }
  
  map2(cnr_list, names(cnr_list), make_plot)
}







# Proportion Plots (PTB, BC, Childhood) --------------------------------

build_proportion_data <- function(reg_clean, type = "ptb") {
  years <- get_complete_register_years(reg_clean)
  
  df <- reg_clean %>% 
    filter(reg_year %in% years) %>%
    mutate(is_target = case_when(
      type == "ptb" ~ ptb_eptb == "ptb",
      type == "bc"  ~ bc_cd_dx_comp == "bc",
      type == "child" ~ age_group_10yr == "0-9"
    ))
  
  national <- df %>% group_by(year = reg_year) %>% summarise(n = sum(is_target, na.rm = TRUE), total = n(), prop = n/total) %>% mutate(geo = "national")
  regional <- df %>% filter(oi_st %in% c("st", "oi")) %>% group_by(year = reg_year, geo = oi_st) %>% summarise(n = sum(is_target, na.rm = TRUE), total = n(), prop = n/total)
  
  bind_rows(national, regional) %>% mutate(geo_label = label_ki_tb(geo))
}

plot_proportion_trends <- function(df, type = "ptb") {
  titles <- c("ptb"="Proportion of Pulmonary TB (PTB)", "bc"="Bacteriological Confirmation (BC) Rate", "child"="Proportion of Childhood TB (0-9 years)")
  
  ggplot(df, aes(x = year, y = prop, color = geo_label, group = geo_label)) +
    geom_line(linewidth = 1) + geom_point(size = 2) +
    theme_ki_tb() + scale_y_continuous(labels = percent_format(), limits = c(0, if(type == "child") NA else 1)) +
    scale_color_manual(values = c("Kiribati (National)"="black", "South Tarawa"="#E69F00", "Outer Islands"="#56B4E9")) +
    labs(title = titles[type], x = "Year", y = "Percent", color = NULL)
}

# Monthly Time Series --------------------------------------------------

build_monthly_trend_data <- function(reg_clean, start_date = "1998-01-01", end_date = "2024-12-01", geo_code = NULL) {
  start_d <- as.Date(start_date); end_d <- as.Date(end_date)
  
  df <- reg_clean %>%
    filter(!is.na(date_reg_clean)) %>%
    mutate(month_date = floor_date(date_reg_clean, "month"))
  
  if (!is.null(geo_code)) df <- df %>% filter(oi_st == geo_code)
  
  df %>%
    filter(month_date >= start_d, month_date <= end_d) %>%
    group_by(month_date) %>%
    summarise(n = n()) %>%
    complete(month_date = seq(start_d, end_d, by = "1 month"), fill = list(n = 0))
}

plot_monthly_trend <- function(monthly_data) {
  ggplot(monthly_data, aes(x = month_date, y = n)) +
    geom_line(linewidth = 0.5) + geom_smooth(method = "loess", span = 0.2, color = "red", se = FALSE, linetype = "dashed") +
    theme_ki_tb() + labs(title = "Monthly TB Case Notifications", y = "Count", x = "Month")
}


# Seasonal series from monthly --------------------------------------------------


plot_seasonal_subseries <- function(monthly_data) {
  
  sub_data <- monthly_data %>%
    mutate(
      month_label = lubridate::month(month_date, label = TRUE, abbr = TRUE),
      year = lubridate::year(month_date)
    )
  
  monthly_means <- sub_data %>%
    group_by(month_label) %>%
    summarise(mean_n = mean(n), .groups = "drop")
  
  ggplot(sub_data, aes(x = year, y = n)) +
    # Background line
    geom_line(color = "grey70", linewidth = 0.3) +
    # Add points for clarity in small facets
    geom_point(color = "grey50", size = 0.5) + 
    # Seasonal Mean
    geom_hline(data = monthly_means, aes(yintercept = mean_n), 
               color = "blue", linetype = "dashed", linewidth = 0.6) +
    facet_grid(. ~ month_label) +
    theme_ki_tb() +
    # Standardize Y axis to start at 0
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
    scale_x_continuous(breaks = c(2000, 2010, 2020), labels = c("'00", "'10", "'20")) +
    theme(
      panel.spacing = unit(0.2, "lines"),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 7), # Slightly smaller font
      strip.background = element_rect(fill = "grey95", color = "grey80"),
      panel.border = element_rect(color = "grey90", fill = NA) # Adds definition to facets
    ) +
    labs(
      title = "Seasonal Subseries: TB Notifications by Month",
      subtitle = paste0("Blue dashed line: monthly mean (", 
                        min(sub_data$year), "–", 
                        max(sub_data$year), ")"),
      x = "Year",
      y = "Monthly Notifications"
    )
}




# Population Diagnostic Plots -------------------------------------------

## Rederive Diagnostic Data -------------------------------------------

get_pop_diagnostics <- function(pop_master, mode = "shares", target_geo = "island") {
  
  if (mode == "shares") {
    # Calculate what % of the target geo each 'name' represents per year
    pop_master %>%
      filter(geo == target_geo, sex == "total") %>%
      group_by(year) %>%
      mutate(share_final = population / sum(population, na.rm = TRUE)) %>%
      ungroup()
    
  } else if (mode == "ratios") {
    # Calculate % Male per 'name' per year
    pop_master %>%
      filter(geo == target_geo) %>%
      pivot_wider(names_from = sex, values_from = population) %>%
      mutate(male_pct_final = male / total) %>%
      select(year, name, geo, male_pct_final)
  }
}

## Plot Geographic Shares (Island or Village) --------------------------
plot_pop_shares <- function(share_data, level = "island", exclude_name = NULL) {
  
  # Set aesthetics based on level
  config <- list(
    island = list(fill = "darkseagreen", color = "darkseagreen4", title = "Island Population Shares"),
    village = list(fill = "slategray3", color = "slategray4", title = "South Tarawa Village Shares")
  )[[level]]
  
  df <- share_data
  if (!is.null(exclude_name)) df <- df %>% filter(name != exclude_name)
  
  # Determine census anchor lines based on data availability
  census_years <- if(level == "island") c(1990, 2020) else c(2005, 2020)
  
  ggplot(df, aes(x = year, y = share_final)) +
    geom_area(fill = config$fill, alpha = 0.4) +
    geom_line(color = config$color, linewidth = 0.8) +
    geom_vline(xintercept = census_years, linetype = "dashed", color = "firebrick", alpha = 0.4) +
    facet_wrap(~label_ki_tb(name)) + 
    theme_ki_tb() +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    labs(
      title = config$title,
      subtitle = paste("Dashed lines indicate census anchor years | Level:", str_to_title(level)),
      x = "Year", y = "Share of Total (%)"
    ) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

## Plot Sex Ratio Trends -----------------------------------------------
plot_sex_ratio_diagnostics <- function(ratio_data, target_geo = "island") {
  
  # Set aesthetics
  config <- if(target_geo == "island") {
    list(fill = "darkseagreen", color = "darkseagreen4", vlines = c(1990, 2020))
  } else {
    list(fill = "slategray3", color = "slategray4", vlines = c(2005, 2020))
  }
  
  ratio_data %>%
    filter(geo == target_geo) %>%
    ggplot(aes(x = year, y = male_pct_final)) +
    geom_area(fill = config$fill, alpha = 0.4) +
    geom_line(color = config$color, linewidth = 0.8) +
    geom_hline(yintercept = 0.5, linetype = "dotted", color = "black", alpha = 0.6) +
    geom_vline(xintercept = config$vlines, linetype = "dashed", color = "firebrick", alpha = 0.5) +
    facet_wrap(~label_ki_tb(name)) + 
    theme_ki_tb() +
    coord_cartesian(ylim = c(0.4, 0.6)) + 
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    labs(
      title = paste(str_to_title(target_geo), "Sex Ratios: Percentage Male"),
      subtitle = "Dotted line: 50% parity | Dashed lines: census coverage",
      x = "Year", y = "% Male"
    ) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}






# Companion Aggregate Tables (CSV) -------------------------------------

# Long-format aggregate tables for the Kiribati TB NSP situation analysis.
# No patient-level data: every row is a stratum count, rate or percentage.
# Base columns: year, geo_level, geo, sex, age_group, measure, numerator,
# denominator, value, notes. Table-specific stratum columns (e.g. case_type)
# sit between age_group and measure. All "pct_" measures are on a 0-100 scale.
# Year = registration (notification) year. Zero-count strata are included.

## Helper: column order -------------

finish_long <- function(d, extra = character()) {
  base_cols <- c("year", "geo_level", "geo", "sex", "age_group", "measure",
                 "numerator", "denominator", "value", "notes")
  missing_cols <- setdiff(base_cols, names(d))
  if (length(missing_cols) > 0) d[missing_cols] <- NA
  d %>%
    mutate(notes = as.character(notes)) %>%
    select(year, geo_level, geo, sex, age_group, all_of(extra),
           measure, numerator, denominator, value, notes) %>%
    arrange(geo_level, geo, across(all_of(extra)), age_group, sex, measure, year)
}

## Builder -------------

# reg_clean: cleaned register. cnr_list: output of build_cnr_tables().
# Returns a named list of tibbles, one per CSV.

build_companion_tables <- function(
    reg_clean,
    cnr_list,
    year_start = 1998,
    year_end = 2024
) {
  
  years <- year_start:year_end
  label_missing <- function(x) coalesce(as.character(x), "not recorded")
  
  df <- reg_clean %>%
    mutate(reg_year = suppressWarnings(as.integer(as.character(reg_year)))) %>%
    filter(reg_year %in% years) %>%
    mutate(
      sex_lab = str_to_lower(label_missing(sex_clean)),
      age_lab = label_missing(age_group_who)
    )
  
  # Counts by year x sex (plus a "total" sex row), with optional extra grouping columns
  sex_counts <- function(d, ...) {
    bind_rows(
      d %>% group_by(year = reg_year, sex = sex_lab, ...) %>% summarise(n = n(), .groups = "drop"),
      d %>% group_by(year = reg_year, ...) %>% summarise(n = n(), .groups = "drop") %>% mutate(sex = "total")
    )
  }
  
  national <- list(geo_level = "national", geo = "kiribati")
  
  ## 1. notifications_by_year -------------
  
  nat <- cnr_list$national %>% filter(year %in% years)
  
  n_direct <- sex_counts(df) %>%
    filter(sex %in% c("total", "male", "female")) %>%
    complete(year = years, sex = c("total", "male", "female"), fill = list(n = 0))
  
  notifications_by_year <- bind_rows(
    n_direct %>% transmute(year, sex, measure = "notifications", value = n),
    nat %>% transmute(year, sex, measure = "population", value = population),
    nat %>% transmute(year, sex, measure = "cnr_per_100k",
                      numerator = cases, denominator = population, value = cnr)
  ) %>%
    mutate(geo_level = national$geo_level, geo = national$geo, age_group = "all") %>%
    finish_long()
  
  ## 2. by_geography_year -------------
  
  geo_df <- cnr_list[setdiff(names(cnr_list), "national")] %>%
    bind_rows() %>%
    filter(year %in% years)
  
  by_geography_year <- bind_rows(
    geo_df %>% transmute(year, geo_level = geo, geo = name, sex, measure = "notifications", value = cases),
    geo_df %>% transmute(year, geo_level = geo, geo = name, sex, measure = "cnr_per_100k",
                         numerator = cases, denominator = population, value = cnr)
  ) %>%
    mutate(age_group = "all") %>%
    finish_long()
  
  ## 3. by_age_sex_year -------------
  
  age_lvls <- c(levels(df$age_group_who), "not recorded")
  
  age_counts <- sex_counts(df, age_group = age_lab) %>%
    complete(year = years, sex = c("total", "male", "female", "not recorded"),
             age_group = age_lvls, fill = list(n = 0)) %>%
    group_by(year, sex) %>%
    mutate(denom = sum(n)) %>%
    ungroup() %>%
    mutate(
      # WHO child groups are 0-4 and 5-14
      child_0_14 = case_when(
        age_group %in% c("0-4", "5-14") ~ TRUE,
        age_group %in% c("unclassified", "not recorded") ~ NA,
        TRUE ~ FALSE
      )
    )
  
  by_age_sex_year <- bind_rows(
    age_counts %>% transmute(year, sex, age_group, child_0_14, measure = "notifications", value = n),
    age_counts %>% transmute(year, sex, age_group, child_0_14, measure = "pct_of_sex_notifications",
                             numerator = n, denominator = denom,
                             value = if_else(denom > 0, 100 * n / denom, NA_real_))
  ) %>%
    mutate(geo_level = national$geo_level, geo = national$geo) %>%
    finish_long(extra = "child_0_14")
  
  ## 4. by_bact_site_year -------------
  
  bs <- df %>% mutate(bact_status = label_missing(bc_cd_dx_comp), site = label_missing(ptb_eptb))
  
  bs_counts <- bind_rows(
    bs %>% count(year = reg_year, bact_status, site),
    bs %>% count(year = reg_year, bact_status) %>% mutate(site = "all"),
    bs %>% count(year = reg_year, site) %>% mutate(bact_status = "all"),
    bs %>% count(year = reg_year) %>% mutate(bact_status = "all", site = "all")
  ) %>%
    complete(year = years,
             bact_status = c("bc", "cd", "unclassified", "not recorded", "all"),
             site = c("ptb", "eptb", "unclassified", "not recorded", "all"),
             fill = list(n = 0))
  
  bs_counts <- bs_counts %>%
    left_join(bs_counts %>% filter(bact_status == "all", site == "all") %>% select(year, denom = n), by = "year")
  
  by_bact_site_year <- bind_rows(
    bs_counts %>% transmute(year, bact_status, site, measure = "notifications", value = n),
    bs_counts %>% transmute(year, bact_status, site, measure = "pct_of_year_notifications",
                            numerator = n, denominator = denom,
                            value = if_else(denom > 0, 100 * n / denom, NA_real_))
  ) %>%
    mutate(geo_level = national$geo_level, geo = national$geo, sex = "total", age_group = "all") %>%
    finish_long(extra = c("bact_status", "site"))
  
  ## 5. outcomes_by_year -------------
  
  outcome_lvls <- union(
    c("cured", "completed", "failed", "died", "ltfu", "tf_out", "ne", "sld", "unclassified", "not recorded"),
    label_missing(df$outcome_clean)
  )
  
  oc_base <- df %>%
    mutate(outcome = label_missing(outcome_clean)) %>%
    count(year = reg_year, sex = sex_lab, age_group = age_lab, outcome)
  
  oc_all <- bind_rows(
    oc_base,
    oc_base %>% group_by(year, age_group, outcome) %>% summarise(n = sum(n), .groups = "drop") %>% mutate(sex = "total"),
    oc_base %>% group_by(year, sex, outcome) %>% summarise(n = sum(n), .groups = "drop") %>% mutate(age_group = "all"),
    oc_base %>% group_by(year, outcome) %>% summarise(n = sum(n), .groups = "drop") %>% mutate(sex = "total", age_group = "all")
  ) %>%
    filter(sex %in% c("total", "male", "female")) %>%
    complete(year = years, sex = c("total", "male", "female"),
             age_group = c("all", age_lvls), outcome = outcome_lvls, fill = list(n = 0)) %>%
    group_by(year, sex, age_group) %>%
    mutate(denom = sum(n)) %>%
    ungroup()
  
  # Derived outcome: treatment success = cured + completed
  oc_success <- oc_all %>%
    group_by(year, sex, age_group) %>%
    summarise(n = sum(n[outcome %in% c("cured", "completed")]), denom = first(denom), .groups = "drop") %>%
    mutate(outcome = "treatment_success")
  
  oc_all <- bind_rows(oc_all, oc_success)
  
  outcomes_by_year <- bind_rows(
    oc_all %>% transmute(year, sex, age_group, outcome, measure = "notifications", value = n),
    oc_all %>% transmute(year, sex, age_group, outcome, measure = "pct_of_notifications",
                         numerator = n, denominator = denom,
                         value = if_else(denom > 0, 100 * n / denom, NA_real_))
  ) %>%
    mutate(geo_level = national$geo_level, geo = national$geo) %>%
    finish_long(extra = "outcome")
  
  ## 6. case_type_year -------------
  
  cat_found <- unique(na.omit(as.character(df$cat_clean)))
  cat_main  <- c("new", "relapse", "failure", "ltfu", "tf_in", "other")
  cat_lvls  <- c(cat_main, setdiff(cat_found, cat_main), "not recorded")
  
  ct_counts <- df %>%
    mutate(case_type = label_missing(cat_clean)) %>%
    count(year = reg_year, case_type) %>%
    complete(year = years, case_type = cat_lvls, fill = list(n = 0)) %>%
    group_by(year) %>%
    mutate(denom = sum(n)) %>%
    ungroup()
  
  case_type_year <- bind_rows(
    ct_counts %>% transmute(year, case_type, measure = "notifications", value = n),
    ct_counts %>% transmute(year, case_type, measure = "pct_of_year_notifications",
                            numerator = n, denominator = denom,
                            value = if_else(denom > 0, 100 * n / denom, NA_real_))
  ) %>%
    mutate(geo_level = national$geo_level, geo = national$geo, sex = "total", age_group = "all") %>%
    finish_long(extra = "case_type")
  
  ## 7. data_completeness -------------
  
  completeness_vars <- c("sex_clean", "age_clean", "age_group_who", "date_reg_clean",
                         "oi_st", "island", "st_village", "ptb_eptb", "bc_cd_dx_comp",
                         "drtb_clean", "cat_clean", "outcome_clean")
  
  completeness <- map_dfr(completeness_vars, function(v) {
    # st_village only applies to South Tarawa notifications
    d <- if (v == "st_village") df %>% filter(oi_st %in% "st") else df
    d %>%
      mutate(.val = as.character(.data[[v]])) %>%
      group_by(year = reg_year) %>%
      summarise(n_total = n(), n_missing = sum(is.na(.val)),
                n_unclassified = sum(.val %in% "unclassified"), .groups = "drop") %>%
      complete(year = years, fill = list(n_total = 0, n_missing = 0, n_unclassified = 0)) %>%
      mutate(variable = v,
             notes = if (v == "st_village") "denominator = South Tarawa notifications only" else NA_character_)
  })
  
  data_completeness <- bind_rows(
    completeness %>% transmute(year, variable, notes, measure = "pct_missing",
                               numerator = n_missing, denominator = n_total,
                               value = if_else(n_total > 0, 100 * n_missing / n_total, NA_real_)),
    completeness %>% transmute(year, variable, notes, measure = "pct_unclassified",
                               numerator = n_unclassified, denominator = n_total,
                               value = if_else(n_total > 0, 100 * n_unclassified / n_total, NA_real_))
  ) %>%
    mutate(geo_level = national$geo_level, geo = national$geo, sex = "total", age_group = "all") %>%
    finish_long(extra = "variable")
  
  list(
    notifications_by_year = notifications_by_year,
    by_geography_year     = by_geography_year,
    by_age_sex_year       = by_age_sex_year,
    by_bact_site_year     = by_bact_site_year,
    outcomes_by_year      = outcomes_by_year,
    case_type_year        = case_type_year,
    data_completeness     = data_completeness
  )
}


# Tables README -------------------------------------------------------

# Writes tables/README.md: one line per CSV plus run metadata.
# Years covered per CSV are read from the CSVs themselves.

write_tables_readme <- function(
    tables_dir,
    reg_clean,
    pop_master,
    current_ref,
    year_start = 1998,
    year_end = 2024
) {
  
  # Metadata
  
  register_file <- list.files(here::here("data-raw", "register"), pattern = "\\.xlsx?$")[1]
  rec_code      <- str_match(current_ref, "rec_(\\d{6})")[, 2]
  rec_date      <- if (is.na(rec_code)) "not parsed from file name" else format(as.Date(rec_code, "%y%m%d"))
  reg_years     <- range(as.integer(reg_clean$reg_year), na.rm = TRUE)
  census_years  <- read_csv(here::here("data-raw", "pop_census_long.csv"), show_col_types = FALSE) %>%
    pull(year) %>% unique() %>% sort()
  
  # Catalog of CSVs
  
  tiers <- c("national", "division", "oi_st", "island", "council", "village")
  pop_denom <- "Annual population estimates (data-processed/annual_population_estimates.qs2)"
  
  catalog <- bind_rows(
    tibble(
      file = c("notifications_by_year.csv", "by_geography_year.csv", "by_age_sex_year.csv",
               "by_bact_site_year.csv", "outcomes_by_year.csv", "case_type_year.csv",
               "data_completeness.csv"),
      contents = c(
        "National notifications, population and CNR per 100,000, by year and sex (total/male/female).",
        "Notifications and CNR per 100,000 by year, sex and geography (division, oi_st, island, council, village); zero-count strata included.",
        "Notifications by WHO age group x sex x year, with child_0_14 flag (TRUE for 0-4 and 5-14), and % age distribution within each sex.",
        "Notifications by bacteriological status (bc = confirmed, cd = clinically diagnosed) x site (ptb/eptb) x year; 'all' rows are margins.",
        "Treatment outcomes by registration year, overall and by sex x WHO age group; treatment_success = cured + completed.",
        "Notifications by registration category (new, relapse, failure, ltfu, tf_in, other) x year.",
        "Number and % missing (NA) or 'unclassified' per key register variable per year."
      ),
      denominator = c(
        paste0(pop_denom, "; 'notifications' rows have none."),
        paste0(pop_denom, " for the geography and sex."),
        "None for counts (no age-specific population, so no age-specific CNR); pct denominator = all notifications of that sex in that year.",
        "pct denominator = all notifications in that year.",
        "pct denominator = all notifications in the stratum-year, including 'not recorded' and 'ne'.",
        "pct denominator = all notifications in that year.",
        "Denominator = notifications that year (South Tarawa only for st_village)."
      ),
      caveats = c(
        "National numerator includes every register row, including those with unclassified geography.",
        "Rows with unclassified or missing geography appear in no geography. Island, council and village populations are modelled, so small-area CNRs are indicative.",
        "Not-recorded age/sex strata shown explicitly.",
        "'not recorded' = blank in register (bc_cd_dx_comp). Proportions use all notifications as denominator, matching the plot_trend_* figures.",
        "Cohort year = registration year, not treatment start year. Recent years may include unevaluated outcomes ('not recorded').",
        "Not recorded = blank category in register.",
        "Percent on a 0-100 scale."
      )
    ),
    tibble(
      file = "table_1_demographics.csv",
      contents = "Numeric version of Table 1: n and denominators for All, South Tarawa and Outer Islands; p-value is ST vs OI (chi-squared).",
      denominator = "Total registered cases; ST and OI columns use cases with classified geography only.",
      caveats = "Covers every register year in the run, including the partial latest year."
    ),
    expand_grid(tier = tiers, mode = c("total", "sex")) %>%
      transmute(
        file = paste0("plot_cnr_", mode, "_", tier, ".csv"),
        contents = if_else(mode == "total",
                           paste0("CNR data behind plot_cnr_total_", tier, ".png (male, female and total)."),
                           paste0("CNR data behind plot_cnr_sex_", tier, ".png (male and female only).")),
        denominator = pop_denom,
        caveats = "Sub-national tiers exclude rows with unclassified or missing geography; the national tier includes all rows."
      ),
    tibble(
      file = c("plot_trend_ptb.csv", "plot_trend_bc.csv", "plot_trend_child.csv"),
      contents = c("Proportion pulmonary TB by year (national, ST, OI).",
                   "Proportion bacteriologically confirmed by year (national, ST, OI).",
                   "Proportion aged 0-9 by year (national, ST, OI)."),
      denominator = "All notifications that year (ST/OI: those with classified geography).",
      caveats = "prop is a 0-1 fraction, as plotted."
    ),
    tibble(
      file = c("plot_trend_monthly.csv", "plot_trend_seasonal.csv"),
      contents = c("Monthly notification counts (by date registered).",
                   "Same monthly counts with calendar month and the per-month mean used in the seasonal plot."),
      denominator = "None.",
      caveats = "Months after the last register entry are zero-filled, so the latest partial year is understated."
    ),
    tibble(
      file = c("diag_island_shares.csv", "diag_village_shares.csv",
               "diag_island_sex_ratios.csv", "diag_village_sex_ratios.csv"),
      contents = c("Island share of national population by year (population model diagnostic).",
                   "South Tarawa village share of South Tarawa population by year (diagnostic).",
                   "Island % male by year (diagnostic).",
                   "South Tarawa village % male by year (diagnostic)."),
      denominator = "Modelled population estimates.",
      caveats = "Includes geographies left out of the diagnostic plots (south tarawa, betio)."
    )
  )
  
  # Years covered per CSV (read from the files)
  
  csv_files <- list.files(tables_dir, pattern = "\\.csv$")
  
  years_of <- function(f) {
    d <- read_csv(file.path(tables_dir, f), show_col_types = FALSE, n_max = Inf,
                  col_select = any_of(c("year", "month_date")))
    if ("year" %in% names(d)) paste(range(d$year, na.rm = TRUE), collapse = "-")
    else if ("month_date" %in% names(d)) paste(format(range(d$month_date, na.rm = TRUE), "%Y-%m"), collapse = " to ")
    else "n/a"
  }
  
  lines <- catalog %>%
    filter(file %in% csv_files) %>%
    mutate(line = paste0("- `", file, "`: ", contents, " Denominator: ", denominator,
                         " Caveats: ", caveats, " Years: ", map_chr(file, years_of), "."))
  
  undocumented <- setdiff(csv_files, catalog$file)
  
  readme <- c(
    "# Companion aggregate tables",
    "",
    "Aggregate CSVs only: no patient-level data. Year = registration (notification) year unless stated.",
    "",
    "## Run metadata",
    "",
    paste0("- Run date: ", format(Sys.Date())),
    paste0("- Register file: ", register_file, " (reference slug: ", current_ref, ")"),
    paste0("- Register date received: ", rec_date, " (parsed from 'rec' code in file name)"),
    paste0("- Register years present: ", reg_years[1], "-", reg_years[2], " (latest year is partial)"),
    paste0("- Annual tables cover: ", year_start, "-", year_end, " (last complete year); see Years on each line below"),
    paste0("- Population source: data-raw/pop_census_long.csv (census years ",
           paste(census_years, collapse = ", "), "); annual estimates ",
           min(pop_master$year), "-", max(pop_master$year), "."),
    "- Population method (R/04_island_pop_est_shareshift.R): national totals from a log-linear (exponential) regression on census totals; island and village shares interpolated linearly between census points, extrapolated beyond them with a dampened trend and re-normalised; village shares are of the South Tarawa total; divisions, councils and OI/ST are roll-ups of islands and villages; sex split from % male interpolated linearly.",
    "- Long-format columns: year, geo_level, geo, sex, age_group, [table-specific stratum columns], measure, numerator, denominator, value, notes. `pct_` measures are 0-100; `cnr_per_100k` is per 100,000.",
    "",
    "## Files",
    "",
    lines$line,
    if (length(undocumented) > 0) c("", paste0("Undocumented files: ", paste(undocumented, collapse = ", ")))
  )
  
  writeLines(readme, file.path(tables_dir, "README.md"))
  invisible(readme)
}
