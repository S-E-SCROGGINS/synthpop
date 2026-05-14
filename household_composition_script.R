suppressPackageStartupMessages({
  library(tidyverse)
  library(tidycensus)
  library(PopulateR)
  library(furrr)
  library(future)
})

options(scipen = 999)

# ============================================================
# CONFIG
# ============================================================
YEAR  <- 2023
SURVEY <- "acs5"

# Household size handling for 7+ bucket
HH7PLUS_MIN <- 7L
HH7PLUS_MAX <- 10L

# Income groups
INC_BREAKS <- c(0, 35000, 75000, 150000, Inf)
INC_LABELS <- c("<$35k", "$35k–$74,999", "$75k–$149,999", "$150k+")

# Parallel setup
N_WORKERS <- max(1, parallel::detectCores() - 1)

# ============================================================
# HELPERS
# ============================================================
as_n0 <- function(x) pmax(as.integer(round(x)), 0L)

balance_hh_sizes <- function(sizes, target_total, min_size = 1L, max_size = 10L) {
  sizes <- as.integer(sizes)
  cur <- sum(sizes)
  
  if (cur == target_total) return(sizes)
  
  if (cur < target_total) {
    add <- target_total - cur
    idx <- which(sizes < max_size)
    if (length(idx) == 0) return(sizes)
    picks <- sample(idx, size = add, replace = TRUE)
    sizes[picks] <- sizes[picks] + 1L
    return(sizes)
  }
  
  sub <- cur - target_total
  idx <- which(sizes > min_size)
  if (length(idx) == 0) return(sizes)
  picks <- sample(idx, size = sub, replace = TRUE)
  sizes[picks] <- sizes[picks] - 1L
  sizes
}

ensure_seats <- function(sizes, target_total, max_size) {
  sizes <- as.integer(sizes)
  gap <- target_total - sum(sizes)
  if (gap <= 0) return(sizes)
  
  growable <- which(sizes < max_size)
  
  if (length(growable) == 0) {
    picks <- sample(seq_along(sizes), size = gap, replace = TRUE)
    sizes[picks] <- sizes[picks] + 1L
    return(sizes)
  }
  
  picks <- sample(growable, size = gap, replace = TRUE)
  sizes[picks] <- sizes[picks] + 1L
  sizes
}

balance_hh_sizes_with_mins <- function(sizes, mins, target_total, max_size = 10L) {
  sizes <- as.integer(sizes)
  mins  <- as.integer(mins)
  
  sizes <- pmax(sizes, mins)
  cur <- sum(sizes)
  
  if (cur == target_total) return(sizes)
  
  if (cur > target_total) {
    sub <- cur - target_total
    idx <- which(sizes > mins)
    if (length(idx) == 0) return(sizes)
    
    picks <- sample(idx, size = sub, replace = TRUE)
    for (j in picks) {
      if (sizes[j] > mins[j]) sizes[j] <- sizes[j] - 1L
    }
    return(sizes)
  }
  
  add <- target_total - cur
  idx <- which(sizes < max_size)
  if (length(idx) == 0) return(sizes)
  
  picks <- sample(idx, size = add, replace = TRUE)
  sizes[picks] <- sizes[picks] + 1L
  sizes
}

# ============================================================
# B01001 metadata
# ============================================================
build_b01001_meta <- function() {
  male_vars   <- sprintf("B01001_%03d", 3:25)
  female_vars <- sprintf("B01001_%03d", 27:49)
  
  lower <- c(0,5,10,15,18,20,21,22,25,30,35,40,45,50,55,60,62,65,67,70,75,80,85)
  upper <- c(4,9,14,17,19,20,21,24,29,34,39,44,49,54,59,61,64,66,69,74,79,84,95)
  
  tibble(
    variable = c(male_vars, female_vars),
    gender = c(rep("m", 23), rep("f", 23)),
    lower_age = rep(lower, 2),
    upper_age = rep(upper, 2)
  )
}

# ============================================================
# Income metadata parsing
# ============================================================
parse_income_bounds <- function(label) {
  lab <- tolower(label)
  lab <- stringr::str_replace_all(lab, "estimate!!total!!", "")
  lab <- stringr::str_squish(lab)
  
  if (stringr::str_detect(lab, "less than \\$")) {
    upper <- readr::parse_number(stringr::str_extract(lab, "\\$[0-9,]+"))
    return(tibble(lower = 0, upper = upper - 1))
  }
  
  if (stringr::str_detect(lab, "or more")) {
    lower <- readr::parse_number(stringr::str_extract(lab, "\\$[0-9,]+"))
    return(tibble(lower = lower, upper = NA_real_))
  }
  
  if (stringr::str_detect(lab, "to")) {
    nums <- readr::parse_number(stringr::str_extract_all(lab, "[0-9,]+")[[1]])
    if (length(nums) >= 2) return(tibble(lower = nums[1], upper = nums[2]))
  }
  
  tibble(lower = NA_real_, upper = NA_real_)
}

income_midpoint <- function(lower, upper) {
  if (is.na(lower) && is.na(upper)) return(NA_real_)
  if (!is.na(lower) && !is.na(upper)) return((lower + upper) / 2)
  if (!is.na(lower) && is.na(upper)) return(lower * 1.15)
  NA_real_
}

# ============================================================
# Expand people from B01001
# ============================================================
expand_people_b01001 <- function(df_bins, geoid, b01001_meta) {
  ppl0 <- df_bins %>%
    left_join(b01001_meta, by = "variable") %>%
    mutate(n = as_n0(estimate)) %>%
    filter(n > 0, !is.na(gender), !is.na(lower_age), !is.na(upper_age)) %>%
    transmute(GEOID, gender, lower_age, upper_age, n) %>%
    tidyr::uncount(weights = n, .id = "row_in_bin") %>%
    mutate(person_id = paste0(geoid, "_P_", row_number()))
  
  if (nrow(ppl0) == 0) {
    return(tibble(
      GEOID = character(),
      person_id = character(),
      gender = character(),
      age = integer()
    ))
  }
  
  pyr <- df_bins %>%
    left_join(b01001_meta, by = "variable") %>%
    mutate(n = as_n0(estimate)) %>%
    filter(n > 0, !is.na(gender), !is.na(lower_age), !is.na(upper_age)) %>%
    distinct(gender, lower_age, upper_age, n) %>%
    mutate(Age = map2(lower_age, upper_age, ~ seq(.x, .y))) %>%
    tidyr::unnest(Age) %>%
    group_by(gender, lower_age, upper_age) %>%
    mutate(
      k = n(),
      base = n %/% k,
      rem  = n %% k,
      Value = base + as.integer(row_number() <= rem)
    ) %>%
    ungroup() %>%
    group_by(gender, Age) %>%
    summarise(Value = sum(Value), .groups = "drop") %>%
    filter(Value > 0)
  
  if (nrow(pyr) == 0) {
    return(
      ppl0 %>%
        mutate(age = map2_int(lower_age, upper_age, ~ sample(.x:.y, 1))) %>%
        select(GEOID, person_id, gender, age)
    )
  }
  
  out <- tryCatch(
    PopulateR::agedis(
      individuals = ppl0,
      indsx = "gender",
      minage = "lower_age",
      maxage = "upper_age",
      pyramid = pyr,
      pyrsx = "gender",
      pyrage = "Age",
      pyrcount = "Value",
      agevarname = "age",
      userseed = 100
    ) %>% select(GEOID, person_id, gender, age),
    error = function(e) NULL
  )
  
  if (is.null(out) || nrow(out) == 0) {
    out <- ppl0 %>%
      mutate(age = map2_int(lower_age, upper_age, ~ sample(.x:.y, 1))) %>%
      select(GEOID, person_id, gender, age)
  }
  
  out
}

# ============================================================
# Main function: synthesize one state
# ============================================================
synth_state_population <- function(
    STATE,
    YEAR = 2023,
    SURVEY = "acs5",
    N_TEST_TRACTS = NULL,
    output_dir = getwd(),
    save_output = TRUE,
    return_output = TRUE,
    seed = 123
) {
  
  set.seed(seed)
  
  message("--------------------------------------------------")
  message("Synthesizing state: ", STATE)
  message("Year: ", YEAR, " | Survey: ", SURVEY)
  message("--------------------------------------------------")
  
  # ----------------------------------------------------------
  # Metadata loaded ONCE
  # ----------------------------------------------------------
  b01001_meta <- build_b01001_meta()
  b01001_vars <- unique(b01001_meta$variable)
  
  vars_meta <- load_variables(YEAR, SURVEY, cache = TRUE) %>%
    transmute(
      variable = name,
      raw_label = label,
      label = tolower(label)
    )
  
  b11016_meta <- vars_meta %>%
    filter(str_detect(variable, "^B11016_\\d{3}$")) %>%
    select(variable, label)
  
  hh_type_meta <- vars_meta %>%
    filter(str_detect(variable, "^B11001_\\d{3}$") | str_detect(variable, "^B11003_\\d{3}$")) %>%
    select(variable, label)
  
  b19001_meta <- vars_meta %>%
    filter(str_detect(variable, "^B19001_\\d{3}$")) %>%
    transmute(variable, income_label = raw_label) %>%
    mutate(
      bounds = map(income_label, parse_income_bounds),
      lower = map_dbl(bounds, "lower"),
      upper = map_dbl(bounds, "upper"),
      income_mid = map2_dbl(lower, upper, income_midpoint),
      income_group = cut(
        pmax(lower, 0),
        breaks = INC_BREAKS,
        labels = INC_LABELS,
        right = FALSE,
        include.lowest = TRUE
      ) %>% as.character()
    ) %>%
    select(variable, income_label, lower, upper, income_mid, income_group)
  
  # ----------------------------------------------------------
  # Pull ACS tables for one state
  # ----------------------------------------------------------
  message("Pulling ACS tables...")
  
  acs_b01001 <- get_acs(
    geography = "tract", state = STATE, year = YEAR, survey = SURVEY,
    variables = b01001_vars, geometry = FALSE, cache_table = TRUE
  ) %>%
    select(GEOID, variable, estimate)
  
  acs_b01003 <- get_acs(
    geography = "tract", state = STATE, year = YEAR, survey = SURVEY,
    variables = "B01003_001", geometry = FALSE, cache_table = TRUE
  ) %>%
    transmute(GEOID, total_pop = as_n0(estimate))
  
  acs_b26001 <- get_acs(
    geography = "tract", state = STATE, year = YEAR, survey = SURVEY,
    variables = "B26001_001", geometry = FALSE, cache_table = TRUE
  ) %>%
    transmute(GEOID, gq_pop = as_n0(estimate))
  
  acs_b11016 <- get_acs(
    geography = "tract", state = STATE, year = YEAR, survey = SURVEY,
    table = "B11016", geometry = FALSE, cache_table = TRUE
  ) %>%
    select(GEOID, variable, estimate)
  
  acs_b11001 <- get_acs(
    geography = "tract", state = STATE, year = YEAR, survey = SURVEY,
    table = "B11001", geometry = FALSE, cache_table = TRUE
  ) %>%
    select(GEOID, variable, estimate)
  
  acs_b11003 <- get_acs(
    geography = "tract", state = STATE, year = YEAR, survey = SURVEY,
    table = "B11003", geometry = FALSE, cache_table = TRUE
  ) %>%
    select(GEOID, variable, estimate)
  
  acs_b19001 <- get_acs(
    geography = "tract", state = STATE, year = YEAR, survey = SURVEY,
    table = "B19001", geometry = FALSE, cache_table = TRUE
  ) %>%
    select(GEOID, variable, estimate)
  
  # ----------------------------------------------------------
  # Optional test subset
  # ----------------------------------------------------------
  if (!is.null(N_TEST_TRACTS)) {
    set.seed(seed)
    test_tracts <- acs_b01001 %>%
      distinct(GEOID) %>%
      slice_sample(n = min(N_TEST_TRACTS, n()), replace = FALSE) %>%
      pull(GEOID)
    
    acs_b01001 <- acs_b01001 %>% filter(GEOID %in% test_tracts)
    acs_b01003 <- acs_b01003 %>% filter(GEOID %in% test_tracts)
    acs_b26001 <- acs_b26001 %>% filter(GEOID %in% test_tracts)
    acs_b11016 <- acs_b11016 %>% filter(GEOID %in% test_tracts)
    acs_b11001 <- acs_b11001 %>% filter(GEOID %in% test_tracts)
    acs_b11003 <- acs_b11003 %>% filter(GEOID %in% test_tracts)
    acs_b19001 <- acs_b19001 %>% filter(GEOID %in% test_tracts)
  } else {
    test_tracts <- sort(unique(acs_b01001$GEOID))
  }
  
  message("Number of tracts to synthesize: ", length(test_tracts))
  
  # ----------------------------------------------------------
  # Household-only tract population
  # ----------------------------------------------------------
  tract_pop <- acs_b01003 %>%
    left_join(acs_b26001, by = "GEOID") %>%
    mutate(
      gq_pop = coalesce(gq_pop, 0L),
      hh_pop = pmax(total_pop - gq_pop, 0L)
    )
  
  hh_pop_lookup <- setNames(tract_pop$hh_pop, tract_pop$GEOID)
  
  # ----------------------------------------------------------
  # Adjust B01001 to household population
  # ----------------------------------------------------------
  adjust_b01001_to_household_pop <- function(df, geoid) {
    if (is.null(df) || nrow(df) == 0) {
      return(tibble(GEOID = geoid, variable = character(), estimate = integer()))
    }
    
    target <- hh_pop_lookup[[geoid]]
    if (length(target) == 0 || is.na(target)) target <- 0L
    
    cur <- sum(as.numeric(df$estimate), na.rm = TRUE)
    
    if (cur <= 0 || target <= 0) {
      return(df %>% transmute(GEOID, variable, estimate = 0L))
    }
    
    w <- df$estimate / cur
    raw <- w * target
    base <- floor(raw)
    rem <- target - sum(base)
    
    frac <- raw - base
    ord <- order(frac, decreasing = TRUE)
    
    adj <- base
    if (rem > 0) {
      take <- ord[seq_len(min(rem, length(ord)))]
      adj[take] <- adj[take] + 1L
    }
    
    df %>%
      transmute(GEOID, variable, estimate = as.integer(pmax(adj, 0L)))
  }
  
  # ----------------------------------------------------------
  # Enrich ACS tables ONCE
  # ----------------------------------------------------------
  acs_b11016_enriched <- acs_b11016 %>%
    left_join(b11016_meta, by = "variable")
  
  acs_b11001_enriched <- acs_b11001 %>%
    left_join(hh_type_meta, by = "variable")
  
  acs_b11003_enriched <- acs_b11003 %>%
    left_join(hh_type_meta, by = "variable")
  
  acs_b19001_enriched <- acs_b19001 %>%
    left_join(b19001_meta, by = "variable") %>%
    mutate(n = as_n0(estimate)) %>%
    filter(variable != "B19001_001")
  
  # ----------------------------------------------------------
  # Household totals lookup
  # ----------------------------------------------------------
  hh_total <- acs_b11016 %>%
    filter(variable == "B11016_001") %>%
    transmute(GEOID, total_hh = as_n0(estimate))
  
  hh_total_lookup <- setNames(hh_total$total_hh, hh_total$GEOID)
  
  # ----------------------------------------------------------
  # Household size distribution
  # ----------------------------------------------------------
  hh_size_dist <- acs_b11016_enriched %>%
    mutate(
      hh_size = case_when(
        str_detect(label, "1-person household") ~ 1L,
        str_detect(label, "2-person household") ~ 2L,
        str_detect(label, "3-person household") ~ 3L,
        str_detect(label, "4-person household") ~ 4L,
        str_detect(label, "5-person household") ~ 5L,
        str_detect(label, "6-person household") ~ 6L,
        str_detect(label, "7-or-more person household") ~ 7L,
        TRUE ~ NA_integer_
      ),
      n = as_n0(estimate)
    ) %>%
    filter(!is.na(hh_size)) %>%
    group_by(GEOID, hh_size) %>%
    summarise(n = sum(n), .groups = "drop")
  
  hh_size_by_tract <- split(hh_size_dist, hh_size_dist$GEOID)
  
  sample_hh_sizes <- function(geoid, n_hh, target_people) {
    df <- hh_size_by_tract[[geoid]]
    
    if (is.null(df) || nrow(df) == 0 || sum(df$n) <= 0) {
      sizes <- rep(1L, n_hh)
    } else {
      p <- df$n / sum(df$n)
      sizes <- sample(df$hh_size, size = n_hh, replace = TRUE, prob = p)
      sizes <- ifelse(
        sizes == 7L,
        sample(HH7PLUS_MIN:HH7PLUS_MAX, size = n_hh, replace = TRUE),
        sizes
      )
      sizes <- as.integer(sizes)
    }
    
    balance_hh_sizes(
      sizes,
      target_total = target_people,
      min_size = 1L,
      max_size = HH7PLUS_MAX
    )
  }
  
  # ----------------------------------------------------------
  # Income distributions
  # ----------------------------------------------------------
  income_dist <- acs_b19001_enriched %>%
    filter(!is.na(lower), n > 0) %>%
    select(GEOID, variable, income_label, income_group, lower, upper, income_mid, n)
  
  income_group_dist <- income_dist %>%
    group_by(GEOID, income_group) %>%
    summarise(n = sum(n), .groups = "drop") %>%
    group_by(GEOID) %>%
    mutate(p = n / sum(n)) %>%
    ungroup()
  
  income_group_by_tract <- split(income_group_dist, income_group_dist$GEOID)
  income_detail_by_tract <- split(income_dist, income_dist$GEOID)
  
  sample_hh_income <- function(geoid, n_hh) {
    gdf <- income_group_by_tract[[geoid]]
    ddf <- income_detail_by_tract[[geoid]]
    
    if (is.null(gdf) || nrow(gdf) == 0 || sum(gdf$n) <= 0) {
      return(tibble(
        income_group = rep(NA_character_, n_hh),
        income_label = rep(NA_character_, n_hh),
        income_mid   = rep(NA_real_, n_hh)
      ))
    }
    
    g_picks <- sample(gdf$income_group, size = n_hh, replace = TRUE, prob = gdf$p)
    
    out <- vector("list", length = n_hh)
    
    for (i in seq_len(n_hh)) {
      g <- g_picks[i]
      df <- ddf %>% filter(income_group == g)
      
      if (nrow(df) == 0 || sum(df$n) <= 0) {
        out[[i]] <- tibble(
          income_group = g,
          income_label = NA_character_,
          income_mid = NA_real_
        )
      } else {
        p <- df$n / sum(df$n)
        j <- sample(seq_len(nrow(df)), size = 1, replace = TRUE, prob = p)
        out[[i]] <- tibble(
          income_group = g,
          income_label = df$income_label[j],
          income_mid = df$income_mid[j]
        )
      }
    }
    
    bind_rows(out)
  }
  
  # ----------------------------------------------------------
  # Split big tract tables ONCE
  # ----------------------------------------------------------
  b01001_by_tract_raw <- split(acs_b01001, acs_b01001$GEOID)
  b11001_by_tract <- split(acs_b11001_enriched, acs_b11001_enriched$GEOID)
  b11003_by_tract <- split(acs_b11003_enriched, acs_b11003_enriched$GEOID)
  
  # pre-adjust B01001 once
  message("Adjusting B01001 to household population...")
  acs_b01001_adj_list <- future_map(
    test_tracts,
    function(g) adjust_b01001_to_household_pop(b01001_by_tract_raw[[g]], g),
    .options = furrr_options(seed = TRUE),
    .progress = TRUE
  )
  names(acs_b01001_adj_list) <- test_tracts
  
  # ----------------------------------------------------------
  # Household type distribution
  # ----------------------------------------------------------
  make_hh_type_dist <- function(geoid) {
    b11001_g <- b11001_by_tract[[geoid]]
    b11003_g <- b11003_by_tract[[geoid]]
    
    if (is.null(b11001_g)) b11001_g <- tibble(variable = character(), label = character(), estimate = integer())
    if (is.null(b11003_g)) b11003_g <- tibble(variable = character(), label = character(), estimate = integer())
    
    nf_alone <- b11001_g %>%
      filter(str_detect(label, "nonfamily households") &
               str_detect(label, "householder living alone")) %>%
      summarise(n = sum(as_n0(estimate))) %>%
      pull(n)
    if (length(nf_alone) == 0) nf_alone <- 0L
    
    nf_not_alone <- b11001_g %>%
      filter(str_detect(label, "nonfamily households") &
               str_detect(label, "householder not living alone")) %>%
      summarise(n = sum(as_n0(estimate))) %>%
      pull(n)
    if (length(nf_not_alone) == 0) nf_not_alone <- 0L
    
    married_kids <- b11003_g %>%
      filter(str_detect(label, "married-couple family") &
               str_detect(label, "with own children under 18")) %>%
      summarise(n = sum(as_n0(estimate))) %>%
      pull(n)
    if (length(married_kids) == 0) married_kids <- 0L
    
    married_nokids <- b11003_g %>%
      filter(str_detect(label, "married-couple family") &
               str_detect(label, "no own children under 18")) %>%
      summarise(n = sum(as_n0(estimate))) %>%
      pull(n)
    if (length(married_nokids) == 0) married_nokids <- 0L
    
    male_kids <- b11003_g %>%
      filter(str_detect(label, "male householder") &
               str_detect(label, "no spouse present") &
               str_detect(label, "with own children under 18")) %>%
      summarise(n = sum(as_n0(estimate))) %>%
      pull(n)
    if (length(male_kids) == 0) male_kids <- 0L
    
    male_nokids <- b11003_g %>%
      filter(str_detect(label, "male householder") &
               str_detect(label, "no spouse present") &
               str_detect(label, "no own children under 18")) %>%
      summarise(n = sum(as_n0(estimate))) %>%
      pull(n)
    if (length(male_nokids) == 0) male_nokids <- 0L
    
    female_kids <- b11003_g %>%
      filter(str_detect(label, "female householder") &
               str_detect(label, "no spouse present") &
               str_detect(label, "with own children under 18")) %>%
      summarise(n = sum(as_n0(estimate))) %>%
      pull(n)
    if (length(female_kids) == 0) female_kids <- 0L
    
    female_nokids <- b11003_g %>%
      filter(str_detect(label, "female householder") &
               str_detect(label, "no spouse present") &
               str_detect(label, "no own children under 18")) %>%
      summarise(n = sum(as_n0(estimate))) %>%
      pull(n)
    if (length(female_nokids) == 0) female_nokids <- 0L
    
    out <- tibble(
      hh_type = c(
        "married_nokids", "married_kids",
        "male_hh_nokids", "male_hh_kids",
        "female_hh_nokids", "female_hh_kids",
        "nonfamily_alone", "nonfamily_not_alone"
      ),
      n = as.integer(c(
        married_nokids, married_kids,
        male_nokids, male_kids,
        female_nokids, female_kids,
        nf_alone, nf_not_alone
      ))
    ) %>%
      mutate(n = pmax(n, 0L))
    
    if (sum(out$n) <= 0) out$n <- 1L
    out
  }
  
  # ----------------------------------------------------------
  # Main tract synthesis function
  # ----------------------------------------------------------
  build_households_acs <- function(geoid) {
    df_bins <- acs_b01001_adj_list[[geoid]]
    
    ppl <- expand_people_b01001(df_bins, geoid, b01001_meta)
    target_people <- nrow(ppl)
    
    if (target_people == 0) {
      return(tibble(
        GEOID = character(),
        person_id = character(),
        age = integer(),
        gender = character(),
        household_id = character(),
        hh_income_group = character(),
        hh_income_label = character(),
        hh_income_mid = double()
      ))
    }
    
    n_hh <- hh_total_lookup[[geoid]]
    if (length(n_hh) == 0 || is.na(n_hh) || n_hh <= 0) {
      n_hh <- max(1L, floor(target_people / 2))
    }
    
    hh_sizes <- sample_hh_sizes(geoid, n_hh, target_people)
    
    type_dist <- make_hh_type_dist(geoid)
    type_prob <- type_dist$n / sum(type_dist$n)
    
    hh <- tibble(
      GEOID = geoid,
      hh_num = seq_len(n_hh),
      household_id = paste0(geoid, "_HH_", hh_num),
      target_size = hh_sizes,
      hh_type = sample(type_dist$hh_type, size = n_hh, replace = TRUE, prob = type_prob)
    ) %>%
      mutate(
        min_size = case_when(
          hh_type == "nonfamily_alone" ~ 1L,
          hh_type == "nonfamily_not_alone" ~ 2L,
          hh_type %in% c("married_nokids", "married_kids") ~ 2L,
          str_detect(hh_type, "_kids$") ~ 2L,
          TRUE ~ 1L
        ),
        target_size = pmax(target_size, min_size)
      )
    
    hh$target_size <- balance_hh_sizes_with_mins(
      sizes = hh$target_size,
      mins  = hh$min_size,
      target_total = target_people,
      max_size = HH7PLUS_MAX
    )
    
    hh$target_size <- ensure_seats(
      hh$target_size,
      target_total = target_people,
      max_size = HH7PLUS_MAX
    )
    
    inc <- sample_hh_income(geoid, n_hh)
    hh <- bind_cols(hh, inc)
    
    adults_m_ids <- ppl %>% filter(age >= 18, gender == "m") %>% arrange(desc(age)) %>% pull(person_id)
    adults_f_ids <- ppl %>% filter(age >= 18, gender == "f") %>% arrange(desc(age)) %>% pull(person_id)
    kids_ids     <- ppl %>% filter(age < 18) %>% arrange(age) %>% pull(person_id)
    
    take_k <- function(ids, k) {
      if (k <= 0 || length(ids) == 0) {
        return(list(take = character(), rest = ids))
      }
      k <- min(k, length(ids))
      list(take = ids[seq_len(k)], rest = ids[-seq_len(k)])
    }
    
    assign_rows <- vector("list", target_people)
    idx <- 1L
    
    add_assign <- function(ids, household_id) {
      if (length(ids) == 0) return(invisible(NULL))
      n_add <- length(ids)
      assign_rows[idx:(idx + n_add - 1L)] <<-
        lapply(ids, function(x) tibble(person_id = x, household_id = household_id))
      idx <<- idx + n_add
      invisible(NULL)
    }
    
    for (i in seq_len(nrow(hh))) {
      hid <- hh$household_id[i]
      k   <- hh$target_size[i]
      typ <- hh$hh_type[i]
      
      need_child  <- str_detect(typ, "_kids$")
      need_couple <- typ %in% c("married_nokids", "married_kids")
      
      filled <- 0L
      
      if (need_couple) {
        a1 <- take_k(adults_m_ids, 1); adults_m_ids <- a1$rest
        a2 <- take_k(adults_f_ids, 1); adults_f_ids <- a2$rest
        
        if (length(a1$take) == 0 && length(a2$take) > 0) {
          a1b <- take_k(adults_f_ids, 1); adults_f_ids <- a1b$rest
          a1$take <- a1b$take
        } else if (length(a2$take) == 0 && length(a1$take) > 0) {
          a2b <- take_k(adults_m_ids, 1); adults_m_ids <- a2b$rest
          a2$take <- a2b$take
        }
        
        add_assign(a1$take, hid)
        add_assign(a2$take, hid)
        filled <- length(a1$take) + length(a2$take)
        
      } else if (typ %in% c("male_hh_nokids", "male_hh_kids")) {
        a1 <- take_k(adults_m_ids, 1); adults_m_ids <- a1$rest
        add_assign(a1$take, hid)
        filled <- length(a1$take)
        
      } else if (typ %in% c("female_hh_nokids", "female_hh_kids")) {
        a1 <- take_k(adults_f_ids, 1); adults_f_ids <- a1$rest
        add_assign(a1$take, hid)
        filled <- length(a1$take)
        
      } else if (typ == "nonfamily_alone") {
        if (length(adults_m_ids) >= length(adults_f_ids)) {
          a1 <- take_k(adults_m_ids, 1); adults_m_ids <- a1$rest
          if (length(a1$take) == 0) {
            a1 <- take_k(adults_f_ids, 1); adults_f_ids <- a1$rest
          }
        } else {
          a1 <- take_k(adults_f_ids, 1); adults_f_ids <- a1$rest
          if (length(a1$take) == 0) {
            a1 <- take_k(adults_m_ids, 1); adults_m_ids <- a1$rest
          }
        }
        
        add_assign(a1$take, hid)
        filled <- length(a1$take)
        
      } else if (typ == "nonfamily_not_alone") {
        need <- min(2L, k)
        a_take <- character()
        
        for (t in seq_len(need)) {
          if (length(adults_m_ids) >= length(adults_f_ids)) {
            a1 <- take_k(adults_m_ids, 1); adults_m_ids <- a1$rest
            if (length(a1$take) == 0) {
              a1 <- take_k(adults_f_ids, 1); adults_f_ids <- a1$rest
            }
          } else {
            a1 <- take_k(adults_f_ids, 1); adults_f_ids <- a1$rest
            if (length(a1$take) == 0) {
              a1 <- take_k(adults_m_ids, 1); adults_m_ids <- a1$rest
            }
          }
          a_take <- c(a_take, a1$take)
        }
        
        add_assign(a_take, hid)
        filled <- length(a_take)
      }
      
      remaining <- k - filled
      if (remaining <= 0) next
      
      if (need_child) {
        kid1 <- take_k(kids_ids, 1); kids_ids <- kid1$rest
        add_assign(kid1$take, hid)
        remaining <- remaining - length(kid1$take)
        if (remaining <= 0) next
      }
      
      if (need_child && remaining > 0) {
        kk <- take_k(kids_ids, remaining); kids_ids <- kk$rest
        add_assign(kk$take, hid)
        remaining <- remaining - length(kk$take)
      }
      
      while (remaining > 0) {
        if (length(adults_m_ids) == 0 && length(adults_f_ids) == 0) break
        
        if (length(adults_m_ids) >= length(adults_f_ids)) {
          a1 <- take_k(adults_m_ids, 1); adults_m_ids <- a1$rest
          if (length(a1$take) == 0) {
            a1 <- take_k(adults_f_ids, 1); adults_f_ids <- a1$rest
          }
        } else {
          a1 <- take_k(adults_f_ids, 1); adults_f_ids <- a1$rest
          if (length(a1$take) == 0) {
            a1 <- take_k(adults_m_ids, 1); adults_m_ids <- a1$rest
          }
        }
        
        add_assign(a1$take, hid)
        remaining <- remaining - length(a1$take)
        if (length(a1$take) == 0) break
      }
    }
    
    assigned_map <- bind_rows(assign_rows[seq_len(idx - 1L)])
    
    # ----------------------------------------------------------
    # First leftover pass: assign into remaining capacity
    # ----------------------------------------------------------
    assigned_ids <- assigned_map$person_id
    leftovers <- ppl %>% filter(!person_id %in% assigned_ids)
    
    if (nrow(leftovers) > 0) {
      cap <- hh %>%
        left_join(assigned_map %>% count(household_id, name = "cur"), by = "household_id") %>%
        mutate(
          cur = coalesce(cur, 0L),
          remaining = pmax(target_size - cur, 0L)
        ) %>%
        filter(remaining > 0) %>%
        select(household_id, remaining)
      
      if (nrow(cap) > 0) {
        slots <- cap %>% tidyr::uncount(weights = remaining)
        n_take <- min(nrow(leftovers), nrow(slots))
        
        extra <- tibble(
          person_id = leftovers$person_id[seq_len(n_take)],
          household_id = slots$household_id[seq_len(n_take)]
        )
        
        assigned_map <- bind_rows(assigned_map, extra)
      }
    }
    
    # ----------------------------------------------------------
    # Second leftover pass: force-assign any remaining people
    # to the currently smallest households
    # ----------------------------------------------------------
    missing <- setdiff(ppl$person_id, assigned_map$person_id)
    
    if (length(missing) > 0) {
      hh_loads <- hh %>%
        left_join(assigned_map %>% count(household_id, name = "cur"), by = "household_id") %>%
        mutate(cur = coalesce(cur, 0L)) %>%
        arrange(cur, household_id)
      
      extra2 <- tibble(
        person_id = missing,
        household_id = rep(hh_loads$household_id, length.out = length(missing))
      )
      
      assigned_map <- bind_rows(assigned_map, extra2)
    }
    
    # ----------------------------------------------------------
    # Final validation
    # ----------------------------------------------------------
    missing <- setdiff(ppl$person_id, assigned_map$person_id)
    if (length(missing) > 0) {
      stop(sprintf("Still missing %d people in %s after fallback assignment", length(missing), geoid))
    }
    
    out <- assigned_map %>%
      distinct(person_id, .keep_all = TRUE) %>%
      left_join(ppl %>% select(GEOID, person_id, age, gender), by = "person_id") %>%
      left_join(
        hh %>%
          select(
            household_id,
            hh_income_group = income_group,
            hh_income_label = income_label,
            hh_income_mid   = income_mid
          ),
        by = "household_id"
      ) %>%
      transmute(
        GEOID, person_id, age, gender, household_id,
        hh_income_group, hh_income_label, hh_income_mid
      )
    
    if (nrow(out) != target_people) {
      stop(sprintf(
        "Population mismatch in %s: out=%d target_people=%d",
        geoid, nrow(out), target_people
      ))
    }
    
    out
  }
  
  # ----------------------------------------------------------
  # Run synthesis for one state
  # ----------------------------------------------------------
  message("Running household/person synthesis...")
  
  plan(multisession, workers = N_WORKERS)
  
  synth_people <- future_map_dfr(
    test_tracts,
    build_households_acs,
    .options = furrr_options(seed = TRUE),
    .progress = TRUE
  )
  
  # ----------------------------------------------------------
  # Save
  # ----------------------------------------------------------
  if (save_output) {
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
    
    file_out <- file.path(
      output_dir,
      paste0("synthetic_population_", STATE, "_", YEAR, ".rds")
    )
    
    saveRDS(synth_people, file_out)
    message("Saved: ", file_out)
  }
  
  if (return_output) {
    return(synth_people)
  } else {
    invisible(NULL)
  }
}


# ============================================================
# RUN MULTIPLE STATES
# ============================================================

states_to_run <- c("VA", "AZ", "WA")

run_multiple_states <- function(
    states,
    YEAR = 2023,
    SURVEY = "acs5",
    N_TEST_TRACTS = NULL,
    output_dir = "synthetic_pop_outputs",
    seed = 123
) {
  
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  results <- purrr::map(
    states,
    function(st) {
      message("\n\n==============================")
      message("STARTING STATE: ", st)
      message("==============================\n")
      
      tryCatch(
        {
          synth_state_population(
            STATE = st,
            YEAR = YEAR,
            SURVEY = SURVEY,
            N_TEST_TRACTS = N_TEST_TRACTS,
            output_dir = output_dir,
            save_output = TRUE,
            return_output = FALSE,
            seed = seed
          )
          
          tibble(
            STATE = st,
            status = "success",
            error = NA_character_
          )
        },
        error = function(e) {
          message("FAILED STATE: ", st)
          message("ERROR: ", e$message)
          
          tibble(
            STATE = st,
            status = "failed",
            error = e$message
          )
        }
      )
    }
  )
  
  bind_rows(results)
}

multi_state_log <- run_multiple_states(
  states = states_to_run,
  YEAR = 2023,
  SURVEY = "acs5",
  N_TEST_TRACTS = NULL,
  output_dir = "synthetic_pop_outputs",
  seed = 123
)

multi_state_log