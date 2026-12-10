suppressPackageStartupMessages({
  library(tidyverse); library(sf); library(tigris); library(httr2)
  library(broom); library(sandwich); library(lmtest); library(spdep)
  library(scales); library(patchwork)
})

set.seed(380)
options(tigris_use_cache = TRUE)
for (dir_path in c("data/raw", "tables")) dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)

st_code <- "PA"
src_id <- "ai6z-tcin"
val_kind <- "CrdPrv"
boot_draws <- 500
quint_cut <- 0.5

theme_set(theme_minimal(base_size = 12))

metric_meta <- tribble(
  ~measureid,    ~label,                        ~domain,              ~higher_is_better,
  "ARTHRITIS",   "Arthritis",                   "Health outcome",     FALSE,
  "BPHIGH",      "High blood pressure",         "Health outcome",     FALSE,
  "CANCER",      "Cancer (non-skin)",           "Health outcome",     FALSE,
  "CASTHMA",     "Current asthma",              "Health outcome",     FALSE,
  "CHD",         "Coronary heart disease",      "Health outcome",     FALSE,
  "COPD",        "COPD",                        "Health outcome",     FALSE,
  "DEPRESSION",  "Depression",                  "Health outcome",     FALSE,
  "DIABETES",    "Diabetes",                    "Health outcome",     FALSE,
  "GHLTH",       "Fair/poor general health",    "Health outcome",     FALSE,
  "HIGHCHOL",    "High cholesterol",            "Health outcome",     FALSE,
  "KIDNEY",      "Chronic kidney disease",      "Health outcome",     FALSE,
  "MHLTH",       "Frequent mental distress",    "Health outcome",     FALSE,
  "OBESITY",     "Obesity",                     "Health outcome",     FALSE,
  "PHLTH",       "Frequent physical distress",  "Health outcome",     FALSE,
  "STROKE",      "Stroke",                      "Health outcome",     FALSE,
  "TEETHLOST",   "All teeth lost (65+)",        "Health outcome",     FALSE,
  "BINGE",       "Binge drinking",              "Risk behavior",      FALSE,
  "CSMOKING",    "Current smoking",             "Risk behavior",      FALSE,
  "LPA",         "Physical inactivity",         "Risk behavior",      FALSE,
  "SLEEP",       "Short sleep (<7 hrs)",        "Risk behavior",      FALSE,
  "ACCESS2",     "No health insurance (18-64)", "Access",             FALSE,
  "CHECKUP",     "Annual checkup",              "Preventive service", TRUE,
  "DENTAL",      "Dental visit",                "Preventive service", TRUE,
  "CHOLSCREEN",  "Cholesterol screening",       "Preventive service", TRUE,
  "MAMMOUSE",    "Mammography",                 "Preventive service", TRUE,
  "COLON_SCREEN","Colorectal screening",        "Preventive service", TRUE,
  "CERVICAL",    "Cervical screening",          "Preventive service", TRUE,
  "FOODINSECU",  "Food insecurity",             "Social need",        FALSE,
  "HOUSINSECU",  "Housing insecurity",          "Social need",        FALSE,
  "LACKTRPT",    "Lack of transportation",      "Social need",        FALSE
)
name_map <- c(setNames(metric_meta$label, metric_meta$measureid), prev_idx = "Preventive-use index (mean z)")

read_cached_places <- function(file_path) {
  read_csv(file_path,
           col_types = cols(.default = col_guess(),
                            locationid = col_character(),
                            countyfips = col_character()),
           show_col_types = FALSE) |>
    rename_with(tolower)
}

pull_single_metric <- function(code_val, batch_sz = 5000) {
  chunks <- list(); skip_n <- 0
  repeat {
    api_resp <- request(paste0("https://data.cdc.gov/resource/", src_id, ".csv")) |>
      req_url_query(stateabbr = st_code, measureid = code_val,
                    `$limit` = batch_sz, `$offset` = skip_n, `$order` = ":id") |>
      req_timeout(120) |>
      req_retry(max_tries = 3) |>
      req_error(is_error = \(r) FALSE) |>
      req_perform()
    if (resp_status(api_resp) != 200) {
      stop("CDC API request failed for ", code_val, " (HTTP ", resp_status(api_resp), ").")
    }
    raw_txt <- resp_body_string(api_resp)
    if (!nzchar(trimws(raw_txt))) break
    page_df <- read_csv(I(raw_txt), col_types = cols(.default = col_character()), show_col_types = FALSE)
    if (nrow(page_df) == 0) break
    chunks[[length(chunks) + 1]] <- page_df
    skip_n <- skip_n + nrow(page_df)
  }
  bind_rows(chunks)
}

save_all_metrics <- function(file_path) {
  collected <- map(metric_meta$measureid, \(m) {
    part <- pull_single_metric(m)
    message(sprintf("%-13s %6d rows", m, nrow(part)))
    part
  }) |> bind_rows()
  if (nrow(collected) == 0) stop("No rows downloaded; check your internet connection.")
  write_csv(collected, file_path)
}

load_places_table <- function(file_path = paste0("data/raw/places_pa_", src_id, ".csv")) {
  if (file.exists(file_path)) {
    prev_df <- read_cached_places(file_path)
    if (n_distinct(prev_df$measureid) >= 20) return(prev_df)
    message("Cached file has only ", n_distinct(prev_df$measureid),
            " measures (looks truncated); re-downloading.")
    unlink(file_path)
  }
  save_all_metrics(file_path)
  read_cached_places(file_path)
}

cdc_tbl <- load_places_table()
stopifnot("datavaluetypeid" %in% names(cdc_tbl), nrow(cdc_tbl) > 0)
if (!"totalpop18plus" %in% names(cdc_tbl)) cdc_tbl$totalpop18plus <- NA_real_

message("Rows: ", nrow(cdc_tbl), " | measures: ", n_distinct(cdc_tbl$measureid),
        " | data year(s): ", paste(sort(unique(cdc_tbl$year)), collapse = ", "))
print(count(cdc_tbl, datavaluetypeid))
print(cdc_tbl |> count(measureid, datavaluetypeid) |>
        pivot_wider(names_from = datavaluetypeid, values_from = n), n = 60)
stopifnot(val_kind %in% cdc_tbl$datavaluetypeid)
print(cdc_tbl |> count(measureid, year) |>
        pivot_wider(names_from = year, values_from = n), n = 60)

pivot_tracts <- function(raw_df, kind_id) {
  tall <- raw_df |>
    filter(datavaluetypeid == kind_id) |>
    mutate(measureid  = toupper(str_trim(measureid)),
           tract_id   = str_pad(str_trim(locationid), 11, "left", "0"),
           county_id  = str_pad(str_trim(countyfips), 5, "left", "0"),
           val_num    = as.numeric(data_value),
           pop_num    = coalesce(as.numeric(totalpop18plus), as.numeric(totalpopulation))) |>
    filter(measureid %in% metric_meta$measureid, nchar(tract_id) == 11)
  
  stopifnot(!anyDuplicated(tall[c("tract_id", "measureid")]))
  
  geo_lookup <- tall |>
    group_by(tract_id) |>
    summarise(county_label = first(countyname), county_id = first(county_id),
              pop_num = suppressWarnings(max(pop_num, na.rm = TRUE)), .groups = "drop") |>
    mutate(pop_num = if_else(is.finite(pop_num), pop_num, NA_real_))
  
  wide_vals <- tall |>
    filter(!is.na(val_num)) |>
    select(tract_id, measureid, val_num) |>
    pivot_wider(names_from = measureid, values_from = val_num)
  
  geo_lookup |> left_join(wide_vals, by = "tract_id") |> filter(!is.na(pop_num), pop_num > 0)
}

tract_grid <- pivot_tracts(cdc_tbl, val_kind)

must_have <- c("SLEEP", "ACCESS2", "CHECKUP", "DENTAL", "CHOLSCREEN")
lacking_cols <- setdiff(must_have, names(tract_grid))
if (length(lacking_cols)) {
  stop("Required measures missing from this PLACES release: ", paste(lacking_cols, collapse = ", "),
       "\nMeasures found: ", paste(sort(unique(cdc_tbl$measureid)), collapse = ", "))
}
message("Dictionary measures not in this release: ",
        paste(setdiff(metric_meta$measureid, names(tract_grid)), collapse = ", "))

prev_cols <- intersect(metric_meta$measureid[metric_meta$domain == "Preventive service"], names(tract_grid))
rank_cols <- intersect(metric_meta$measureid[metric_meta$domain != "Social need"], names(tract_grid))
polar_vec <- setNames(if_else(metric_meta$higher_is_better, 1, -1), metric_meta$measureid)

append_prev_score <- function(tbl_in) {
  z_mat <- tbl_in |> select(all_of(prev_cols)) |> mutate(across(everything(), ~ as.numeric(scale(.x))))
  tbl_in$prev_idx <- rowMeans(z_mat)
  tbl_in
}
tract_grid <- append_prev_score(tract_grid)

tract_poly <- tracts(state = st_code, cb = TRUE, year = 2020) |>
  transmute(tract_id = GEOID) |> st_transform(5070)
county_poly <- counties(state = st_code, cb = TRUE, year = 2020) |>
  transmute(county_id = GEOID) |> st_transform(5070)

audit_log <- tibble(
  step = c("Raw PLACES rows (PA, all downloaded measures)",
           paste0("Rows with ", val_kind),
           "Tracts with population > 0",
           "Tracts complete on SLEEP + all preventive services",
           "Tracts matched to 2020 tract shapefile",
           "Counties"),
  n = c(nrow(cdc_tbl),
        sum(cdc_tbl$datavaluetypeid == val_kind, na.rm = TRUE),
        nrow(tract_grid),
        sum(complete.cases(tract_grid[c("SLEEP", prev_cols)])),
        sum(tract_grid$tract_id %in% tract_poly$tract_id),
        n_distinct(tract_grid$county_id))
)
print(audit_log)
write_csv(audit_log, "tables/wrangling_log.csv")

county_lookup <- tract_grid |> distinct(county_id, county_label)

q1_sample <- tract_grid |> filter(!is.na(SLEEP))

sdoh_cols <- intersect(c("FOODINSECU", "HOUSINSECU", "LACKTRPT"), names(tract_grid))
habit_cols <- intersect(c("CSMOKING", "BINGE", "LPA", "OBESITY"), names(tract_grid))

model_defs <- tibble(
  spec = c("M1 Unadjusted",
           "M2 + county fixed effects",
           "M3 + insurance & social needs",
           "M4 + health behaviors (possible mediators)"),
  covars = list(character(0), character(0),
                c("ACCESS2", sdoh_cols),
                c("ACCESS2", sdoh_cols, habit_cols)),
  county_fe = c(FALSE, TRUE, TRUE, TRUE)
)

q1_r_mat <- q1_sample |>
  select(SLEEP, all_of(prev_cols), prev_idx) |>
  cor(use = "pairwise.complete.obs") |> round(2)
print(q1_r_mat["SLEEP", , drop = FALSE])
write_csv(as_tibble(q1_r_mat, rownames = "var"), "tables/q1_correlations.csv")

print(round(cor(q1_sample[c("SLEEP", "ACCESS2", sdoh_cols)], use = "pairwise.complete.obs"), 2))

q1_q_tbl <- q1_sample |>
  mutate(sleep_q = ntile(SLEEP, 4)) |>
  group_by(sleep_q) |>
  summarise(n_tracts = n(), mean_sleep = weighted.mean(SLEEP, pop_num),
            across(all_of(prev_cols), ~ weighted.mean(.x, pop_num, na.rm = TRUE)),
            .groups = "drop")
print(q1_q_tbl)
write_csv(q1_q_tbl, "tables/q1_means_by_sleep_quartile.csv")

run_sleep_ols <- function(df_in, y_col, x_cols, use_fe, wt_flag = TRUE) {
  sub_df <- df_in |> filter(if_all(all_of(c(y_col, "SLEEP", x_cols)), ~ !is.na(.x)))
  form_obj <- reformulate(c("SLEEP", x_cols, if (use_fe) "factor(county_id)"), response = y_col)
  ols_fit <- if (wt_flag) lm(form_obj, data = sub_df, weights = pop_num) else lm(form_obj, data = sub_df)
  cl_vcov <- vcovCL(ols_fit, cluster = sub_df$county_id, type = "HC1")
  coef_row <- coeftest(ols_fit, vcov. = cl_vcov)["SLEEP", ]
  ci_mat <- coefci(ols_fit, parm = "SLEEP", vcov. = cl_vcov)
  sd_sleep <- sd(sub_df$SLEEP); sd_out <- sd(sub_df[[y_col]])
  tibble(outcome = y_col, n = nrow(sub_df),
         estimate = coef_row[["Estimate"]], se = coef_row[["Std. Error"]], p = coef_row[["Pr(>|t|)"]],
         pp_per_sd_sleep = estimate * sd_sleep,
         std_effect      = estimate * sd_sleep / sd_out,
         std_low         = ci_mat[1, 1] * sd_sleep / sd_out,
         std_high        = ci_mat[1, 2] * sd_sleep / sd_out,
         r2 = summary(ols_fit)$r.squared)
}

eval_q1_suite <- function(df_in, wt_flag, tag) {
  expand_grid(outcome = c(prev_cols, "prev_idx"), idx = seq_len(nrow(model_defs))) |>
    pmap(function(outcome, idx) {
      row_spec <- model_defs[idx, ]
      run_sleep_ols(df_in, outcome, row_spec$covars[[1]], row_spec$county_fe, wt_flag) |> mutate(spec = row_spec$spec)
    }) |>
    list_rbind() |>
    mutate(analysis = tag)
}

q1_out <- bind_rows(
  eval_q1_suite(tract_grid, TRUE,  "Primary: population-weighted"),
  eval_q1_suite(tract_grid, FALSE, "Sensitivity: unweighted"),
  eval_q1_suite(filter(tract_grid, pop_num >= quantile(pop_num, 0.10)), TRUE,
                "Sensitivity: excluding smallest-population decile")
) |>
  group_by(analysis, spec) |>
  mutate(p_holm = {
    keep_idx <- outcome != "prev_idx"
    adj_p <- rep(NA_real_, n())
    adj_p[keep_idx] <- p.adjust(p[keep_idx], method = "holm")
    adj_p
  }) |>
  ungroup() |>
  mutate(outcome_label = name_map[outcome])

write_csv(q1_out, "tables/q1_sleep_models.csv")
print(q1_out |>
        filter(str_starts(analysis, "Primary"), str_starts(spec, "M3")) |>
        select(outcome_label, n, pp_per_sd_sleep, std_effect, std_low, std_high, p, p_holm))

m3_x <- model_defs$covars[[3]]
spatial_df <- q1_sample |> filter(if_all(all_of(c("prev_idx", "SLEEP", m3_x)), ~ !is.na(.x)))
core_lm <- lm(reformulate(c("SLEEP", m3_x, "factor(county_id)"), response = "prev_idx"),
              data = spatial_df, weights = pop_num)
spatial_df$resid <- resid(core_lm)
spatial_sf <- inner_join(tract_poly, spatial_df, by = "tract_id")
w_list <- nb2listw(poly2nb(spatial_sf, queen = TRUE), style = "W", zero.policy = TRUE)
moran_res <- moran.test(spatial_sf$resid, w_list, zero.policy = TRUE)
moran_tbl <- tibble(morans_I = moran_res$estimate[["Moran I statistic"]], p_value = moran_res$p.value)
print(moran_tbl)
write_csv(moran_tbl, "tables/q1_moran_residuals.csv")

fig_q1_scatter <- q1_sample |>
  select(tract_id, SLEEP, all_of(prev_cols)) |>
  pivot_longer(all_of(prev_cols), names_to = "measureid", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(service = name_map[measureid]) |>
  ggplot(aes(SLEEP, value)) +
  geom_point(alpha = 0.12, size = 0.8, color = "#2B5C8F") +
  geom_smooth(method = "lm", formula = y ~ x, color = "#B22222") +
  facet_wrap(~ service, scales = "free_y") +
  labs(title = "Short sleep vs. preventive service use, PA census tracts",
       x = "Adults sleeping < 7 hours (%)", y = "Prevalence of service use (%)")
print(fig_q1_scatter)

fig_q1_forest <- q1_out |>
  filter(str_starts(analysis, "Primary")) |>
  mutate(outcome_label = factor(outcome_label, levels = rev(unique(outcome_label)))) |>
  ggplot(aes(std_effect, outcome_label, color = spec)) +
  geom_vline(xintercept = 0, linetype = 2, color = "gray50") +
  geom_pointrange(aes(xmin = std_low, xmax = std_high), position = position_dodge(width = 0.6), size = 0.35) +
  labs(title = "Association between short sleep and preventive service use",
       subtitle = "Outcome SDs per 1 SD higher short sleep; 95% CIs, county-clustered SEs",
       x = "Standardized coefficient", y = NULL, color = "Model") +
  theme(legend.position = "bottom") + guides(color = guide_legend(nrow = 2))
print(fig_q1_forest)

rank_counties <- function(tbl_in, col_set = rank_cols) {
  tbl_in |>
    group_by(county_id) |>
    summarise(across(all_of(col_set), ~ weighted.mean(.x, pop_num, na.rm = TRUE)), .groups = "drop") |>
    pivot_longer(-county_id, names_to = "measureid", values_to = "value") |>
    filter(is.finite(value)) |>
    mutate(fav = value * unname(polar_vec[measureid])) |>
    group_by(measureid) |>
    mutate(pct_rank = (rank(-fav, ties.method = "average") - 1) / (n() - 1)) |>
    ungroup()
}

pool_ranks <- function(rank_df) {
  rank_df |>
    group_by(county_id) |>
    summarise(mean_pct_rank = mean(pct_rank), sd_pct_rank = sd(pct_rank),
              share_best_quintile = mean(pct_rank <= 0.2),
              share_worst_quintile = mean(pct_rank >= 0.8),
              n_indicators = n(), .groups = "drop") |>
    mutate(overall_rank = rank(mean_pct_rank, ties.method = "min"))
}

cnty_scores <- rank_counties(tract_grid)
cnty_pool <- pool_ranks(cnty_scores) |>
  left_join(county_lookup, by = "county_id") |>
  left_join(tract_grid |> group_by(county_id) |> summarise(n_tracts = n(), pop = sum(pop_num)), by = "county_id") |>
  mutate(consistency = case_when(
    share_best_quintile  >= quint_cut ~ "Consistently favorable",
    share_worst_quintile >= quint_cut ~ "Consistently unfavorable",
    TRUE ~ "Mixed"))

cnty_total <- n_distinct(cnty_pool$county_id)
boot_draws_df <- map(seq_len(boot_draws), \(b) {
  resample_df <- tract_grid |> group_by(county_id) |> slice_sample(prop = 1, replace = TRUE) |> ungroup()
  pool_ranks(rank_counties(resample_df)) |> mutate(rep = b)
}) |> list_rbind()

boot_ci_cnty <- boot_draws_df |>
  group_by(county_id) |>
  summarise(rank_lo = quantile(overall_rank, 0.025), rank_hi = quantile(overall_rank, 0.975),
            p_top10 = mean(overall_rank <= 10), p_bottom10 = mean(overall_rank > cnty_total - 10),
            .groups = "drop")

cnty_final <- cnty_pool |> left_join(boot_ci_cnty, by = "county_id") |> arrange(overall_rank)
write_csv(cnty_final, "tables/q2_county_rankings.csv")
print(cnty_final |> select(county_label, overall_rank, rank_lo, rank_hi, mean_pct_rank,
                           share_best_quintile, share_worst_quintile, consistency, p_top10, p_bottom10) |>
        slice(c(1:10, (n() - 9):n())), n = 20)

cnty_domain <- cnty_scores |>
  left_join(metric_meta |> select(measureid, domain), by = "measureid") |>
  group_by(county_id, domain) |>
  summarise(mean_pct_rank = mean(pct_rank), .groups = "drop") |>
  left_join(county_lookup, by = "county_id")
write_csv(cnty_domain, "tables/q2_county_domain_ranks.csv")

fig_q2_intervals <- cnty_final |>
  mutate(county_label = fct_reorder(county_label, -overall_rank)) |>
  ggplot(aes(overall_rank, county_label, color = consistency)) +
  geom_linerange(aes(xmin = rank_lo, xmax = rank_hi), alpha = 0.6) +
  geom_point(size = 1.8) +
  scale_color_manual(values = c("Consistently favorable" = "#1B7837", "Mixed" = "gray55",
                                "Consistently unfavorable" = "#B2182B")) +
  labs(title = "Overall county rank across health indicators",
       subtitle = "1 = most favorable; bars = 95% bootstrap interval (resampling tracts within county)",
       x = "Overall rank", y = NULL, color = NULL) +
  theme(legend.position = "bottom", axis.text.y = element_text(size = 7))
print(fig_q2_intervals)

domain_order <- metric_meta |> filter(measureid %in% rank_cols) |> mutate(domain = factor(domain, unique(domain)))
fig_q2_heatmap <- cnty_scores |>
  left_join(county_lookup, by = "county_id") |>
  left_join(cnty_final |> select(county_id, overall_rank), by = "county_id") |>
  mutate(county_label = fct_reorder(county_label, -overall_rank),
         indicator = factor(name_map[measureid], levels = name_map[domain_order$measureid])) |>
  ggplot(aes(indicator, county_label, fill = pct_rank)) +
  geom_tile() +
  scale_fill_distiller(palette = "RdYlGn", direction = -1, name = "Percentile rank\n(0 = best)") +
  labs(title = "County percentile rank by indicator", x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, size = 7),
        axis.text.y = element_text(size = 6), panel.grid = element_blank())
print(fig_q2_heatmap)

fig_q2_map <- county_poly |>
  left_join(cnty_final, by = "county_id") |>
  ggplot() +
  geom_sf(aes(fill = mean_pct_rank), color = "white", linewidth = 0.15) +
  scale_fill_viridis_c(option = "plasma", direction = -1, name = "Mean percentile\nrank (0 = best)") +
  labs(title = "Composite county health ranking, Pennsylvania") +
  theme_void(base_size = 12)
print(fig_q2_map)

ins_quart <- tract_grid |> mutate(ins_q = ntile(ACCESS2, 4)) |> select(tract_id, ins_q)
svc_tall <- tract_grid |>
  select(tract_id, county_id, pop_num, all_of(prev_cols)) |>
  left_join(ins_quart, by = "tract_id") |>
  pivot_longer(all_of(prev_cols), names_to = "measureid", values_to = "value") |>
  filter(!is.na(value))

wt_quant <- function(vec_x, vec_w, q_probs) {
  ord_i <- order(vec_x); vec_x <- vec_x[ord_i]; cum_w <- cumsum(vec_w[ord_i]) / sum(vec_w)
  vapply(q_probs, \(p) vec_x[which(cum_w >= p)[1]], numeric(1))
}

calc_disp <- function(sub_d) {
  q_vals <- wt_quant(sub_d$value, sub_d$pop_num, c(0.1, 0.5, 0.9))
  avg_val <- weighted.mean(sub_d$value, sub_d$pop_num)
  sd_val <- sqrt(sum(sub_d$pop_num * (sub_d$value - avg_val)^2) / sum(sub_d$pop_num))
  q_means <- sub_d |> filter(!is.na(ins_q)) |> group_by(ins_q) |> summarise(m = weighted.mean(value, pop_num), .groups = "drop")
  tibble(mean = avg_val, p10 = q_vals[1], p50 = q_vals[2], p90 = q_vals[3],
         gap_abs = q_vals[3] - q_vals[1], gap_rel = q_vals[3] / q_vals[1],
         shortfall_ratio = (100 - q_vals[1]) / (100 - q_vals[3]),
         cv = sd_val / avg_val,
         ins_gap = q_means$m[q_means$ins_q == 1] - q_means$m[q_means$ins_q == 4])
}

disp_est <- svc_tall |>
  group_by(measureid) |>
  group_modify(~ calc_disp(.x)) |>
  ungroup()

cnty_r2 <- svc_tall |>
  group_by(measureid) |>
  group_modify(~ tibble(r2_county = summary(lm(value ~ factor(county_id), data = .x, weights = pop_num))$r.squared)) |>
  ungroup()

cnty_span <- svc_tall |>
  group_by(measureid, county_id) |>
  summarise(m = weighted.mean(value, pop_num), .groups = "drop") |>
  left_join(county_lookup, by = "county_id") |>
  group_by(measureid) |>
  summarise(county_range = max(m) - min(m),
            best_county = county_label[which.max(m)], worst_county = county_label[which.min(m)],
            .groups = "drop")

boot_svc <- function(sub_d) {
  grp_list <- split(sub_d, sub_d$county_id)
  map(seq_len(boot_draws), \(b) calc_disp(bind_rows(grp_list[sample(length(grp_list), replace = TRUE)]))) |> list_rbind()
}
boot_svc_all <- svc_tall |>
  group_by(measureid) |>
  group_map(~ boot_svc(.x) |> mutate(measureid = .y$measureid)) |>
  list_rbind()

boot_svc_ci <- boot_svc_all |>
  group_by(measureid) |>
  summarise(across(c(gap_abs, shortfall_ratio, cv, ins_gap),
                   list(lo = ~ quantile(.x, 0.025), hi = ~ quantile(.x, 0.975))),
            .groups = "drop")

disp_summary <- disp_est |>
  left_join(cnty_r2, by = "measureid") |>
  left_join(cnty_span, by = "measureid") |>
  left_join(boot_svc_ci, by = "measureid") |>
  mutate(service = name_map[measureid],
         rank_gap_abs   = rank(-gap_abs),
         rank_shortfall = rank(-shortfall_ratio),
         rank_cv        = rank(-cv),
         rank_ins_gap   = rank(-abs(ins_gap)),
         mean_rank      = (rank_gap_abs + rank_shortfall + rank_cv + rank_ins_gap) / 4) |>
  arrange(mean_rank)

write_csv(disp_summary, "tables/q3_disparity_metrics.csv")
print(disp_summary |> select(service, mean, p10, p90, gap_abs, gap_abs_lo, gap_abs_hi,
                             shortfall_ratio, cv, ins_gap, r2_county, mean_rank))

svc_order <- rev(disp_summary$service)

fig_q3_dist <- svc_tall |>
  mutate(service = factor(name_map[measureid], levels = svc_order)) |>
  ggplot(aes(service, value)) +
  geom_violin(fill = "#9ECAE1", color = NA, alpha = 0.8) +
  geom_boxplot(width = 0.12, outlier.size = 0.4, outlier.alpha = 0.3) +
  coord_flip() +
  labs(title = "Distribution of preventive service use across PA census tracts",
       subtitle = "Services ordered by overall disparity rank (greatest at top)",
       x = NULL, y = "Prevalence (%)")

fig_q3_gap <- disp_summary |>
  mutate(service = factor(service, levels = svc_order)) |>
  ggplot(aes(gap_abs, service)) +
  geom_pointrange(aes(xmin = gap_abs_lo, xmax = gap_abs_hi), color = "#B22222") +
  labs(title = "P90 - P10 gap (pp)", x = "Percentage points", y = NULL)

fig_q3_ins <- disp_summary |>
  mutate(service = factor(service, levels = svc_order)) |>
  ggplot(aes(ins_gap, service)) +
  geom_pointrange(aes(xmin = ins_gap_lo, xmax = ins_gap_hi), color = "#2B5C8F") +
  geom_vline(xintercept = 0, linetype = 2, color = "gray50") +
  labs(title = "Gap: lowest vs. highest uninsured-quartile tracts (pp)", x = "Percentage points", y = NULL)

fig_q3_panel <- fig_q3_dist / (fig_q3_gap | fig_q3_ins) + plot_layout(heights = c(1.3, 1))
print(fig_q3_panel)

top_svc_code <- disp_summary$measureid[1]
fig_q3_map <- tract_poly |>
  inner_join(tract_grid |> select(tract_id, value = all_of(top_svc_code)), by = "tract_id") |>
  ggplot() +
  geom_sf(aes(fill = value), color = NA) +
  scale_fill_viridis_c(option = "magma", direction = -1, name = "% of adults") +
  labs(title = paste0(name_map[top_svc_code], " by census tract (largest-disparity service)")) +
  theme_void(base_size = 12)
print(fig_q3_map)

writeLines(capture.output(sessionInfo()), "tables/session_info.txt")
message("Done. See tables/.")