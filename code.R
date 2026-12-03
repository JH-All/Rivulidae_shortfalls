
# R Code

# Reviews in Fish Biology and Fisheries

# Biodiversity knowledge and conservation shortfalls in Rivulidae fishes

#João Henrique Alliprandini Costa1,2*, Gustavo Henrique Soares Guedes3

#1Macroecology and Biodiversity Change Lab, Department of Biology, Dalhousie University, Halifax, NS, Canada 
#2Programa de Pós-Graduação em Biodiversidade de Ambientes Costeiros, Universidade Estadual Paulista, São Vicente, SP, Brazil
#3Laboratório de Ecologia de Peixes, Universidade Federal Rural do Rio de Janeiro, Seropédica, RJ, Brazil

#Corresponding author: jh.costa@unesp.br 


# Taxonomic analysis

# Packages ------------------------------
load_packages <- function(packages) {
  
  missing_packages <- packages[
    !packages %in% rownames(installed.packages())
  ]
  
  if (length(missing_packages) > 0) {
    install.packages(missing_packages, dependencies = TRUE)
  }
  
  invisible(
    lapply(
      packages,
      library,
      character.only = TRUE
    )
  )
}

packages <- c(
  "readxl",
  "tidyverse",
  "stringi",
  "sf",
  "rnaturalearth",
  "rnaturalearthdata",
  "patchwork",
  "concaveman",
  "car",
  "brms",
  "tidybayes",
  "ggdist",
  "viridis",
  "lwgeom",
  "ggspatial",
  "nlme",
  "iNEXT",
  "purrr",
  "ggrepel",
  "elevatr",
  "terra"
)

load_packages(packages)

# Data ------------------------------
species = read_excel("species_info.xlsx")
occ = read_excel("coord_all.xlsx", sheet = "coord")
var = read_excel("coord_all.xlsx", sheet = "spp_var")

# Occurrence counts ---------------------------
head(occ$lat)
head(occ$lat)

occ %>%
  summarise(
    n_total = n(),
    n_lat_NA = sum(is.na(lat)),
    n_long_NA = sum(is.na(long)),
    n_any_coord_NA = sum(is.na(lat) | is.na(long))
  )

summary_occ = occ %>%
  distinct(Species, lat, long) %>%
  count(Species, name = "n_occurrences") %>%
  summarise(
    n_species = n(),
    min_occurrences = min(n_occurrences),
    median_occurrences = median(n_occurrences),
    mean_occurrences = mean(n_occurrences),
    max_occurrences = max(n_occurrences)
  )

occ_sf <- occ %>%
  distinct(Species, lat, long) %>%
  st_as_sf(
    coords = c("long", "lat"),
    crs = 4326,
    remove = FALSE
  )

n_distinct(occ_sf$Species)

# Operational taxonomic information ------------------------------

clean_author_ids <- function(x) {
  x %>%
    as.character() %>%
    str_to_upper() %>%
    str_replace_all("\\s+", "") %>%
    str_replace_all(";+", ";") %>%
    str_remove_all("^;|;$") %>%
    na_if("") %>%
    na_if("NA") %>%
    str_replace_all(";", " ; ")
}

species <- species %>%
  mutate(
    status = as.character(status),
    
    year_description = suppressWarnings(as.numeric(year_description)),
    year_descrip_acept = suppressWarnings(as.numeric(year_descrip_acept)),
    
    author_names = author_names %>%
      as.character() %>%
      str_squish() %>%
      na_if(""),
    
    autores_operacionais = autores_operacionais %>%
      as.character() %>%
      str_squish() %>%
      na_if(""),
    
    Ids_author = clean_author_ids(Ids_author)
  )


# Checking author codes -------------------------------

invalid_author_ids <- species %>%
  filter(
    !is.na(Ids_author),
    !str_detect(Ids_author, "^AUT\\d{3}( ; AUT\\d{3})*$")
  ) %>%
  select(
    Cod,
    species_without_authors,
    autores_operacionais,
    Ids_author
  )

invalid_author_ids

valid_missing_author_ids <- species %>%
  filter(
    status == "valid",
    is.na(Ids_author)
  ) %>%
  select(
    Cod,
    species_without_authors,
    autores_operacionais
  )

valid_missing_author_ids

species_authors <- species %>%
  filter(
    status == "valid",
    !is.na(Ids_author)
  ) %>%
  select(
    Cod,
    species_without_authors,
    year_descrip_acept,
    Ids_author
  ) %>%
  separate_rows(
    Ids_author,
    sep = " ; "
  ) %>%
  rename(
    author_id = Ids_author
  )

duplicated_ids_within_species <- species_authors %>%
  count(Cod, species_without_authors, author_id) %>%
  filter(n > 1)

duplicated_ids_within_species

species_authors %>%
  summarise(
    n_species = n_distinct(Cod),
    n_authors = n_distinct(author_id)
  )


# Checking operational information -------------------------------

operational_check <- species %>%
  filter(status == "valid") %>%
  mutate(
    year_mismatch =
      year_description != year_descrip_acept
  ) %>%
  summarise(
    n_valid = n(),
    
    n_year_description_missing =
      sum(is.na(year_description)),
    
    n_year_descrip_acept_missing =
      sum(is.na(year_descrip_acept)),
    
    n_Ids_author_missing =
      sum(is.na(Ids_author)),
    
    n_year_mismatch =
      sum(year_mismatch, na.rm = TRUE),
    
    n_year_without_mismatch =
      sum(!year_mismatch, na.rm = TRUE)
  )

operational_check


operational_mismatch <- species %>%
  filter(
    status == "valid",
    !is.na(year_description),
    !is.na(year_descrip_acept),
    year_description != year_descrip_acept
  ) %>%
  select(
    species_without_authors,
    year_description,
    year_descrip_acept,
    author_names,
    autores_operacionais,
    Ids_author
  ) %>%
  mutate(
    year_difference =
      year_descrip_acept - year_description
  ) %>%
  arrange(desc(year_difference))

operational_mismatch


# Figure 2A -------------------------------------

species$status = factor(
  species$status,
  levels = c("valid", "synonym")
)

levels(species$status)

summary(species$year_descrip_acept)


# 550 species names, 499 valid and 51 synonyms
species %>%
  count(status) %>%
  bind_rows(
    summarise(
      .,
      status = "total",
      n = sum(n)
    )
  )


## Description and acceptance rates -------------------------------

valid_rates <- species %>%
  filter(
    status == "valid",
    !is.na(year_descrip_acept)
  ) %>%
  mutate(
    year_descrip_acept =
      as.integer(year_descrip_acept),
    
    decade =
      floor(year_descrip_acept / 10) * 10
  )


overall_rate <- valid_rates %>%
  summarise(
    first_year =
      min(year_descrip_acept),
    
    last_year =
      max(year_descrip_acept),
    
    n_species =
      n(),
    
    mean_species_per_year =
      n_species /
      (last_year - first_year + 1)
  )

overall_rate


decadal_rates <- valid_rates %>%
  count(
    decade,
    name = "n_species"
  ) %>%
  mutate(
    species_per_year =
      n_species / 10
  )

decadal_rates


## Accumulation through time --------------------------------------

accum_status_raw <- species %>%
  filter(
    status %in% c("valid", "synonym")
  ) %>%
  mutate(
    analysis_year =
      as.integer(year_descrip_acept)
  ) %>%
  filter(
    !is.na(analysis_year)
  ) %>%
  count(
    analysis_year,
    status,
    name = "n_described"
  )


year_sequence <- seq(
  min(accum_status_raw$analysis_year),
  max(accum_status_raw$analysis_year),
  by = 1
)


accum_status <- accum_status_raw %>%
  complete(
    analysis_year = year_sequence,
    status,
    fill = list(
      n_described = 0
    )
  ) %>%
  arrange(
    status,
    analysis_year
  ) %>%
  group_by(status) %>%
  mutate(
    cumulative_n =
      cumsum(n_described)
  ) %>%
  ungroup()


last_points <- accum_status %>%
  group_by(status) %>%
  slice_max(
    analysis_year,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  mutate(
    label = case_when(
      status == "valid" ~ "Valid",
      status == "synonym" ~ "Synonyms"
    )
  )

## Figure -----------------
fig2_A <- ggplot(
  accum_status,
  aes(
    x = analysis_year,
    y = cumulative_n,
    color = status,
    linetype = status
  )
) +
  geom_line(
    linewidth = 1.4
  ) +
  geom_text_repel(
    data = last_points,
    aes(label = label),
    nudge_x = 1.5,
    nudge_y = -11,
    hjust = 0,
    direction = "y",
    segment.color = NA,
    show.legend = FALSE,
    size = 4.5,
    fontface = "bold"
  ) +
  scale_color_manual(
    values = c(
      valid = "cyan4",
      synonym = "darkorange"
    )
  ) +
  scale_linetype_manual(
    values = c(
      valid = "solid",
      synonym = "22"
    )
  ) +
  scale_x_continuous(
    limits = c(1820, 2035),
    breaks = c(1825, 1875, 1925, 1975, 2026)
  ) +
  labs(
    x = "Year",
    y = "Cumulative number of species names"
  ) +
  theme_classic(
    base_size = 16
  ) +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.text = element_text(
      color = "black"
    )
  )

fig2_A

# Figure 2B -----------------------------------------

fig2_B_data <- accum_status %>%
  select(
    analysis_year,
    status,
    cumulative_n
  ) %>%
  pivot_wider(
    names_from = status,
    values_from = cumulative_n
  ) %>%
  mutate(
    synonym_percent_over_valid =
      (synonym / valid) * 100
  )


last_point_B <- fig2_B_data %>%
  slice_max(
    analysis_year,
    n = 1,
    with_ties = FALSE
  )


fig2_B <- ggplot(
  fig2_B_data,
  aes(
    x = analysis_year,
    y = synonym_percent_over_valid
  )
) +
  geom_area(
    fill = "darkorange",
    alpha = 0.35
  ) +
  geom_line(
    color = "darkorange",
    linewidth = 1.4
  ) +
  geom_point(
    data = last_point_B,
    shape = 21,
    size = 3.8,
    stroke = 1.1,
    color = "darkorange",
    fill = "white"
  ) +
  scale_x_continuous(
    limits = c(1820, 2026),
    breaks = c(1825, 1875, 1925, 1975, 2026)
  ) +
  scale_y_continuous(
    limits = c(0, 55),
    breaks = seq(
      0,
      50,
      by = 10
    ),
    expand = expansion(
      mult = c(0, 0.02)
    )
  ) +
  labs(
    x = "Year",
    y = "Synonyms relative to valid species (%)"
  ) +
  theme_classic(
    base_size = 16
  ) +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(
      color = "black"
    )
  )

fig2_B


# Figure 2 Complete -------------------------------------

fig2 <- fig2_A + fig2_B +
  plot_layout(
    ncol = 2
  ) +
  plot_annotation(
    tag_levels = "a",
    tag_prefix = "(",
    tag_suffix = ")"
  )

fig2


ggsave(
  "Figure_2.tiff",
  fig2,
  width = 13,
  height = 6,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)


# Stot -------------------------------------------

## Preparing -------------------------------------

valid_data <- species %>%
  filter(status == "valid") %>%
  transmute(
    Species = species_without_authors,
    ano_descricao = as.numeric(year_descrip_acept),
    Ids_author = as.character(Ids_author)
  ) %>%
  filter(
    !is.na(ano_descricao),
    !is.na(Ids_author)
  )

nrow(valid_data)

primeiro_ano <- min(valid_data$ano_descricao)
ultimo_ano <- max(valid_data$ano_descricao)


## Functions -------------------------------------

split_author_ids <- function(data) {
  data %>%
    separate_rows(Ids_author, sep = " ; ") %>%
    mutate(author_id = Ids_author) %>%
    filter(
      !is.na(author_id),
      author_id != ""
    )
}


make_desc_intervalo <- function(data, width) {
  
  intervals <- tibble(
    interval_start = seq(
      floor(primeiro_ano / width) * width,
      floor(ultimo_ano / width) * width,
      by = width
    )
  ) %>%
    mutate(interval_end = interval_start + width)
  
  data <- data %>%
    mutate(interval_start = floor(ano_descricao / width) * width)
  
  authors <- data %>%
    split_author_ids() %>%
    group_by(interval_start) %>%
    summarise(
      Tt = n_distinct(author_id),
      .groups = "drop"
    )
  
  desc <- data %>%
    group_by(interval_start) %>%
    summarise(
      Ano_medio = mean(ano_descricao),
      Delta_St = n(),
      .groups = "drop"
    )
  
  intervals %>%
    left_join(desc, by = "interval_start") %>%
    left_join(authors, by = "interval_start") %>%
    mutate(
      Delta_St = replace_na(Delta_St, 0L),
      Tt = replace_na(Tt, 0L),
      Ano_medio = if_else(
        is.na(Ano_medio),
        interval_start + width / 2,
        Ano_medio
      )
    ) %>%
    arrange(interval_start) %>%
    mutate(
      St = lag(cumsum(Delta_St), default = 0),
      Acumulado_Total = cumsum(Delta_St),
      Tempo = Ano_medio - min(Ano_medio)
    )
}


fit_gnls_safe <- function(formula, data, start, model_name) {
  
  fit1 <- tryCatch(
    gnls(
      formula,
      data = data,
      start = start,
      weights = varPower(),
      control = gnlsControl(
        returnObject = TRUE,
        minScale = 1e-500,
        tolerance = 0.001,
        nlsMaxIter = 3,
        maxIter = 200
      )
    ),
    error = function(e) NULL
  )
  
  if (!is.null(fit1)) {
    message(model_name, ": fitted with varPower")
    return(fit1)
  }
  
  fit2 <- tryCatch(
    gnls(
      formula,
      data = data,
      start = start,
      control = gnlsControl(
        returnObject = TRUE,
        minScale = 1e-500,
        tolerance = 0.001,
        nlsMaxIter = 100,
        maxIter = 500
      )
    ),
    error = function(e) {
      message(model_name, " failed: ", e$message)
      NULL
    }
  )
  
  if (!is.null(fit2)) {
    message(model_name, ": fitted without varPower")
  }
  
  fit2
}


fit_three_models <- function(data, label) {
  
  start <- list(
    Stot = max(data$Acumulado_Total) * 1.2,
    a = 0.01,
    b = 0.001
  )
  
  list(
    "Lu & He" = fit_gnls_safe(
      Delta_St ~ Tt * (a + b * Delta_St) * (Stot - St),
      data = data,
      start = start,
      model_name = paste("Lu & He", label)
    ),
    "Joppa" = fit_gnls_safe(
      Delta_St ~ Tt * (a + b * Tempo) * (Stot - St),
      data = data,
      start = start,
      model_name = paste("Joppa", label)
    ),
    "Logistic" = fit_gnls_safe(
      Delta_St ~ (a + b * St) * (Stot - St),
      data = data,
      start = start,
      model_name = paste("Logistic", label)
    )
  ) %>%
    purrr::discard(is.null)
}


get_k <- function(m) {
  length(coef(m))
}


AICc_local <- function(m, n) {
  k <- get_k(m)
  AIC(m) + (2 * k * (k + 1)) / (n - k - 1)
}


compare_models <- function(models, n) {
  tibble(
    Model = names(models),
    AICc = map_dbl(models, ~ AICc_local(.x, n)),
    k = map_int(models, get_k),
    Stot = map_dbl(models, ~ coef(.x)[["Stot"]]),
    a = map_dbl(models, ~ coef(.x)[["a"]]),
    b = map_dbl(models, ~ coef(.x)[["b"]])
  ) %>%
    arrange(AICc) %>%
    mutate(
      Delta_AICc = AICc - min(AICc),
      wAICc = exp(-0.5 * Delta_AICc) / sum(exp(-0.5 * Delta_AICc))
    )
}


bootstrap_stot <- function(width, nboot, n_obs) {
  
  set.seed(2026)
  
  purrr::map_dfr(
    seq_len(nboot),
    function(i) {
      
      valid_boot <- valid_data %>%
        slice_sample(n = nrow(valid_data), replace = TRUE)
      
      fits_boot <- valid_boot %>%
        make_desc_intervalo(width) %>%
        fit_three_models(paste0(width, "-year bootstrap"))
      
      purrr::imap_dfr(
        fits_boot,
        ~ tibble(
          boot_id = i,
          Model = .y,
          Stot_boot = coef(.x)[["Stot"]]
        )
      )
    }
  ) %>%
    filter(
      is.finite(Stot_boot),
      Stot_boot > n_obs
    )
}


run_stot <- function(width, nboot = 100) {
  
  desc_intervalo <- make_desc_intervalo(valid_data, width)
  n_obs <- max(desc_intervalo$Acumulado_Total)
  
  modelos <- fit_three_models(desc_intervalo, paste0(width, "-year"))
  tabela_comparacao <- compare_models(modelos, nrow(desc_intervalo))
  
  boot_df <- bootstrap_stot(width, nboot, n_obs)
  
  bootstrap_success <- boot_df %>%
    count(Model, name = "n_successful_bootstraps")
  
  ci_stot <- boot_df %>%
    group_by(Model) %>%
    summarise(
      Lower_95_CI = quantile(Stot_boot, 0.025),
      Upper_95_CI = quantile(Stot_boot, 0.975),
      .groups = "drop"
    )
  
  tabela_final <- tabela_comparacao %>%
    left_join(ci_stot, by = "Model") %>%
    left_join(bootstrap_success, by = "Model") %>%
    mutate(
      Described_species = as.integer(n_obs),
      Undescribed_species = round(Stot - n_obs, 0),
      Stot = round(Stot, 0),
      Lower_95_CI = round(Lower_95_CI, 0),
      Upper_95_CI = round(Upper_95_CI, 0),
      a = signif(a, 4),
      b = signif(b, 4),
      Delta_AICc = round(Delta_AICc, 1),
      wAICc = round(wAICc, 4)
    ) %>%
    select(
      Model,
      Described_species,
      Stot,
      Undescribed_species,
      Lower_95_CI,
      Upper_95_CI,
      a,
      b,
      Delta_AICc,
      wAICc,
      n_successful_bootstraps
    )
  
  list(
    desc_intervalo = desc_intervalo,
    modelos = modelos,
    tabela_comparacao = tabela_comparacao,
    boot_df = boot_df,
    tabela_final = tabela_final
  )
}


## 5-year intervals (Table 2) --------------------

stot_5 <- run_stot(width = 5)

stot_5$desc_intervalo
stot_5$tabela_comparacao
stot_5$tabela_final

write.csv(
  stot_5$tabela_final,
  "Table_2_operational_year.csv",
  row.names = FALSE
)


## 10-year intervals (Supplementary) -------------

stot_10 <- run_stot(width = 10)

stot_10$desc_intervalo
stot_10$tabela_comparacao
stot_10$tabela_final

write.csv(
  stot_10$tabela_final,
  "Supplementary_Table_10_year_intervals.csv",
  row.names = FALSE
)

# Description year as response ----------------------------------------

## Data -------------------------------------------


fig3_data <- var %>%
  transmute(
    Species = str_squish(specie),
    genus = str_squish(genus),
    year_description = as.numeric(year_description),
    life_cycle = factor(life_cycle, levels = c("Non-annual", "Annual")),
    body_size = as.numeric(body_size),
    range_size = as.numeric(range_size),
    coast_distance = as.numeric(coast_distance),
    elevation = as.numeric(elevation),
    river_order = as.numeric(order),
    population = as.numeric(population),
    road_density = as.numeric(road_density)
  )

nrow(fig3_data)

n_distinct(fig3_data$Species)

fig3_data %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "n_NA") %>%
  arrange(desc(n_NA))


## Model data -------------------------------------

predictors <- c(
  "body_size",
  "range_size",
  "coast_distance",
  "elevation",
  "river_order",
  "population",
  "road_density"
)

fig3_model <- fig3_data %>%
  select(Species, genus, year_description, life_cycle, all_of(predictors)) %>%
  mutate(
    across(all_of(predictors), ~ log10(.x + 1)),
    across(all_of(predictors), ~ as.numeric(scale(.x)))
  ) %>%
  drop_na()

nrow(fig3_model)


## VIF --------------------------------------------

mod_formula <- year_description ~
  life_cycle +
  body_size +
  range_size +
  coast_distance +
  elevation +
  river_order +
  population +
  road_density

vif_results <- car::vif(lm(mod_formula, data = fig3_model))

vif_results


## Model ------------------------------------------

mod_bayes <- brm(
  update(mod_formula, . ~ . + (1 | genus)),
  data = fig3_model,
  family = Gamma(link = "log"),
  chains = 4,
  cores = 4,
  iter = 4000,
  seed = 2026
)

summary(mod_bayes)


## Supported predictors ---------------------------

supported_predictors <- fixef(mod_bayes) %>%
  as.data.frame() %>%
  rownames_to_column("Parameter") %>%
  filter(Q2.5 * Q97.5 > 0) %>%
  transmute(
    Parameter,
    Posterior_mean = round(Estimate, 4),
    Lower_95CI = round(Q2.5, 4),
    Upper_95CI = round(Q97.5, 4)
  )

supported_predictors


## Diagnostics ------------------------------------

bayes_R2(mod_bayes)

max(rhat(mod_bayes), na.rm = TRUE)


## Figure 3 ---------------------------------------

term_labels <- c(
  b_life_cycleAnnual = "Annual",
  b_body_size = "Body size",
  b_range_size = "Range size",
  b_coast_distance = "Distance to coast",
  b_elevation = "Elevation",
  b_river_order = "River order",
  b_population = "Population",
  b_road_density = "Road density"
)

posterior_long <- mod_bayes %>%
  gather_draws(`b_.*`, regex = TRUE) %>%
  ungroup() %>%
  filter(.variable %in% names(term_labels)) %>%
  transmute(
    term = unname(term_labels[.variable]),
    estimate = .value
  )

posterior_summary <- posterior_long %>%
  group_by(term) %>%
  summarise(
    mean = mean(estimate),
    lower = quantile(estimate, 0.025),
    upper = quantile(estimate, 0.975),
    .groups = "drop"
  ) %>%
  arrange(mean)

posterior_long <- posterior_long %>%
  mutate(term = factor(term, levels = posterior_summary$term))

posterior_summary <- posterior_summary %>%
  mutate(term = factor(term, levels = term))

fig3 <- ggplot() +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    linewidth = 0.8,
    color = "gray40"
  ) +
  stat_halfeye(
    data = posterior_long,
    aes(x = estimate, y = term),
    fill = "cyan4",
    alpha = 0.25,
    slab_color = NA,
    point_interval = NULL,
    .width = 0.95
  ) +
  geom_segment(
    data = posterior_summary,
    aes(x = lower, xend = upper, y = term, yend = term),
    linewidth = 1.2,
    color = "cyan4"
  ) +
  geom_point(
    data = posterior_summary,
    aes(x = mean, y = term),
    shape = 21,
    size = 4,
    stroke = 1,
    fill = "cyan4",
    color = "black"
  ) +
  labs(
    x = "Posterior estimate",
    y = NULL
  ) +
  theme_classic(base_size = 15) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text = element_text(color = "black"),
    axis.text.y = element_text(face = "bold")
  ) +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 7))

fig3

ggsave(
  "Figure_3.tiff",
  plot = fig3,
  width = 8,
  height = 6,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)

# Figure 4 and supplementary figures -------------------------------------

sf_use_s2(FALSE)

coverage_threshold <- 0.70
elevation_threshold <- 2000

equal_area_crs <- 8857
grid_size_m <- 100000


# Neotropical region ------------------------------------------------------

neotropics_bbox <- st_bbox(
  c(
    xmin = -120,
    xmax = -30,
    ymin = -58,
    ymax = 35
  ),
  crs = st_crs(4326)
)


neotropics_poly <- st_as_sfc(
  neotropics_bbox
)


world_neotropics <- ne_countries(
  scale = "medium",
  returnclass = "sf"
) %>%
  st_transform(4326) %>%
  st_crop(neotropics_bbox) %>%
  st_make_valid()


world_neotropics_equal <- world_neotropics %>%
  st_transform(
    equal_area_crs
  ) %>%
  st_make_valid()


land_neotropics_equal <- st_geometry(
  world_neotropics_equal
) %>%
  st_union() %>%
  st_make_valid()


# Equal-area grid: 100 × 100 km ------------------------------------------

grid_equal_area_full <- st_make_grid(
  land_neotropics_equal,
  cellsize = grid_size_m,
  square = TRUE
) %>%
  st_as_sf() %>%
  st_set_crs(
    equal_area_crs
  ) %>%
  mutate(
    grid_id = row_number()
  )


grid_equal_area <- st_filter(
  grid_equal_area_full,
  land_neotropics_equal,
  .predicate = st_intersects
)


grid_equal_area$cell_area_km2 <- as.numeric(
  st_area(
    st_geometry(grid_equal_area)
  )
) / 1e6


grid_area_check <- grid_equal_area %>%
  st_drop_geometry() %>%
  summarise(
    n_cells = n(),
    
    min_area_km2 =
      min(cell_area_km2),
    
    mean_area_km2 =
      mean(cell_area_km2),
    
    max_area_km2 =
      max(cell_area_km2)
  )


# Function used only to clip cells for map display -----------------------

clip_to_land <- function(x) {
  
  suppressWarnings(
    st_intersection(
      st_make_valid(x),
      land_neotropics_equal
    )
  ) %>%
    st_make_valid()
}


# Common map coordinates and aesthetics ----------------------------------

common_coord <- coord_sf(
  crs = st_crs(equal_area_crs),
  default_crs = st_crs(4326),
  datum = st_crs(4326),
  xlim = c(
    -120,
    -30
  ),
  ylim = c(
    -58,
    35
  ),
  expand = FALSE
)


common_map_theme <- theme_classic(
  base_size = 15
) +
  theme(
    axis.title =
      element_blank(),
    
    axis.text =
      element_text(
        color = "black",
        size = 10
      ),
    
    axis.ticks =
      element_line(
        color = "black"
      ),
    
    panel.grid.major =
      element_blank(),
    
    panel.grid.minor =
      element_blank(),
    
    plot.margin =
      margin(
        5.5,
        5.5,
        5.5,
        5.5
      )
  )


common_legend_theme <- theme(
  legend.direction =
    "horizontal",
  
  legend.background =
    element_rect(
      fill = scales::alpha(
        "white",
        0.55
      ),
      color = NA
    ),
  
  legend.title =
    element_text(
      size = 9
    ),
  
  legend.text =
    element_text(
      size = 8,
      angle = 45
    )
)


horizontal_colorbar <- guides(
  fill = guide_colorbar(
    title.position = "top",
    title.hjust = 0.5,
    
    barwidth = grid::unit(
      2.2,
      "cm"
    ),
    
    barheight = grid::unit(
      0.35,
      "cm"
    ),
    
    direction = "horizontal"
  )
)

# Figure 4-specific aesthetics -------------------------------------------

figure4_panel_theme <- theme(
  aspect.ratio = 0.75
)


figure4_legend_theme <- theme(
  legend.title = element_text(
    size = 11
  ),
  
  legend.text = element_text(
    size = 10,
    angle = 45
  )
)


figure4_colorbar <- guides(
  fill = guide_colorbar(
    title.position = "top",
    title.hjust = 0.5,
    
    barwidth = grid::unit(
      3.0,
      "cm"
    ),
    
    barheight = grid::unit(
      0.45,
      "cm"
    ),
    
    direction = "horizontal"
  )
)

# Occurrence data ---------------------------------------------------------

valid_species <- species %>%
  filter(
    status == "valid"
  ) %>%
  pull(
    species_without_authors
  )


occ_clean <- occ %>%
  filter(
    Species %in% valid_species,
    !is.na(Species),
    !is.na(lat),
    !is.na(long)
  ) %>%
  mutate(
    occurrence_id =
      row_number()
  )


nrow(occ_clean)


occ_sf <- occ_clean %>%
  st_as_sf(
    coords = c(
      "long",
      "lat"
    ),
    crs = 4326,
    remove = FALSE
  )


occ_sf_equal <- occ_sf %>%
  st_transform(
    equal_area_crs
  )


# Assign occurrences to equal-area cells ---------------------------------


occ_grid_join <- st_join(
  occ_sf_equal,
  grid_equal_area %>%
    select(
      grid_id
    ),
  join = st_intersects,
  left = TRUE
)


occ_grid <- occ_grid_join %>%
  arrange(
    occurrence_id,
    grid_id
  ) %>%
  group_by(
    occurrence_id
  ) %>%
  slice(
    1
  ) %>%
  ungroup()


occ_assignment_check <- occ_grid %>%
  st_drop_geometry() %>%
  summarise(
    n_input_records =
      nrow(occ_clean),
    
    n_assigned_records =
      sum(!is.na(grid_id)),
    
    n_unassigned_records =
      sum(is.na(grid_id)),
    
    n_distinct_occurrence_ids =
      n_distinct(occurrence_id)
  )


occ_assignment_check


if (
  occ_assignment_check$n_unassigned_records > 0
) {
  
  unassigned_occurrences <- occ_grid %>%
    filter(
      is.na(grid_id)
    ) %>%
    st_drop_geometry() %>%
    select(
      occurrence_id,
      Species,
      lat,
      long
    )
  
  print(
    unassigned_occurrences
  )
  
  stop(
    paste(
      occ_assignment_check$n_unassigned_records,
      "occurrence records were not assigned",
      "to an equal-area grid cell."
    )
  )
}


stopifnot(
  nrow(occ_grid) ==
    nrow(occ_clean)
)


stopifnot(
  n_distinct(
    occ_grid$occurrence_id
  ) ==
    nrow(occ_clean)
)


# Records and species per equal-area cell --------------------------------

grid_records_tbl <- occ_grid %>%
  st_drop_geometry() %>%
  count(
    grid_id,
    name = "n_records"
  )


grid_species_abund <- occ_grid %>%
  st_drop_geometry() %>%
  count(
    grid_id,
    Species,
    name = "abundance"
  )


# Sample coverage ---------------------------------------------------------

get_coverage <- function(x) {
  
  x <- x[
    x > 0
  ]
  
  if (
    length(x) == 0
  ) {
    return(
      NA_real_
    )
  }
  
  out <- tryCatch(
    iNEXT::DataInfo(
      x,
      datatype = "abundance"
    ),
    error = function(e) {
      NULL
    }
  )
  
  if (
    is.null(out)
  ) {
    return(
      NA_real_
    )
  }
  
  as.numeric(
    out$SC[1]
  )
}


grid_coverage_tbl <- grid_species_abund %>%
  group_by(
    grid_id
  ) %>%
  summarise(
    n_species =
      n_distinct(Species),
    
    sample_coverage =
      get_coverage(abundance),
    
    .groups = "drop"
  )


grid_wallace_raw <- grid_equal_area %>%
  left_join(
    grid_records_tbl,
    by = "grid_id"
  ) %>%
  left_join(
    grid_coverage_tbl,
    by = "grid_id"
  ) %>%
  mutate(
    n_records =
      replace_na(
        n_records,
        0L
      ),
    
    n_species =
      replace_na(
        n_species,
        0L
      ),
    
    sample_coverage_pct =
      sample_coverage * 100,
    
    well_sampled_5 =
      replace_na(
        sample_coverage >=
          coverage_threshold &
          n_records >= 5,
        FALSE
      ),
    
    well_sampled_10 =
      replace_na(
        sample_coverage >=
          coverage_threshold &
          n_records >= 10,
        FALSE
      ),
    
    well_sampled_20 =
      replace_na(
        sample_coverage >=
          coverage_threshold &
          n_records >= 20,
        FALSE
      )
  )


# Confirm the total number of records ------------------------------------

grid_record_check <- grid_wallace_raw %>%
  st_drop_geometry() %>%
  summarise(
    n_records_input =
      nrow(occ_clean),
    
    n_records_in_grid =
      sum(n_records),
    
    difference =
      n_records_input -
      n_records_in_grid
  )


grid_record_check


stopifnot(
  grid_record_check$difference == 0
)


# Figure 4A: mean description year directly by grid cell -----------------

species_year <- species %>%
  filter(
    status == "valid"
  ) %>%
  transmute(
    Species =
      species_without_authors,
    
    description_year =
      as.numeric(
        year_description
      )
  ) %>%
  filter(
    !is.na(description_year)
  )


# Each species is counted only once per grid cell.

grid_mean_year_tbl <- occ_grid %>%
  st_drop_geometry() %>%
  distinct(
    grid_id,
    Species
  ) %>%
  inner_join(
    species_year,
    by = "Species"
  ) %>%
  group_by(
    grid_id
  ) %>%
  summarise(
    mean_description_year =
      mean(
        description_year,
        na.rm = TRUE
      ),
    
    n_species_year =
      n_distinct(Species),
    
    .groups = "drop"
  )


grid_mean_year <- grid_equal_area %>%
  left_join(
    grid_mean_year_tbl,
    by = "grid_id"
  ) %>%
  filter(
    !is.na(mean_description_year)
  )


grid_mean_year_display <- clip_to_land(
  grid_mean_year
)


fig4_A <- ggplot() +
  geom_sf(
    data = world_neotropics_equal,
    fill = "gray92",
    color = "gray65",
    linewidth = 0.2
  ) +
  geom_sf(
    data = grid_mean_year_display,
    aes(
      fill =
        mean_description_year
    ),
    color = "black",
    linewidth = 0.12,
    alpha = 0.9
  ) +
  geom_sf(
    data = world_neotropics_equal,
    fill = NA,
    color = "gray35",
    linewidth = 0.25
  ) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    
    limits = c(
      1800,
      2026
    ),
    
    breaks = c(
      1800,
      1850,
      1900,
      1950,
      2026
    ),
    
    oob =
      scales::squish,
    
    name =
      "Mean description\nyear"
  ) +
  common_coord +
  common_map_theme +
  common_legend_theme +
  figure4_panel_theme +
  figure4_legend_theme +
  theme(
    legend.position = c(
      0.22,
      0.17
    )
  ) +
  figure4_colorbar


fig4_A

# Figure 4B: number of occurrence records --------------------------------


record_cells_all <- grid_wallace_raw %>%
  filter(
    n_records > 0
  )


record_cells_display <- clip_to_land(
  record_cells_all
)


max_records_plot <- max(
  record_cells_all$n_records,
  na.rm = TRUE
)


fig4_B <- ggplot() +
  geom_sf(
    data = world_neotropics_equal,
    fill = "gray92",
    color = "gray65",
    linewidth = 0.2
  ) +
  geom_sf(
    data = record_cells_display,
    aes(
      fill = n_records
    ),
    color = "black",
    linewidth = 0.12,
    alpha = 0.9
  ) +
  geom_sf(
    data = world_neotropics_equal,
    fill = NA,
    color = "gray35",
    linewidth = 0.25
  ) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    
    trans =
      scales::pseudo_log_trans(
        base = 10
      ),
    
    limits = c(
      1,
      max_records_plot
    ),
    
    breaks = c(
      1,
      10,
      50
    ),
    
    oob =
      scales::squish,
    
    name =
      "Number of\nrecords"
  ) +
  common_coord +
  common_map_theme +
  common_legend_theme +
  figure4_panel_theme +
  figure4_legend_theme +
  theme(
    legend.position = c(
      0.22,
      0.17
    )
  ) +
  figure4_colorbar


fig4_B


# Occurrence envelope -----------------------------------------------------

riv_cells <- grid_wallace_raw %>%
  filter(
    n_records > 0
  )


riv_points <- riv_cells %>%
  st_point_on_surface()


riv_points <- st_sf(
  geometry =
    st_geometry(riv_points),
  crs =
    st_crs(riv_cells)
)


riv_points <- riv_points[
  !st_is_empty(riv_points),
]


riv_points <- st_cast(
  riv_points,
  "POINT"
)


cell_half_diagonal <- sqrt(
  2 * (
    grid_size_m / 2
  )^2
)


riv_envelope <- tryCatch(
  {
    
    concaveman::concaveman(
      riv_points,
      concavity = 2,
      length_threshold = 0
    ) %>%
      st_make_valid() %>%
      st_buffer(
        dist =
          cell_half_diagonal
      ) %>%
      st_make_valid()
  },
  
  error = function(e) {
    
    message(
      "Concaveman failed: ",
      conditionMessage(e)
    )
    
    message(
      "Using convex hull as fallback."
    )
    
    riv_points %>%
      st_union() %>%
      st_convex_hull() %>%
      st_buffer(
        dist =
          cell_half_diagonal
      ) %>%
      st_make_valid()
  }
)


riv_envelope <- suppressWarnings(
  st_intersection(
    st_make_valid(riv_envelope),
    land_neotropics_equal
  )
) %>%
  st_make_valid()


# Andes mask --------------------------------------------------------------

elev_area <- st_as_sf(
  neotropics_poly
)


elev <- elevatr::get_elev_raster(
  locations = elev_area,
  z = 5,
  clip = "locations"
)


elev_rast <- terra::rast(
  elev
)


andes_mask <- elev_rast >
  elevation_threshold


andes_poly_raw <- terra::as.polygons(
  andes_mask,
  dissolve = TRUE
) %>%
  st_as_sf()


value_col <- names(
  andes_poly_raw
)[1]


andes_poly <- andes_poly_raw %>%
  filter(
    .data[[value_col]] == 1
  ) %>%
  st_transform(
    equal_area_crs
  ) %>%
  st_make_valid()


andes_union <- andes_poly %>%
  st_union() %>%
  st_make_valid()


riv_envelope_no_andes <- suppressWarnings(
  st_difference(
    st_make_valid(riv_envelope),
    andes_union
  )
) %>%
  st_make_valid()


# Cells inside the occurrence envelope -----------------------------------

grid_wallace_points <- grid_wallace_raw %>%
  st_point_on_surface()


idx_envelope <- lengths(
  st_within(
    grid_wallace_points,
    riv_envelope_no_andes
  )
) > 0


grid_distance_domain <- grid_wallace_raw[
  idx_envelope,
]


# Wallacean sampling summary ---------------------------------------------


wallace_sampling_summary <- grid_distance_domain %>%
  st_drop_geometry() %>%
  summarise(
    n_cells_total =
      n(),
    
    n_cells_with_records =
      sum(n_records > 0),
    
    n_cells_without_records =
      sum(n_records == 0),
    
    percent_with_records =
      100 *
      n_cells_with_records /
      n_cells_total,
    
    percent_without_records =
      100 *
      n_cells_without_records /
      n_cells_total,
    
    n_records_total =
      sum(n_records),
    
    min_records =
      min(n_records[n_records > 0]),
    
    mean_records =
      mean(n_records[n_records > 0]),
    
    median_records =
      median(n_records[n_records > 0]),
    
    max_records =
      max(n_records),
    
    min_species =
      min(n_species[n_records > 0]),
    
    mean_species =
      mean(n_species[n_records > 0]),
    
    median_species =
      median(n_species[n_records > 0]),
    
    max_species =
      max(n_species)
  )


wallace_envelope_summary <-
  wallace_sampling_summary


# Well-sampled threshold summary -----------------------------------------

well_sampled_thresholds_summary <- grid_distance_domain %>%
  st_drop_geometry() %>%
  summarise(
    n_cells_total_envelope =
      n(),
    
    n_occupied_cells =
      sum(n_records > 0),
    
    n_cells_without_records =
      sum(n_records == 0),
    
    n_well_sampled_5 =
      sum(
        well_sampled_5,
        na.rm = TRUE
      ),
    
    percent_well_sampled_5 =
      100 *
      n_well_sampled_5 /
      n_cells_total_envelope,
    
    n_well_sampled_10 =
      sum(
        well_sampled_10,
        na.rm = TRUE
      ),
    
    percent_well_sampled_10 =
      100 *
      n_well_sampled_10 /
      n_cells_total_envelope,
    
    n_well_sampled_20 =
      sum(
        well_sampled_20,
        na.rm = TRUE
      ),
    
    percent_well_sampled_20 =
      100 *
      n_well_sampled_20 /
      n_cells_total_envelope
  )


# ESM3: envelope and record status ----------------------------------

grid_distance_domain <- grid_distance_domain %>%
  mutate(
    record_status =
      if_else(
        n_records > 0,
        "With Rivulidae records",
        "Without Rivulidae records"
      )
  )


grid_wallace_display <- clip_to_land(
  grid_distance_domain
)


fig_s1 <- ggplot() +
  geom_sf(
    data = world_neotropics_equal,
    fill = "gray92",
    color = "gray65",
    linewidth = 0.2
  ) +
  geom_sf(
    data = grid_wallace_display,
    aes(
      fill = record_status
    ),
    color = "black",
    linewidth = 0.12,
    alpha = 0.9
  ) +
  geom_sf(
    data = riv_envelope_no_andes,
    fill = NA,
    color = "black",
    linewidth = 0.9
  ) +
  geom_sf(
    data = world_neotropics_equal,
    fill = NA,
    color = "gray35",
    linewidth = 0.25
  ) +
  scale_fill_manual(
    values = c(
      "With Rivulidae records" =
        "#B23A2F",
      
      "Without Rivulidae records" =
        "gray80"
    ),
    name = NULL
  ) +
  common_coord +
  common_map_theme +
  theme(
    legend.position = c(
      0.25,
      0.12
    ),
    
    legend.background =
      element_rect(
        fill = scales::alpha(
          "white",
          0.65
        ),
        color = NA
      ),
    
    legend.text =
      element_text(
        size = 9
      )
  )


fig_s1


ggsave(
  "ESM3.tiff",
  plot = fig_s1,
  width = 10,
  height = 6,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)


# Figure 4C: well-sampled cells ------------------------------------------


well_cells_10_all <- grid_wallace_raw %>%
  filter(
    well_sampled_10
  )


well_cells_10_display <- clip_to_land(
  well_cells_10_all
)


fig4_C <- ggplot() +
  geom_sf(
    data = world_neotropics_equal,
    fill = "gray92",
    color = "gray65",
    linewidth = 0.2
  ) +
  geom_sf(
    data = well_cells_10_display,
    aes(
      fill =
        sample_coverage_pct
    ),
    color = "black",
    linewidth = 0.12,
    alpha = 0.9
  ) +
  geom_sf(
    data = world_neotropics_equal,
    fill = NA,
    color = "gray35",
    linewidth = 0.25
  ) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    
    limits = c(
      70,
      100
    ),
    
    breaks = c(
      70,
      80,
      90,
      100
    ),
    
    oob =
      scales::squish,
    
    name =
      "Completeness (%)"
  ) +
  common_coord +
  common_map_theme +
  common_legend_theme +
  figure4_panel_theme +
  figure4_legend_theme +
  theme(
    legend.position = c(
      0.22,
      0.17
    )
  ) +
  figure4_colorbar


fig4_C


# Figure 4D: geodesic distance × records ---------------------------------


well_cells_reference <- grid_distance_domain %>%
  filter(
    well_sampled_10
  )


if (
  nrow(well_cells_reference) == 0
) {
  
  stop(
    paste(
      "No well-sampled cells were found",
      "inside the Rivulidae occurrence envelope."
    )
  )
}


all_points_ll <- grid_distance_domain %>%
  st_point_on_surface() %>%
  st_transform(4326)


well_points_ll <- well_cells_reference %>%
  st_point_on_surface() %>%
  st_transform(4326)


sf_use_s2(TRUE)


nearest_id <- st_nearest_feature(
  all_points_ll,
  well_points_ll
)


dist_to_well_km <- st_distance(
  all_points_ll,
  well_points_ll[
    nearest_id,
  ],
  by_element = TRUE
) %>%
  as.numeric() /
  1000


sf_use_s2(FALSE)


grid_distance <- grid_distance_domain %>%
  mutate(
    dist_nearest_well_km =
      dist_to_well_km,
    
    distance_class =
      cut(
        dist_nearest_well_km,
        
        breaks = c(
          -Inf,
          250,
          500,
          Inf
        ),
        
        labels = c(
          "≤250 km",
          "250–500 km",
          ">500 km"
        ),
        
        include.lowest = TRUE
      ),
    
    records_class =
      cut(
        n_records,
        
        breaks = c(
          -Inf,
          0,
          9,
          Inf
        ),
        
        labels = c(
          "0 records",
          "1–9 records",
          "≥10 records"
        ),
        
        include.lowest = TRUE
      ),
    
    bivariate_class =
      paste(
        records_class,
        distance_class,
        sep = " | "
      )
  )


distance_summary <- grid_distance %>%
  st_drop_geometry() %>%
  summarise(
    n_target_cells =
      n(),
    
    n_target_cells_without_records =
      sum(n_records == 0),
    
    n_target_cells_with_records =
      sum(n_records > 0),
    
    n_well_sampled_target_cells =
      sum(
        well_sampled_10,
        na.rm = TRUE
      ),
    
    min_km =
      min(
        dist_nearest_well_km,
        na.rm = TRUE
      ),
    
    mean_km =
      mean(
        dist_nearest_well_km,
        na.rm = TRUE
      ),
    
    median_km =
      median(
        dist_nearest_well_km,
        na.rm = TRUE
      ),
    
    max_km =
      max(
        dist_nearest_well_km,
        na.rm = TRUE
      )
  )


# Bivariate colors --------------------------------------------------------

bivariate_palette <- c(
  "0 records | ≤250 km" =
    "#e8e8e8",
  
  "0 records | 250–500 km" =
    "#e4acac",
  
  "0 records | >500 km" =
    "#c85a5a",
  
  "1–9 records | ≤250 km" =
    "#ace4e4",
  
  "1–9 records | 250–500 km" =
    "#ad9ea5",
  
  "1–9 records | >500 km" =
    "#b05b73",
  
  "≥10 records | ≤250 km" =
    "#5ac8c8",
  
  "≥10 records | 250–500 km" =
    "#5b7c9b",
  
  "≥10 records | >500 km" =
    "#3b3c6e"
)


grid_distance_display <- clip_to_land(
  grid_distance
)


grid_distance_regular_display <- grid_distance_display %>%
  filter(
    !well_sampled_10
  )


well_cells_distance_display <- grid_distance_display %>%
  filter(
    well_sampled_10
  )


# Bivariate legend --------------------------------------------------------

bivariate_legend_data <- expand_grid(
  distance_class = factor(
    c(
      "≤250 km",
      "250–500 km",
      ">500 km"
    ),
    levels = c(
      "≤250 km",
      "250–500 km",
      ">500 km"
    )
  ),
  
  records_class = factor(
    c(
      "0 records",
      "1–9 records",
      "≥10 records"
    ),
    levels = c(
      "0 records",
      "1–9 records",
      "≥10 records"
    )
  )
) %>%
  mutate(
    bivariate_class =
      paste(
        records_class,
        distance_class,
        sep = " | "
      )
  )


bivariate_legend <- ggplot(
  bivariate_legend_data,
  aes(
    x = distance_class,
    y = records_class,
    fill = bivariate_class
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.3
  ) +
  scale_fill_manual(
    values =
      bivariate_palette,
    guide = "none"
  ) +
  scale_x_discrete(
    expand = c(
      0,
      0
    )
  ) +
  scale_y_discrete(
    expand = c(
      0,
      0
    )
  ) +
  labs(
    x = "Distance",
    y = "Records"
  ) +
  theme_minimal(
    base_size = 8
  ) +
  theme(
    panel.grid =
      element_blank(),
    
    axis.title =
      element_text(
        size = 8,
        face = "bold"
      ),
    
    axis.text.x =
      element_text(
        size = 6.5,
        angle = 35,
        hjust = 1,
        color = "black"
      ),
    
    axis.text.y =
      element_text(
        size = 6.5,
        color = "black"
      ),
    
    plot.background =
      element_rect(
        fill = scales::alpha(
          "white",
          0.82
        ),
        color = NA
      ),
    
    plot.margin =
      margin(
        2,
        2,
        2,
        2
      )
  )


# Common Figure 4 tag theme ----------------------------------------------

# Tags are kept within each plot area to prevent A and C from being clipped
# by patchwork. They remain at the upper-left side of each map.

figure4_tag_theme <- theme(
  plot.tag = element_text(
    size = 18,
    face = "plain",
    hjust = 0,
    vjust = 1
  ),
  
  plot.tag.position = "topleft",
  
  plot.tag.location = "margin"
)

# Figure 4D map -----------------------------------------------------------

fig4_D_map <- ggplot() +
  geom_sf(
    data = world_neotropics_equal,
    fill = "gray92",
    color = "gray65",
    linewidth = 0.2
  ) +
  geom_sf(
    data = grid_distance_regular_display,
    aes(
      fill =
        bivariate_class
    ),
    color = NA,
    linewidth = 0
  ) +
  geom_sf(
    data = well_cells_distance_display,
    fill = "#2B8C82",
    color = "black",
    linewidth = 0.7,
    show.legend = FALSE
  ) +
  geom_sf(
    data = world_neotropics_equal,
    fill = NA,
    color = "gray35",
    linewidth = 0.25
  ) +
  scale_fill_manual(
    values =
      bivariate_palette,
    guide = "none"
  ) +
  common_coord +
  common_map_theme +
  figure4_panel_theme +
  labs(
    tag = "(d)"
  ) +
  figure4_tag_theme


# Add enlarged legend without changing Figure 4D dimensions --------------

fig4_D <- fig4_D_map +
  patchwork::inset_element(
    bivariate_legend,
    left = 0.035,
    bottom = 0.075,
    right = 0.45,
    top = 0.39,
    align_to = "panel",
    on_top = TRUE,
    ignore_tag = TRUE
  )


fig4_D


# Figure 4 panel labels ---------------------------------------------------

fig4_A_panel <- fig4_A +
  labs(
    tag = "(a)"
  ) +
  figure4_tag_theme


fig4_B_panel <- fig4_B +
  labs(
    tag = "(b)"
  ) +
  figure4_tag_theme


fig4_C_panel <- fig4_C +
  labs(
    tag = "(c)"
  ) +
  figure4_tag_theme


# Figure 4 complete -------------------------------------------------------

fig4 <- patchwork::wrap_plots(
  A = fig4_A_panel,
  B = fig4_B_panel,
  C = fig4_C_panel,
  D = fig4_D,
  design = "AB\nCD"
) +
  plot_layout(
    widths = c(
      1,
      1
    ),
    
    heights = c(
      1,
      1
    )
  )


fig4


ggsave(
  "Figure_4.tiff",
  plot = fig4,
  width = 10,
  height = 7.5,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)


# ESM4 ------------------------------------------

coverage_stability <- grid_distance_domain %>%
  st_drop_geometry() %>%
  filter(
    n_records >= 3,
    n_records <= 20,
    !is.na(sample_coverage_pct)
  ) %>%
  group_by(
    n_records
  ) %>%
  summarise(
    mean_coverage =
      mean(
        sample_coverage_pct,
        na.rm = TRUE
      ),
    
    sd_coverage =
      sd(
        sample_coverage_pct,
        na.rm = TRUE
      ),
    
    n_cells =
      n(),
    
    .groups = "drop"
  ) %>%
  mutate(
    sd_coverage =
      replace_na(
        sd_coverage,
        0
      ),
    
    lower =
      pmax(
        mean_coverage -
          sd_coverage,
        0
      ),
    
    upper =
      pmin(
        mean_coverage +
          sd_coverage,
        100
      )
  )


fig_S2 <- ggplot(
  coverage_stability,
  aes(
    x = n_records,
    y = mean_coverage
  )
) +
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper
    ),
    fill = "cyan4",
    alpha = 0.22
  ) +
  geom_line(
    linewidth = 1.2,
    color = "cyan4"
  ) +
  geom_point(
    shape = 21,
    size = 3.5,
    stroke = 0.8,
    fill = "cyan4",
    color = "black"
  ) +
  geom_hline(
    yintercept = 70,
    linetype = "dashed",
    linewidth = 0.8,
    color = "gray40"
  ) +
  geom_vline(
    xintercept = 10,
    linetype = "dotted",
    linewidth = 0.8,
    color = "darkorange"
  ) +
  annotate(
    "text",
    x = 10.3,
    y = 5,
    label = "Primary threshold",
    angle = 90,
    hjust = 0,
    size = 3.5,
    color = "darkorange"
  ) +
  scale_x_continuous(
    breaks = 3:20
  ) +
  scale_y_continuous(
    limits = c(
      0,
      100
    ),
    
    breaks = seq(
      0,
      100,
      by = 10
    )
  ) +
  labs(
    x =
      "Number of records per equal-area cell",
    
    y =
      "Mean sample coverage (%)"
  ) +
  theme_classic(
    base_size = 15
  ) +
  theme(
    axis.text =
      element_text(
        color = "black"
      )
  )


fig_S2


ggsave(
  "ESM4.tiff",
  plot = fig_S2,
  width = 7,
  height = 5,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)


# ESM5: alternative record thresholds -------------------------------


well_cells_5_all <- grid_distance_domain %>%
  filter(
    well_sampled_5
  )


well_cells_20_all <- grid_distance_domain %>%
  filter(
    well_sampled_20
  )


well_cells_5_display <- clip_to_land(
  well_cells_5_all
)


well_cells_20_display <- clip_to_land(
  well_cells_20_all
)


# ESM5 A: minimum of 5 records ---------------------------------------

fig_S3_A <- ggplot() +
  geom_sf(
    data = world_neotropics_equal,
    fill = "gray92",
    color = "gray65",
    linewidth = 0.2
  ) +
  geom_sf(
    data = well_cells_5_display,
    aes(
      fill =
        sample_coverage_pct
    ),
    color = "black",
    linewidth = 0.12,
    alpha = 0.9
  ) +
  geom_sf(
    data = world_neotropics_equal,
    fill = NA,
    color = "gray35",
    linewidth = 0.25
  ) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    
    limits = c(
      70,
      100
    ),
    
    breaks = c(
      70,
      80,
      90,
      100
    ),
    
    oob =
      scales::squish,
    
    name =
      "Completeness (%)"
  ) +
  common_coord +
  common_map_theme +
  common_legend_theme +
  theme(
    legend.position = c(
      0.19,
      0.15
    )
  ) +
  horizontal_colorbar


# ESM 5B: minimum of 20 records --------------------------------------

fig_S3_B <- ggplot() +
  geom_sf(
    data = world_neotropics_equal,
    fill = "gray92",
    color = "gray65",
    linewidth = 0.2
  ) +
  geom_sf(
    data = well_cells_20_display,
    aes(
      fill =
        sample_coverage_pct
    ),
    color = "black",
    linewidth = 0.12,
    alpha = 0.9
  ) +
  geom_sf(
    data = world_neotropics_equal,
    fill = NA,
    color = "gray35",
    linewidth = 0.25
  ) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    
    limits = c(
      70,
      100
    ),
    
    breaks = c(
      70,
      80,
      90,
      100
    ),
    
    oob =
      scales::squish,
    
    name =
      "Completeness (%)"
  ) +
  common_coord +
  common_map_theme +
  common_legend_theme +
  theme(
    legend.position = c(
      0.19,
      0.15
    )
  ) +
  horizontal_colorbar


fig_S3 <- (
  fig_S3_A |
    fig_S3_B
) +
  plot_layout(
    widths = c(
      1,
      1
    )
  ) +
  plot_annotation(
    tag_levels = "a",
    tag_prefix = "(",
    tag_suffix = ")"
  )


fig_S3


ggsave(
  "ESM5.tiff",
  plot = fig_S3,
  width = 10,
  height = 5,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)


# Final summaries ---------------------------------------------------------

grid_area_check

occ_assignment_check

grid_record_check

wallace_sampling_summary

well_sampled_thresholds_summary

distance_summary

coverage_stability


# Conservation Shortfall ------------------------------------------------------

# Figure 5 -----------------------------------
library(ggplot2)

dados <- data.frame(
  categoria = factor(c("NE", "DD", "LC", "NT", "VU", "EN", "CR"),
                     levels = c("NE", "DD", "LC", "NT", "VU", "EN", "CR")),
  n = c(74, 62, 145, 39, 48, 68, 63)
)

cores <- c(NE = "#D3D3D3", DD = "#8C8C8C", LC = "#00B050", NT = "#C3DC3A",
           VU = "#FFD740", EN = "#FF8C1A", CR = "#FF1414")

grupos <- data.frame(
  rotulo = c(
    paste0("All species (n= ", sum(dados$n), ")"),
    paste0("Evaluated (n= ", sum(dados$n[dados$categoria != "NE"]), ")"),
    paste0("Adequate data (n= ", sum(dados$n[!dados$categoria %in% c("NE", "DD")]), ")"),
    paste0("Threatened (n= ", sum(dados$n[dados$categoria %in% c("VU", "EN", "CR")]), ")")
  ),
  x_ini = c(0.9, 1.9, 2.9, 4.9),
  x_fim = 7.75,
  y = c(181, 168, 155, 141)
)

fig <- ggplot(dados, aes(x = categoria, y = n, fill = categoria)) +
  geom_col(width = 0.75, colour = "grey20", linewidth = 0.3) +
  geom_text(aes(label = n), vjust = -0.4, size = 5) +
  geom_segment(data = grupos,
               aes(x = x_ini, xend = x_fim, y = y, yend = y),
               inherit.aes = FALSE, linewidth = 0.5) +
  geom_text(data = grupos,
            aes(x = x_ini, y = y + 2, label = rotulo),
            inherit.aes = FALSE, hjust = 0, vjust = 0, size = 5) +
  scale_fill_manual(values = cores) +
  scale_y_continuous(breaks = seq(0, 160, 20), expand = c(0, 0)) +
  annotate("segment", x = 0.35, xend = 0.35, y = 0, yend = 165, linewidth = 0.5) +
  coord_cartesian(ylim = c(0, 190), xlim = c(0.35, 7.65), expand = FALSE, clip = "off") +
  labs(x = "Category", y = "Species Number") +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(face = "bold", colour = "black", size = 14),
    axis.text.y = element_text(colour = "black"),
    axis.line.y = element_blank(),
    plot.margin = margin(10, 30, 10, 10)
  )

ggsave("Fig5_IUCN_categories.png", fig, width = 8, height = 6.5, dpi = 300)

# Figure 6 ---------------------------------------------------------------

stopifnot(
  all(
    c(
      "first_assessment_year_IUCN",
      "current_category_IUCN_SALVE"
    ) %in% names(species)
  )
)


fig6_data <- species %>%
  filter(
    status == "valid"
  ) %>%
  transmute(
    Species = species_without_authors,
    
    year_description =
      suppressWarnings(as.numeric(year_description)),
    
    first_assessment_year =
      suppressWarnings(as.numeric(first_assessment_year_IUCN)),
    
    current_category =
      str_squish(as.character(current_category_IUCN_SALVE)),
    
    current_category = if_else(
      is.na(current_category) | current_category == "",
      "NE",
      current_category
    )
  )


fig6_x <- function(year) {
  case_when(
    year == 1821 ~ 0,
    year == 1900 ~ 1.2,
    year >= 1964 ~ 2.4 + ((year - 1964) / (2026 - 1964)) * 7.6
  )
}


fig6_temporal <- tibble(
  year = c(1821, 1900, 1964:2026)
) %>%
  mutate(
    valid_species = map_int(
      year,
      ~ sum(
        !is.na(fig6_data$year_description) &
          fig6_data$year_description <= .x
      )
    ),
    
    assessed_species = map_int(
      year,
      ~ sum(
        !is.na(fig6_data$first_assessment_year) &
          fig6_data$current_category != "NE" &
          fig6_data$first_assessment_year <= .x
      )
    ),
    
    not_assessed_species =
      valid_species - assessed_species,
    
    x_plot =
      fig6_x(year)
  )


fig6_long <- fig6_temporal %>%
  select(
    year,
    x_plot,
    not_assessed_species,
    assessed_species
  ) %>%
  pivot_longer(
    cols = c(
      not_assessed_species,
      assessed_species
    ),
    names_to = "series",
    values_to = "n_species"
  ) %>%
  mutate(
    series = dplyr::recode(
      series,
      not_assessed_species = "Valid species not yet assessed",
      assessed_species = "Assessed species"
    )
  )


fig6_breaks <- tibble(
  year = c(1821, 1900, 1964, 1980, 2000, 2020, 2026)
) %>%
  mutate(
    x_plot = fig6_x(year)
  )


fig6_deficit_summary <- fig6_temporal %>%
  summarise(
    max_deficit =
      max(not_assessed_species),
    
    year_max_deficit =
      year[which.max(not_assessed_species)],
    
    deficit_2026 =
      not_assessed_species[year == 2026],
    
    assessed_species_2026 =
      assessed_species[year == 2026],
    
    valid_species_2026 =
      valid_species[year == 2026]
  )

fig6_deficit_summary


fig6_x_1964 <- fig6_breaks$x_plot[fig6_breaks$year == 1964]


fig6 <- ggplot(
  fig6_long,
  aes(
    x = x_plot,
    y = n_species,
    color = series
  )
) +
  geom_line(
    linewidth = 1.3
  ) +
  geom_vline(
    xintercept = fig6_x_1964,
    linetype = "dashed",
    linewidth = 0.8,
    color = "black"
  ) +
  annotate(
    "text",
    x = fig6_x_1964 + 0.15,
    y = max(fig6_long$n_species, na.rm = TRUE) * 0.95,
    label = "IUCN Red List",
    hjust = 0,
    size = 4
  ) +
  annotate(
    "text",
    x = 0.6,
    y = -25,
    label = "//",
    size = 6
  ) +
  annotate(
    "text",
    x = 1.8,
    y = -25,
    label = "//",
    size = 6
  ) +
  scale_color_manual(
    values = c(
      "Assessed species" = "red3",
      "Valid species not yet assessed" = "black"
    )
  ) +
  scale_x_continuous(
    breaks = fig6_breaks$x_plot,
    labels = fig6_breaks$year,
    limits = c(-0.2, 10.2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_y_continuous(
    breaks = scales::pretty_breaks(n = 8),
    expand = expansion(mult = c(0.08, 0.05))
  ) +
  labs(
    x = "Year",
    y = "Number of species",
    color = NULL
  ) +
  theme_classic(
    base_size = 14
  ) +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 12),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    panel.grid.minor = element_blank()
  )

fig6


ggsave(
  "Figure_6.tiff",
  plot = fig6,
  width = 10,
  height = 5.5,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)
