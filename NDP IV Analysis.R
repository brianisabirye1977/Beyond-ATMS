# ============================================================
# NDPIV EX-ANTE PROGRAMME INVESTMENT MODELLING SCRIPT
# Uganda NDPIV 2025/26–2029/30
# Scenario-Based Multi-Criteria Development Impact Model
# ============================================================

# ============================================================
# IMPORTANT MODEL NOTE
# ------------------------------------------------------------
# This script is an ex-ante analytical model.
# It is NOT an official Government forecast.
#
# Official inputs:
# - Programme financing values are taken from the NDP IV
#   programme costing framework.
#
# Analytical assumptions:
# - Development impact scores are expert/model assumptions.
# - Scenario weights are analytical policy assumptions.
# - Synergy multipliers are analytical assumptions.
# - GDP pathway results are illustrative scenario pathways,
#   not official GDP projections.
# ============================================================


# -----------------------------
# 1. INSTALL AND LOAD PACKAGES
# -----------------------------

packages <- c(
  "tidyverse",
  "janitor",
  "scales",
  "ggplot2",
  "readr",
  "writexl",
  "ggrepel",
  "patchwork",
  "igraph",
  "ggraph",
  "tidygraph"
)

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages)

lapply(packages, library, character.only = TRUE)

set.seed(123)


# -----------------------------
# 2. CREATE PROJECT FOLDERS
# -----------------------------

project_dir <- "NDPIV_ExAnte_Programme_Model"

dirs <- c(
  project_dir,
  file.path(project_dir, "data"),
  file.path(project_dir, "outputs"),
  file.path(project_dir, "outputs/tables"),
  file.path(project_dir, "outputs/figures"),
  file.path(project_dir, "outputs/bundle_analysis"),
  file.path(project_dir, "outputs/bundle_analysis/tables"),
  file.path(project_dir, "outputs/bundle_analysis/figures"),
  file.path(project_dir, "outputs/three_additions"),
  file.path(project_dir, "outputs/three_additions/tables"),
  file.path(project_dir, "outputs/three_additions/figures")
)

lapply(dirs, dir.create, showWarnings = FALSE, recursive = TRUE)


# ============================================================
# 3. NDPIV PROGRAMME DATABASE
# ============================================================

# SOURCE NOTE:
# The cost values below are from the Uganda NDP IV programme
# costing framework for FY2025/26–2029/30.
#
# Units:
# - cost_shs_bn = total programme cost, Uganda Shillings billion
# - public_cost_shs_bn = public-sector financing, Shs billion
# - private_cost_shs_bn = estimated private contribution, Shs billion
#
# For some programmes:
# private_cost_shs_bn = total cost - public cost
#
# ASSUMPTION NOTE:
# The scores below are NOT official NDP IV statistics.
# They are expert-assigned analytical scores on a 0–10 scale.
#
# They approximate relative programme contribution to:
# - GDP growth
# - employment
# - poverty reduction
# - industrialisation
# - climate resilience
# - fiscal efficiency
# - private-sector crowd-in
# - implementation feasibility


ndp_programmes <- tribble(
  ~programme, ~cost_shs_bn, ~public_cost_shs_bn, ~private_cost_shs_bn,
  ~gdp_score, ~jobs_score, ~poverty_score, ~industrial_score,
  ~climate_score, ~fiscal_score, ~private_crowd_in, ~implementation_score,
  
  "Agro-Industrialisation", 32349, 15972, 16378,
  8.5, 9.5, 9.0, 8.5, 7.0, 7.5, 8.0, 7.5,
  
  "Sustainable Petroleum and Minerals Development", 22753, 12568, 10184,
  8.0, 6.5, 5.5, 8.5, 4.0, 8.5, 8.5, 6.5,
  
  "Tourism Development", 19263, 4643, 14621,
  7.0, 8.0, 7.0, 5.5, 6.5, 7.5, 7.5, 7.0,
  
  "Innovation, Technology Development and Transfer", 7406, 4279, 3127,
  7.5, 6.5, 6.0, 8.0, 7.0, 7.0, 8.0, 6.5,
  
  "Private Sector Development", 31672, 13013, 18660,
  9.0, 8.0, 7.0, 8.5, 6.5, 9.0, 9.5, 7.5,
  
  "Manufacturing", 8872, 2247, 6625,
  9.0, 8.5, 7.0, 9.5, 5.5, 8.5, 9.0, 7.0,
  
  "Climate Change, Natural Resource, Environment and Water Management", 4234, 3372, 861,
  6.5, 6.5, 8.0, 6.0, 9.5, 6.5, 6.0, 6.5,
  
  "Integrated Transport Infrastructure and Services", 81554, 40112, 41441,
  9.0, 7.5, 7.0, 9.0, 5.5, 7.5, 8.5, 7.0,
  
  "Sustainable Energy Development", 15243, 9349, 5894,
  10.0, 8.0, 8.0, 9.5, 8.5, 8.5, 9.5, 7.5,
  
  "Digital Transformation", 9118, 2302, 6816,
  8.5, 7.0, 7.0, 8.5, 7.5, 8.0, 9.0, 7.0,
  
  "Sustainable Urbanisation and Housing", 3029, 1806, 1223,
  7.0, 7.5, 7.5, 7.0, 6.5, 6.5, 7.0, 6.5,
  
  "Human Capital Development", 111213, 64467, 46746,
  8.5, 9.0, 10.0, 7.5, 7.0, 7.0, 7.0, 8.0,
  
  "Regional Balanced Development", 12326, 8366, 3960,
  6.5, 7.5, 8.5, 5.5, 7.0, 6.0, 5.5, 6.5,
  
  "Public Sector Transformation", 2120, 2120, 0,
  6.5, 5.5, 6.5, 6.5, 6.0, 8.0, 6.0, 6.0,
  
  "Governance and Security", 58637, 54734, 3903,
  7.0, 5.5, 6.5, 6.5, 6.0, 7.5, 6.5, 7.0,
  
  "Administration of Justice", 2998, 2998, 0,
  5.5, 4.5, 6.0, 5.5, 5.0, 7.0, 5.5, 6.0,
  
  "Legislation, Oversight and Representation", 6283, 6283, 0,
  4.5, 4.0, 5.5, 4.5, 5.0, 6.5, 4.5, 6.0,
  
  "Development Plan Implementation", 11573, 11573, 0,
  7.0, 5.5, 6.5, 7.0, 6.5, 8.5, 6.5, 6.5
)


# ============================================================
# 4. HELPER FUNCTIONS
# ============================================================

# MODEL NOTE:
# normalize01 rescales each indicator from 0 to 1.
# This allows indicators measured on different ranges to be combined.
# If all values are identical, the function assigns 0.5 to all observations.

normalize01 <- function(x) {
  if (max(x, na.rm = TRUE) == min(x, na.rm = TRUE)) {
    return(rep(0.5, length(x)))
  }
  (x - min(x, na.rm = TRUE)) /
    (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}


# MODEL NOTE:
# rank_programmes calculates a composite impact score under each scenario.
# The weights determine which objective is prioritised.
#
# INTERPRETATION NOTE:
# impact_percent does NOT mean actual GDP contribution.
# It is a relative transformation weight within the model.

rank_programmes <- function(data, weights, scenario_name) {
  
  data %>%
    mutate(
      public_cost_efficiency = 1 / public_cost_shs_bn,
      total_cost_efficiency = 1 / cost_shs_bn,
      
      public_cost_efficiency = normalize01(public_cost_efficiency),
      total_cost_efficiency = normalize01(total_cost_efficiency),
      
      private_finance_share = private_cost_shs_bn / cost_shs_bn,
      private_finance_share = normalize01(private_finance_share),
      
      impact_score =
        weights["gdp"] * normalize01(gdp_score) +
        weights["jobs"] * normalize01(jobs_score) +
        weights["poverty"] * normalize01(poverty_score) +
        weights["industrial"] * normalize01(industrial_score) +
        weights["climate"] * normalize01(climate_score) +
        weights["fiscal"] * normalize01(fiscal_score) +
        weights["private"] * normalize01(private_crowd_in) +
        weights["implementation"] * normalize01(implementation_score) +
        weights["cost_efficiency"] * public_cost_efficiency,
      
      impact_percent = impact_score / sum(impact_score, na.rm = TRUE) * 100,
      
      impact_per_public_shilling = impact_score / public_cost_shs_bn,
      impact_per_total_shilling = impact_score / cost_shs_bn,
      
      scenario = scenario_name,
      rank = dense_rank(desc(impact_score))
    ) %>%
    arrange(rank)
}


# ============================================================
# 5. DEFINE POLICY SCENARIOS
# ============================================================

# ASSUMPTION NOTE:
# Scenario weights are analytical choices.
# They reflect different policy priorities, not official NDP IV weights.
#
# The weights in each scenario sum to 1.
#
# Example:
# - GDP Growth Scenario gives highest weight to GDP and industrialisation.
# - Poverty Reduction Scenario gives highest weight to poverty and jobs.
# - Climate Resilience Scenario gives highest weight to climate.
# - Balanced Transformation Scenario distributes weights more evenly.

scenarios <- list(
  
  "GDP Growth Scenario" = c(
    gdp = 0.35, jobs = 0.10, poverty = 0.05,
    industrial = 0.20, climate = 0.05, fiscal = 0.10,
    private = 0.10, implementation = 0.03, cost_efficiency = 0.02
  ),
  
  "Employment Scenario" = c(
    gdp = 0.15, jobs = 0.35, poverty = 0.15,
    industrial = 0.10, climate = 0.05, fiscal = 0.05,
    private = 0.08, implementation = 0.05, cost_efficiency = 0.02
  ),
  
  "Poverty Reduction Scenario" = c(
    gdp = 0.10, jobs = 0.20, poverty = 0.35,
    industrial = 0.05, climate = 0.10, fiscal = 0.05,
    private = 0.05, implementation = 0.07, cost_efficiency = 0.03
  ),
  
  "Industrialisation Scenario" = c(
    gdp = 0.20, jobs = 0.10, poverty = 0.05,
    industrial = 0.35, climate = 0.03, fiscal = 0.07,
    private = 0.12, implementation = 0.05, cost_efficiency = 0.03
  ),
  
  "Climate Resilience Scenario" = c(
    gdp = 0.10, jobs = 0.10, poverty = 0.15,
    industrial = 0.05, climate = 0.35, fiscal = 0.05,
    private = 0.05, implementation = 0.10, cost_efficiency = 0.05
  ),
  
  "Fiscal Efficiency Scenario" = c(
    gdp = 0.20, jobs = 0.10, poverty = 0.10,
    industrial = 0.10, climate = 0.05, fiscal = 0.20,
    private = 0.10, implementation = 0.05, cost_efficiency = 0.10
  ),
  
  "Balanced Transformation Scenario" = c(
    gdp = 0.18, jobs = 0.15, poverty = 0.15,
    industrial = 0.15, climate = 0.10, fiscal = 0.10,
    private = 0.08, implementation = 0.06, cost_efficiency = 0.03
  )
)


# ============================================================
# 6. RUN SCENARIO MODEL
# ============================================================

scenario_results <- map2_dfr(
  scenarios,
  names(scenarios),
  ~ rank_programmes(ndp_programmes, .x, .y)
)

write_csv(
  scenario_results,
  file.path(project_dir, "outputs/tables/ndpiv_scenario_rankings.csv")
)

write_xlsx(
  scenario_results,
  file.path(project_dir, "outputs/tables/ndpiv_scenario_rankings.xlsx")
)


# ============================================================
# 7. TOP PROGRAMMES BY SCENARIO
# ============================================================

top_by_scenario <- scenario_results %>%
  group_by(scenario) %>%
  slice_min(rank, n = 5) %>%
  ungroup()

write_csv(
  top_by_scenario,
  file.path(project_dir, "outputs/tables/top_5_programmes_by_scenario.csv")
)


# ============================================================
# 8. ROBUSTNESS RANKING
# ============================================================

# INTERPRETATION NOTE:
# A robust programme is one that performs well across many scenarios,
# not only under one policy priority.

robust_ranking <- scenario_results %>%
  group_by(programme) %>%
  summarise(
    average_rank = mean(rank),
    best_rank = min(rank),
    worst_rank = max(rank),
    average_impact_percent = mean(impact_percent),
    rank_volatility = sd(rank),
    public_cost_shs_bn = first(public_cost_shs_bn),
    total_cost_shs_bn = first(cost_shs_bn),
    private_cost_shs_bn = first(private_cost_shs_bn),
    .groups = "drop"
  ) %>%
  arrange(average_rank)

write_csv(
  robust_ranking,
  file.path(project_dir, "outputs/tables/robust_average_programme_ranking.csv")
)


# ============================================================
# 9. MONTE CARLO UNCERTAINTY SIMULATION
# ============================================================

# MODEL NOTE:
# Monte Carlo simulation tests uncertainty around the expert scores.
# Each score is randomly varied around its assumed value.
#
# This helps show whether a programme remains highly ranked even when
# assumptions change.
#
# sd = 0.75 means moderate uncertainty around each expert score.

n_sim <- 5000

monte_carlo_results <- map_dfr(1:n_sim, function(i) {
  
  simulated_data <- ndp_programmes %>%
    mutate(
      across(
        c(
          gdp_score, jobs_score, poverty_score, industrial_score,
          climate_score, fiscal_score, private_crowd_in,
          implementation_score
        ),
        ~ pmin(pmax(rnorm(n(), mean = ., sd = 0.75), 1), 10)
      )
    )
  
  rank_programmes(
    simulated_data,
    scenarios[["Balanced Transformation Scenario"]],
    "Monte Carlo Balanced Scenario"
  ) %>%
    mutate(simulation = i)
})

mc_summary <- monte_carlo_results %>%
  group_by(programme) %>%
  summarise(
    mean_rank = mean(rank),
    median_rank = median(rank),
    probability_top_1 = mean(rank == 1) * 100,
    probability_top_3 = mean(rank <= 3) * 100,
    probability_top_5 = mean(rank <= 5) * 100,
    mean_impact_percent = mean(impact_percent),
    lower_95 = quantile(impact_percent, 0.025),
    upper_95 = quantile(impact_percent, 0.975),
    .groups = "drop"
  ) %>%
  arrange(mean_rank)

write_csv(
  mc_summary,
  file.path(project_dir, "outputs/tables/monte_carlo_uncertainty_summary.csv")
)


# ============================================================
# 10. PROGRAMME INTERACTION EFFECTS
# ============================================================

# ASSUMPTION NOTE:
# These interaction scores are analytical estimates.
# They capture likely complementarities between programmes.
#
# Example:
# Energy × Manufacturing is high because reliable electricity
# supports industrial production, value addition and exports.

interaction_effects <- tribble(
  ~interaction_pair, ~programme_1, ~programme_2, ~synergy_score,
  "Energy × Human Capital", "Sustainable Energy Development", "Human Capital Development", 9.5,
  "Energy × Manufacturing", "Sustainable Energy Development", "Manufacturing", 9.5,
  "Energy × Agro-Industrialisation", "Sustainable Energy Development", "Agro-Industrialisation", 9.0,
  "Transport × Agro-Industrialisation", "Integrated Transport Infrastructure and Services", "Agro-Industrialisation", 9.0,
  "Digital × Private Sector", "Digital Transformation", "Private Sector Development", 8.5,
  "Human Capital × Innovation", "Human Capital Development", "Innovation, Technology Development and Transfer", 8.5,
  "Petroleum and Minerals × Manufacturing", "Sustainable Petroleum and Minerals Development", "Manufacturing", 8.0,
  "Urbanisation × Transport", "Sustainable Urbanisation and Housing", "Integrated Transport Infrastructure and Services", 8.0,
  "Environment × Agro-Industrialisation", "Climate Change, Natural Resource, Environment and Water Management", "Agro-Industrialisation", 7.5
)

write_csv(
  interaction_effects,
  file.path(project_dir, "outputs/tables/programme_interaction_effects.csv")
)


# ============================================================
# 11. PUBLIC VS PRIVATE FINANCING SUMMARY
# ============================================================

financing_summary <- ndp_programmes %>%
  mutate(
    public_share_percent = public_cost_shs_bn / cost_shs_bn * 100,
    private_share_percent = private_cost_shs_bn / cost_shs_bn * 100
  ) %>%
  arrange(desc(cost_shs_bn))

write_csv(
  financing_summary,
  file.path(project_dir, "outputs/tables/programme_financing_summary.csv")
)


# ============================================================
# 12. BASIC FIGURES
# ============================================================

gdp_plot <- scenario_results %>%
  filter(scenario == "GDP Growth Scenario") %>%
  ggplot(aes(x = reorder(programme, impact_percent), y = impact_percent)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "NDPIV Programme Ranking under GDP Growth Scenario",
    x = NULL,
    y = "Estimated Transformation Weight (%)"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(project_dir, "outputs/figures/gdp_growth_scenario_ranking.png"),
  gdp_plot,
  width = 11,
  height = 8,
  dpi = 300
)


balanced_plot <- scenario_results %>%
  filter(scenario == "Balanced Transformation Scenario") %>%
  ggplot(aes(x = reorder(programme, impact_percent), y = impact_percent)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "NDPIV Programme Ranking under Balanced Transformation Scenario",
    x = NULL,
    y = "Estimated Transformation Weight (%)"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(project_dir, "outputs/figures/balanced_transformation_ranking.png"),
  balanced_plot,
  width = 11,
  height = 8,
  dpi = 300
)


robust_plot <- robust_ranking %>%
  ggplot(aes(x = reorder(programme, -average_rank), y = average_rank)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = best_rank, ymax = worst_rank), width = 0.2) +
  coord_flip() +
  scale_y_reverse() +
  labs(
    title = "Robustness of NDPIV Programme Rankings Across Scenarios",
    subtitle = "Lower average rank indicates stronger performance",
    x = NULL,
    y = "Average Rank Across Scenarios"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(project_dir, "outputs/figures/robustness_ranking_plot.png"),
  robust_plot,
  width = 11,
  height = 8,
  dpi = 300
)


mc_plot <- mc_summary %>%
  ggplot(aes(x = reorder(programme, probability_top_5), y = probability_top_5)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Probability of Ranking in Top 5 Programmes",
    subtitle = "Monte Carlo simulation under balanced transformation scenario",
    x = NULL,
    y = "Probability of Top-5 Ranking (%)"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(project_dir, "outputs/figures/monte_carlo_top5_probability.png"),
  mc_plot,
  width = 11,
  height = 8,
  dpi = 300
)


heatmap_plot <- scenario_results %>%
  select(programme, scenario, impact_percent) %>%
  ggplot(aes(x = scenario, y = programme, fill = impact_percent)) +
  geom_tile() +
  labs(
    title = "NDPIV Programme Performance Across Ex-Ante Scenarios",
    x = NULL,
    y = NULL,
    fill = "Impact %"
  ) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(
  file.path(project_dir, "outputs/figures/scenario_heatmap.png"),
  heatmap_plot,
  width = 12,
  height = 9,
  dpi = 300
)


cost_impact_plot <- scenario_results %>%
  filter(scenario == "Balanced Transformation Scenario") %>%
  ggplot(aes(
    x = public_cost_shs_bn,
    y = impact_percent,
    label = programme
  )) +
  geom_point(size = 3) +
  ggrepel::geom_text_repel(size = 3, max.overlaps = 20) +
  scale_x_continuous(labels = comma) +
  labs(
    title = "NDPIV Public Cost versus Ex-Ante Transformation Impact",
    subtitle = "Balanced Transformation Scenario",
    x = "Public Cost, Shs Billion",
    y = "Estimated Transformation Weight (%)"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(project_dir, "outputs/figures/public_cost_vs_impact.png"),
  cost_impact_plot,
  width = 12,
  height = 8,
  dpi = 300
)


financing_long <- financing_summary %>%
  select(programme, public_cost_shs_bn, private_cost_shs_bn) %>%
  pivot_longer(
    cols = c(public_cost_shs_bn, private_cost_shs_bn),
    names_to = "financing_source",
    values_to = "amount_shs_bn"
  ) %>%
  mutate(
    financing_source = case_when(
      financing_source == "public_cost_shs_bn" ~ "Public",
      financing_source == "private_cost_shs_bn" ~ "Private",
      TRUE ~ financing_source
    )
  )

financing_plot <- financing_long %>%
  ggplot(aes(
    x = reorder(programme, amount_shs_bn),
    y = amount_shs_bn,
    fill = financing_source
  )) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(
    title = "NDPIV Programme Financing Structure",
    x = NULL,
    y = "Shs Billion",
    fill = "Source"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(project_dir, "outputs/figures/programme_financing_structure.png"),
  financing_plot,
  width = 12,
  height = 8,
  dpi = 300
)


# ============================================================
# 13. DEFINE 4-PROGRAMME BUNDLES
# ============================================================

# POLICY NOTE:
# ATMS Baseline reflects the commonly discussed anchor sectors:
# Agro-Industrialisation, Tourism, Minerals/Petroleum, and Science/
# Technology/Innovation.
#
# Alternative bundles test whether other combinations may deliver
# stronger transformation impact, higher fiscal efficiency, stronger
# private-sector crowd-in, or better implementation balance.

bundle_definitions <- tribble(
  ~bundle_name, ~programme,
  
  "ATMS Baseline", "Agro-Industrialisation",
  "ATMS Baseline", "Tourism Development",
  "ATMS Baseline", "Sustainable Petroleum and Minerals Development",
  "ATMS Baseline", "Innovation, Technology Development and Transfer",
  
  "Energy-Industrialisation Bundle", "Sustainable Energy Development",
  "Energy-Industrialisation Bundle", "Manufacturing",
  "Energy-Industrialisation Bundle", "Private Sector Development",
  "Energy-Industrialisation Bundle", "Integrated Transport Infrastructure and Services",
  
  "Human Capital Productivity Bundle", "Human Capital Development",
  "Human Capital Productivity Bundle", "Sustainable Energy Development",
  "Human Capital Productivity Bundle", "Digital Transformation",
  "Human Capital Productivity Bundle", "Private Sector Development",
  
  "Inclusive Growth Bundle", "Human Capital Development",
  "Inclusive Growth Bundle", "Agro-Industrialisation",
  "Inclusive Growth Bundle", "Regional Balanced Development",
  "Inclusive Growth Bundle", "Sustainable Energy Development",
  
  "Green Growth Bundle", "Sustainable Energy Development",
  "Green Growth Bundle", "Climate Change, Natural Resource, Environment and Water Management",
  "Green Growth Bundle", "Agro-Industrialisation",
  "Green Growth Bundle", "Digital Transformation",
  
  "Export Competitiveness Bundle", "Manufacturing",
  "Export Competitiveness Bundle", "Integrated Transport Infrastructure and Services",
  "Export Competitiveness Bundle", "Tourism Development",
  "Export Competitiveness Bundle", "Private Sector Development",
  
  "Fiscal Efficiency Bundle", "Manufacturing",
  "Fiscal Efficiency Bundle", "Digital Transformation",
  "Fiscal Efficiency Bundle", "Tourism Development",
  "Fiscal Efficiency Bundle", "Public Sector Transformation",
  
  "Institutional Delivery Bundle", "Public Sector Transformation",
  "Institutional Delivery Bundle", "Governance and Security",
  "Institutional Delivery Bundle", "Administration of Justice",
  "Institutional Delivery Bundle", "Development Plan Implementation"
)


missing_programmes <- bundle_definitions %>%
  anti_join(ndp_programmes, by = "programme")

if (nrow(missing_programmes) > 0) {
  print(missing_programmes)
  stop("Some bundle programme names do not match ndp_programmes.")
}


# ============================================================
# 14. BUNDLE RESULTS BY SCENARIO
# ============================================================

bundle_results <- scenario_results %>%
  inner_join(bundle_definitions, by = "programme") %>%
  group_by(scenario, bundle_name) %>%
  summarise(
    bundle_impact_score = sum(impact_score, na.rm = TRUE),
    bundle_impact_percent = sum(impact_percent, na.rm = TRUE),
    total_cost_shs_bn = sum(cost_shs_bn, na.rm = TRUE),
    public_cost_shs_bn = sum(public_cost_shs_bn, na.rm = TRUE),
    private_cost_shs_bn = sum(private_cost_shs_bn, na.rm = TRUE),
    private_share_percent = private_cost_shs_bn / total_cost_shs_bn * 100,
    impact_per_public_shilling = bundle_impact_score / public_cost_shs_bn,
    impact_per_total_shilling = bundle_impact_score / total_cost_shs_bn,
    .groups = "drop"
  ) %>%
  group_by(scenario) %>%
  mutate(
    bundle_rank = dense_rank(desc(bundle_impact_score)),
    bundle_relative_percent =
      bundle_impact_score / sum(bundle_impact_score, na.rm = TRUE) * 100
  ) %>%
  ungroup() %>%
  arrange(scenario, bundle_rank)

write_csv(
  bundle_results,
  file.path(project_dir, "outputs/bundle_analysis/tables/bundle_results_by_scenario.csv")
)


# ============================================================
# 15. DIRECT COMPARISON AGAINST ATMS
# ============================================================

atms_reference <- bundle_results %>%
  filter(bundle_name == "ATMS Baseline") %>%
  select(
    scenario,
    atms_impact_score = bundle_impact_score,
    atms_impact_percent = bundle_impact_percent,
    atms_public_cost = public_cost_shs_bn,
    atms_efficiency = impact_per_public_shilling
  )

bundle_vs_atms <- bundle_results %>%
  left_join(atms_reference, by = "scenario") %>%
  mutate(
    impact_score_difference = bundle_impact_score - atms_impact_score,
    impact_percent_difference = bundle_impact_percent - atms_impact_percent,
    public_cost_difference = public_cost_shs_bn - atms_public_cost,
    efficiency_difference = impact_per_public_shilling - atms_efficiency,
    beats_atms_on_impact = bundle_impact_score > atms_impact_score,
    beats_atms_on_efficiency = impact_per_public_shilling > atms_efficiency
  ) %>%
  arrange(scenario, desc(impact_score_difference))

write_csv(
  bundle_vs_atms,
  file.path(project_dir, "outputs/bundle_analysis/tables/bundle_vs_atms.csv")
)


# ============================================================
# 16. ROBUST BUNDLE RANKING
# ============================================================

bundle_robustness <- bundle_results %>%
  group_by(bundle_name) %>%
  summarise(
    average_rank = mean(bundle_rank),
    best_rank = min(bundle_rank),
    worst_rank = max(bundle_rank),
    rank_volatility = sd(bundle_rank),
    average_impact_percent = mean(bundle_impact_percent),
    average_efficiency = mean(impact_per_public_shilling),
    average_public_cost = mean(public_cost_shs_bn),
    times_ranked_1st = sum(bundle_rank == 1),
    .groups = "drop"
  ) %>%
  arrange(average_rank)

write_csv(
  bundle_robustness,
  file.path(project_dir, "outputs/bundle_analysis/tables/bundle_robustness_summary.csv")
)


bundle_atms_summary <- bundle_vs_atms %>%
  group_by(bundle_name) %>%
  summarise(
    scenarios_beating_atms_on_impact = sum(beats_atms_on_impact, na.rm = TRUE),
    scenarios_beating_atms_on_efficiency = sum(beats_atms_on_efficiency, na.rm = TRUE),
    average_impact_difference = mean(impact_score_difference, na.rm = TRUE),
    average_efficiency_difference = mean(efficiency_difference, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(scenarios_beating_atms_on_impact), desc(average_impact_difference))

write_csv(
  bundle_atms_summary,
  file.path(project_dir, "outputs/bundle_analysis/tables/bundle_atms_summary.csv")
)


# ============================================================
# 17. MONTE CARLO BUNDLE TEST
# ============================================================

mc_bundle_results <- monte_carlo_results %>%
  inner_join(bundle_definitions, by = "programme") %>%
  group_by(simulation, bundle_name) %>%
  summarise(
    bundle_impact_score = sum(impact_score, na.rm = TRUE),
    bundle_impact_percent = sum(impact_percent, na.rm = TRUE),
    public_cost_shs_bn = sum(public_cost_shs_bn, na.rm = TRUE),
    impact_per_public_shilling = bundle_impact_score / public_cost_shs_bn,
    .groups = "drop"
  ) %>%
  group_by(simulation) %>%
  mutate(bundle_rank = dense_rank(desc(bundle_impact_score))) %>%
  ungroup()

mc_atms <- mc_bundle_results %>%
  filter(bundle_name == "ATMS Baseline") %>%
  select(
    simulation,
    atms_score = bundle_impact_score,
    atms_efficiency = impact_per_public_shilling
  )

mc_bundle_summary <- mc_bundle_results %>%
  left_join(mc_atms, by = "simulation") %>%
  group_by(bundle_name) %>%
  summarise(
    mean_rank = mean(bundle_rank),
    median_rank = median(bundle_rank),
    probability_rank_1 = mean(bundle_rank == 1) * 100,
    probability_top_3 = mean(bundle_rank <= 3) * 100,
    probability_beats_atms = mean(bundle_impact_score > atms_score) * 100,
    probability_more_efficient_than_atms =
      mean(impact_per_public_shilling > atms_efficiency) * 100,
    mean_impact_percent = mean(bundle_impact_percent),
    lower_95 = quantile(bundle_impact_percent, 0.025),
    upper_95 = quantile(bundle_impact_percent, 0.975),
    .groups = "drop"
  ) %>%
  arrange(mean_rank)

write_csv(
  mc_bundle_results,
  file.path(project_dir, "outputs/bundle_analysis/tables/monte_carlo_bundle_results.csv")
)

write_csv(
  mc_bundle_summary,
  file.path(project_dir, "outputs/bundle_analysis/tables/monte_carlo_bundle_summary.csv")
)


# ============================================================
# 18. BUNDLE FIGURES
# ============================================================

bundle_rank_plot <- bundle_results %>%
  ggplot(aes(
    x = reorder(bundle_name, bundle_impact_percent),
    y = bundle_impact_percent
  )) +
  geom_col() +
  coord_flip() +
  facet_wrap(~scenario, scales = "free_y") +
  labs(
    title = "NDPIV 4-Programme Bundle Performance by Scenario",
    subtitle = "ATMS compared with alternative transformation bundles",
    x = NULL,
    y = "Bundle Transformation Impact (%)"
  ) +
  theme_minimal(base_size = 11)

ggsave(
  file.path(project_dir, "outputs/bundle_analysis/figures/bundle_ranking_by_scenario.png"),
  bundle_rank_plot,
  width = 14,
  height = 10,
  dpi = 300
)


bundle_vs_atms_plot <- bundle_vs_atms %>%
  filter(bundle_name != "ATMS Baseline") %>%
  ggplot(aes(
    x = reorder(bundle_name, impact_percent_difference),
    y = impact_percent_difference
  )) +
  geom_col() +
  coord_flip() +
  facet_wrap(~scenario) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Alternative 4-Programme Bundles Compared with ATMS",
    subtitle = "Positive values indicate stronger model performance than ATMS",
    x = NULL,
    y = "Impact Difference from ATMS (%)"
  ) +
  theme_minimal(base_size = 11)

ggsave(
  file.path(project_dir, "outputs/bundle_analysis/figures/bundle_vs_atms_difference.png"),
  bundle_vs_atms_plot,
  width = 14,
  height = 10,
  dpi = 300
)


bundle_frontier_plot <- bundle_results %>%
  filter(scenario == "Balanced Transformation Scenario") %>%
  ggplot(aes(
    x = public_cost_shs_bn,
    y = bundle_impact_percent,
    label = bundle_name
  )) +
  geom_point(aes(size = impact_per_public_shilling)) +
  ggrepel::geom_text_repel(size = 3, max.overlaps = 20) +
  scale_x_continuous(labels = comma) +
  labs(
    title = "Bundle Investment Frontier",
    subtitle = "Balanced Transformation Scenario",
    x = "Public Cost, Shs Billion",
    y = "Bundle Transformation Impact (%)",
    size = "Impact per Public Shilling"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(project_dir, "outputs/bundle_analysis/figures/bundle_investment_frontier.png"),
  bundle_frontier_plot,
  width = 12,
  height = 8,
  dpi = 300
)


mc_bundle_plot <- mc_bundle_summary %>%
  ggplot(aes(
    x = reorder(bundle_name, probability_beats_atms),
    y = probability_beats_atms
  )) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Probability that Each Bundle Beats ATMS",
    subtitle = "Monte Carlo simulation under Balanced Transformation Scenario",
    x = NULL,
    y = "Probability of Beating ATMS (%)"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(project_dir, "outputs/bundle_analysis/figures/monte_carlo_probability_beats_atms.png"),
  mc_bundle_plot,
  width = 12,
  height = 8,
  dpi = 300
)


write_xlsx(
  list(
    bundle_results_by_scenario = bundle_results,
    bundle_vs_atms = bundle_vs_atms,
    bundle_robustness = bundle_robustness,
    bundle_atms_summary = bundle_atms_summary,
    monte_carlo_bundle_summary = mc_bundle_summary
  ),
  file.path(project_dir, "outputs/bundle_analysis/tables/NDPIV_bundle_analysis_outputs.xlsx")
)


# ============================================================
# 19. MARGINAL INVESTMENT ANALYSIS
# ============================================================

# MODEL NOTE:
# This analysis asks:
# If ATMS is already selected, which additional programme gives the
# highest marginal transformation gain?

base_results <- scenario_results %>%
  filter(scenario == "Balanced Transformation Scenario")

atms_programmes <- bundle_definitions %>%
  filter(bundle_name == "ATMS Baseline") %>%
  pull(programme)

atms_base <- base_results %>%
  filter(programme %in% atms_programmes) %>%
  summarise(
    base_impact_score = sum(impact_score, na.rm = TRUE),
    base_impact_percent = sum(impact_percent, na.rm = TRUE),
    base_public_cost = sum(public_cost_shs_bn, na.rm = TRUE),
    base_total_cost = sum(cost_shs_bn, na.rm = TRUE),
    .groups = "drop"
  )

candidate_programmes <- base_results %>%
  filter(!programme %in% atms_programmes)

marginal_analysis <- candidate_programmes %>%
  mutate(
    base_impact_score = atms_base$base_impact_score[1],
    base_impact_percent = atms_base$base_impact_percent[1],
    base_public_cost = atms_base$base_public_cost[1],
    base_total_cost = atms_base$base_total_cost[1],
    
    new_bundle = paste0("ATMS + ", programme),
    new_impact_score = base_impact_score + impact_score,
    new_impact_percent = base_impact_percent + impact_percent,
    new_public_cost = base_public_cost + public_cost_shs_bn,
    new_total_cost = base_total_cost + cost_shs_bn,
    
    marginal_impact_score = impact_score,
    marginal_impact_percent = impact_percent,
    marginal_public_cost = public_cost_shs_bn,
    marginal_total_cost = cost_shs_bn,
    
    marginal_impact_per_public_shilling =
      marginal_impact_score / marginal_public_cost,
    
    net_gain_per_extra_public_shilling =
      marginal_impact_score / marginal_public_cost,
    
    public_cost_increase_percent =
      marginal_public_cost / base_public_cost * 100,
    
    impact_increase_percent =
      marginal_impact_score / base_impact_score * 100
  ) %>%
  arrange(desc(marginal_impact_score))

write_csv(
  marginal_analysis,
  file.path(project_dir, "outputs/three_additions/tables/marginal_investment_analysis.csv")
)


# ============================================================
# 20. SYNERGY MULTIPLIER MODELLING
# ============================================================

# ASSUMPTION NOTE:
# Synergy multipliers represent additional transformation benefits
# when mutually reinforcing programmes are implemented together.
#
# Example:
# Energy + Manufacturing gets a high multiplier because reliable
# power strengthens industrial output and competitiveness.
#
# The total synergy multiplier is capped at 0.75 to avoid unrealistic
# compounding.

synergy_pairs <- tribble(
  ~programme_1, ~programme_2, ~synergy_multiplier,
  "Sustainable Energy Development", "Manufacturing", 0.25,
  "Sustainable Energy Development", "Integrated Transport Infrastructure and Services", 0.18,
  "Sustainable Energy Development", "Agro-Industrialisation", 0.20,
  "Sustainable Energy Development", "Private Sector Development", 0.20,
  "Sustainable Energy Development", "Digital Transformation", 0.15,
  "Sustainable Energy Development", "Human Capital Development", 0.16,
  "Manufacturing", "Integrated Transport Infrastructure and Services", 0.18,
  "Manufacturing", "Private Sector Development", 0.16,
  "Agro-Industrialisation", "Integrated Transport Infrastructure and Services", 0.20,
  "Agro-Industrialisation", "Climate Change, Natural Resource, Environment and Water Management", 0.12,
  "Human Capital Development", "Digital Transformation", 0.18,
  "Human Capital Development", "Innovation, Technology Development and Transfer", 0.20,
  "Digital Transformation", "Private Sector Development", 0.18,
  "Tourism Development", "Integrated Transport Infrastructure and Services", 0.15,
  "Tourism Development", "Private Sector Development", 0.12,
  "Sustainable Petroleum and Minerals Development", "Manufacturing", 0.15,
  "Governance and Security", "Private Sector Development", 0.10,
  "Public Sector Transformation", "Development Plan Implementation", 0.12
)

unique_bundles <- unique(bundle_definitions$bundle_name)

synergy_results_list <- list()

for (b in unique_bundles) {
  
  bundle_programmes <- bundle_definitions %>%
    filter(bundle_name == b) %>%
    pull(programme)
  
  base_bundle <- base_results %>%
    filter(programme %in% bundle_programmes) %>%
    summarise(
      base_impact_score = sum(impact_score, na.rm = TRUE),
      base_impact_percent = sum(impact_percent, na.rm = TRUE),
      public_cost_shs_bn = sum(public_cost_shs_bn, na.rm = TRUE),
      total_cost_shs_bn = sum(cost_shs_bn, na.rm = TRUE),
      .groups = "drop"
    )
  
  pair_matches <- synergy_pairs %>%
    filter(
      programme_1 %in% bundle_programmes,
      programme_2 %in% bundle_programmes
    )
  
  raw_synergy <- sum(pair_matches$synergy_multiplier, na.rm = TRUE)
  capped_synergy <- min(raw_synergy, 0.75)
  
  synergy_results_list[[b]] <- base_bundle %>%
    mutate(
      bundle_name = b,
      raw_synergy_multiplier = raw_synergy,
      capped_synergy_multiplier = capped_synergy,
      synergy_adjusted_score =
        base_impact_score * (1 + capped_synergy_multiplier),
      synergy_gain =
        synergy_adjusted_score - base_impact_score,
      synergy_adjusted_efficiency =
        synergy_adjusted_score / public_cost_shs_bn
    )
}

synergy_results <- bind_rows(synergy_results_list) %>%
  arrange(desc(synergy_adjusted_score)) %>%
  mutate(
    synergy_rank = dense_rank(desc(synergy_adjusted_score))
  )

write_csv(
  synergy_results,
  file.path(project_dir, "outputs/three_additions/tables/synergy_multiplier_results.csv")
)

write_csv(
  synergy_pairs,
  file.path(project_dir, "outputs/three_additions/tables/synergy_pair_assumptions.csv")
)

# ============================================================
# 21. DYNAMIC GDP PATHWAY SIMULATION
# Incremental Growth Scenario and Tenfold Strategy Scenario
# ============================================================

# IMPORTANT GDP INTERPRETATION NOTE:
# These GDP pathways are national illustrative scenarios.
# The selected bundle is interpreted as the LEAD transformation accelerator.
# It does NOT mean that the whole country's GDP comes only from that bundle.
#
# Scenario 1: Incremental Growth Scenario
# ------------------------------------------------------------
# This represents moderate structural transformation.
# It assumes Uganda continues growing from the 2025 GDP base,
# with some additional growth depending on the strength of the
# selected lead bundle.
#
# This scenario is deliberately kept below the Tenfold pathway.
# It should show realistic/moderate growth, not the full tenfold ambition.
#
# Scenario 2: Tenfold Strategy Scenario
# ------------------------------------------------------------
# This represents Uganda's long-term tenfold growth ambition.
# It calibrates the annual growth rate required to move from
# USD 55 billion in 2025 to approximately USD 550 billion in 2040.
#
# Tenfold growth requires approximately 16.6% annual compound growth.
# This is much more ambitious than the incremental scenario.

initial_gdp_usd_bn <- 55
tenfold_target_gdp_usd_bn <- initial_gdp_usd_bn * 10

incremental_start_year <- 2025
incremental_end_year <- 2040

tenfold_start_year <- 2025
tenfold_end_year <- 2040

incremental_years <- incremental_start_year:incremental_end_year
tenfold_years <- tenfold_start_year:tenfold_end_year

# ------------------------------------------------------------
# INCREMENTAL GROWTH ASSUMPTIONS
# ------------------------------------------------------------
# These values are intentionally moderate.
# They avoid making the incremental scenario look like the tenfold scenario.
#
# baseline_growth_rate = assumed ordinary national GDP growth
# max_incremental_growth_premium = maximum extra growth from strongest bundle
#
# Therefore:
# weaker bundles grow around 5%
# stronger bundles grow up to about 6.5%
#
# This produces a 2040 GDP range that is clearly below the tenfold target.

baseline_growth_rate <- 0.05
max_incremental_growth_premium <- 0.015

# ------------------------------------------------------------
# TENFOLD GROWTH ASSUMPTION
# ------------------------------------------------------------
# Required compound annual growth rate:
# GDP_2040 = GDP_2025 * (1 + r)^15
# 550 = 55 * (1 + r)^15
# r = (550 / 55)^(1 / 15) - 1
#
# This gives approximately 16.6% per year.

tenfold_required_growth_rate <-
  (tenfold_target_gdp_usd_bn / initial_gdp_usd_bn) ^
  (1 / (tenfold_end_year - tenfold_start_year)) - 1

# ------------------------------------------------------------
# BUNDLE DIFFERENTIATION AROUND TENFOLD PATH
# ------------------------------------------------------------
# The tenfold pathway is a national ambition.
# Bundle scores are used only to show which bundle is more aligned
# with achieving or exceeding the required tenfold trajectory.
#
# The adjustment is kept small because the tenfold pathway itself
# is already extremely ambitious.

max_tenfold_bundle_premium <- 0.010
tenfold_adjustment_discount <- 0.005


# ============================================================
# 21A. NORMALISE SYNERGY SCORES
# ============================================================

min_score <- min(synergy_results$synergy_adjusted_score, na.rm = TRUE)
max_score <- max(synergy_results$synergy_adjusted_score, na.rm = TRUE)

if (max_score == min_score) {
  synergy_results <- synergy_results %>%
    mutate(normalized_synergy_score = 0.5)
} else {
  synergy_results <- synergy_results %>%
    mutate(
      normalized_synergy_score =
        (synergy_adjusted_score - min_score) / (max_score - min_score)
    )
}


# ============================================================
# 21B. CREATE GDP PATHWAY INPUTS
# ============================================================

gdp_pathway_inputs <- synergy_results %>%
  mutate(
    incremental_growth_premium =
      normalized_synergy_score * max_incremental_growth_premium,
    
    incremental_total_growth_rate =
      baseline_growth_rate + incremental_growth_premium,
    
    tenfold_bundle_adjustment =
      (normalized_synergy_score * max_tenfold_bundle_premium) -
      tenfold_adjustment_discount,
    
    tenfold_total_growth_rate =
      tenfold_required_growth_rate + tenfold_bundle_adjustment
  )


# ============================================================
# 21C. INCREMENTAL GDP PATHWAYS
# ============================================================

incremental_gdp_list <- list()

for (b in gdp_pathway_inputs$bundle_name) {
  
  row_b <- gdp_pathway_inputs %>%
    filter(bundle_name == b)
  
  tmp <- data.frame(
    scenario_type = "Incremental Growth Scenario",
    bundle_name = b,
    year = incremental_years,
    total_growth_rate = row_b$incremental_total_growth_rate[1],
    annual_growth_premium = row_b$incremental_growth_premium[1],
    synergy_adjusted_score = row_b$synergy_adjusted_score[1],
    public_cost_shs_bn = row_b$public_cost_shs_bn[1]
  )
  
  tmp <- tmp %>%
    mutate(
      year_index = year - incremental_start_year,
      gdp_usd_bn =
        initial_gdp_usd_bn * (1 + total_growth_rate) ^ year_index,
      baseline_gdp_usd_bn =
        initial_gdp_usd_bn * (1 + baseline_growth_rate) ^ year_index,
      gdp_gain_over_baseline =
        gdp_usd_bn - baseline_gdp_usd_bn
    )
  
  incremental_gdp_list[[b]] <- tmp
}

incremental_gdp_pathways <- bind_rows(incremental_gdp_list)

incremental_2040_summary <- incremental_gdp_pathways %>%
  filter(year == incremental_end_year) %>%
  arrange(desc(gdp_usd_bn)) %>%
  mutate(
    gdp_rank = dense_rank(desc(gdp_usd_bn)),
    additional_gdp = gdp_gain_over_baseline,
    gap_to_tenfold_target =
      gdp_usd_bn - tenfold_target_gdp_usd_bn
  )


# ============================================================
# 21D. TENFOLD GDP PATHWAYS
# ============================================================

tenfold_gdp_list <- list()

for (b in gdp_pathway_inputs$bundle_name) {
  
  row_b <- gdp_pathway_inputs %>%
    filter(bundle_name == b)
  
  tmp <- data.frame(
    scenario_type = "Tenfold Strategy Scenario",
    bundle_name = b,
    year = tenfold_years,
    total_growth_rate = row_b$tenfold_total_growth_rate[1],
    tenfold_required_growth_rate = tenfold_required_growth_rate,
    tenfold_bundle_adjustment = row_b$tenfold_bundle_adjustment[1],
    synergy_adjusted_score = row_b$synergy_adjusted_score[1],
    public_cost_shs_bn = row_b$public_cost_shs_bn[1]
  )
  
  tmp <- tmp %>%
    mutate(
      year_index = year - tenfold_start_year,
      gdp_usd_bn =
        initial_gdp_usd_bn * (1 + total_growth_rate) ^ year_index,
      tenfold_reference_gdp_usd_bn =
        initial_gdp_usd_bn *
        (1 + tenfold_required_growth_rate) ^ year_index,
      gdp_gap_vs_tenfold_reference =
        gdp_usd_bn - tenfold_reference_gdp_usd_bn
    )
  
  tenfold_gdp_list[[b]] <- tmp
}

tenfold_gdp_pathways <- bind_rows(tenfold_gdp_list)

tenfold_2040_summary <- tenfold_gdp_pathways %>%
  filter(year == tenfold_end_year) %>%
  arrange(desc(gdp_usd_bn)) %>%
  mutate(
    gdp_rank = dense_rank(desc(gdp_usd_bn)),
    tenfold_target_gdp_usd_bn = tenfold_target_gdp_usd_bn,
    gap_to_tenfold_target =
      gdp_usd_bn - tenfold_target_gdp_usd_bn,
    achieves_tenfold =
      gdp_usd_bn >= tenfold_target_gdp_usd_bn
  )


# ============================================================
# 21E. COMBINE AND EXPORT GDP PATHWAYS
# ============================================================

combined_gdp_pathways <- bind_rows(
  incremental_gdp_pathways,
  tenfold_gdp_pathways
)

write_csv(
  incremental_gdp_pathways,
  file.path(project_dir, "outputs/three_additions/tables/incremental_gdp_pathways.csv")
)

write_csv(
  incremental_2040_summary,
  file.path(project_dir, "outputs/three_additions/tables/incremental_2040_summary.csv")
)

write_csv(
  tenfold_gdp_pathways,
  file.path(project_dir, "outputs/three_additions/tables/tenfold_gdp_pathways.csv")
)

write_csv(
  tenfold_2040_summary,
  file.path(project_dir, "outputs/three_additions/tables/tenfold_2040_summary.csv")
)

write_csv(
  combined_gdp_pathways,
  file.path(project_dir, "outputs/three_additions/tables/combined_gdp_pathways.csv")
)

write_xlsx(
  list(
    incremental_gdp_pathways = incremental_gdp_pathways,
    incremental_2040_summary = incremental_2040_summary,
    tenfold_gdp_pathways = tenfold_gdp_pathways,
    tenfold_2040_summary = tenfold_2040_summary,
    combined_gdp_pathways = combined_gdp_pathways
  ),
  file.path(
    project_dir,
    "outputs/three_additions/tables/NDPIV_GDP_pathways_incremental_and_tenfold.xlsx"
  )
)


# ============================================================
# 22. GDP FIGURES FOR BOTH SCENARIOS
# Coloured and labelled line plots
# ============================================================

# PLOT NOTE:
# Each line represents a national GDP pathway under a given lead bundle.
# The bundle is the lead accelerator, not the sole source of GDP.

# -----------------------------
# A. Incremental GDP Pathway Plot
# -----------------------------

incremental_label_data <- incremental_gdp_pathways %>%
  group_by(bundle_name) %>%
  filter(year == max(year)) %>%
  ungroup()

p_incremental_path <- incremental_gdp_pathways %>%
  ggplot(aes(
    x = year,
    y = gdp_usd_bn,
    colour = bundle_name,
    group = bundle_name
  )) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  ggrepel::geom_text_repel(
    data = incremental_label_data,
    aes(label = bundle_name),
    size = 3.2,
    nudge_x = 0.6,
    direction = "y",
    hjust = 0,
    segment.size = 0.3,
    show.legend = FALSE,
    max.overlaps = Inf
  ) +
  scale_x_continuous(
    breaks = seq(
      min(incremental_gdp_pathways$year),
      max(incremental_gdp_pathways$year),
      by = 2
    )
  ) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Incremental GDP Pathways by NDPIV 4-Programme Bundle",
    subtitle = "Moderate growth scenario: baseline 5% growth plus limited bundle premium",
    x = "Year",
    y = "GDP, USD Billion",
    colour = "Lead Bundle"
  ) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    plot.margin = margin(10, 150, 10, 10),
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path(
    project_dir,
    "outputs/three_additions/figures/incremental_gdp_pathways_labelled.png"
  ),
  p_incremental_path,
  width = 15,
  height = 9,
  dpi = 300
)


# -----------------------------
# B. Incremental GDP 2040 Bar Plot
# -----------------------------

p_incremental_2040 <- incremental_2040_summary %>%
  ggplot(aes(
    x = reorder(bundle_name, gdp_usd_bn),
    y = gdp_usd_bn,
    fill = bundle_name
  )) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = round(gdp_usd_bn, 1)),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Projected GDP by Bundle in 2040",
    subtitle = "Incremental Growth Scenario",
    x = NULL,
    y = "GDP in 2040, USD Billion"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.margin = margin(10, 70, 10, 10),
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path(
    project_dir,
    "outputs/three_additions/figures/incremental_projected_gdp_2040_by_bundle_labelled.png"
  ),
  p_incremental_2040,
  width = 12,
  height = 8,
  dpi = 300
)


# -----------------------------
# C. Tenfold GDP Pathway Plot
# -----------------------------

tenfold_label_data <- tenfold_gdp_pathways %>%
  group_by(bundle_name) %>%
  filter(year == max(year)) %>%
  ungroup()

p_tenfold_path <- tenfold_gdp_pathways %>%
  ggplot(aes(
    x = year,
    y = gdp_usd_bn,
    colour = bundle_name,
    group = bundle_name
  )) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_hline(
    yintercept = tenfold_target_gdp_usd_bn,
    linetype = "dashed",
    linewidth = 0.9
  ) +
  annotate(
    "text",
    x = max(tenfold_gdp_pathways$year) - 2,
    y = tenfold_target_gdp_usd_bn,
    label = paste0(
      "Tenfold target: USD ",
      round(tenfold_target_gdp_usd_bn, 0),
      " bn"
    ),
    vjust = -0.8,
    size = 3.5
  ) +
  ggrepel::geom_text_repel(
    data = tenfold_label_data,
    aes(label = bundle_name),
    size = 3.2,
    nudge_x = 0.8,
    direction = "y",
    hjust = 0,
    segment.size = 0.3,
    show.legend = FALSE,
    max.overlaps = Inf
  ) +
  scale_x_continuous(
    breaks = seq(
      min(tenfold_gdp_pathways$year),
      max(tenfold_gdp_pathways$year),
      by = 2
    )
  ) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Tenfold Strategy GDP Pathways by NDPIV 4-Programme Bundle",
    subtitle = "High-growth pathway calibrated to move from USD 55 bn to about USD 550 bn by 2040",
    x = "Year",
    y = "GDP, USD Billion",
    colour = "Lead Bundle"
  ) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    plot.margin = margin(10, 150, 10, 10),
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path(
    project_dir,
    "outputs/three_additions/figures/tenfold_gdp_pathways_labelled.png"
  ),
  p_tenfold_path,
  width = 15,
  height = 9,
  dpi = 300
)


# -----------------------------
# D. Tenfold GDP 2040 Bar Plot
# -----------------------------

p_tenfold_2040 <- tenfold_2040_summary %>%
  ggplot(aes(
    x = reorder(bundle_name, gdp_usd_bn),
    y = gdp_usd_bn,
    fill = bundle_name
  )) +
  geom_col(show.legend = FALSE) +
  geom_hline(
    yintercept = tenfold_target_gdp_usd_bn,
    linetype = "dashed",
    linewidth = 0.9
  ) +
  geom_text(
    aes(label = round(gdp_usd_bn, 1)),
    hjust = -0.1,
    size = 3.5
  ) +
  annotate(
    "text",
    x = 1,
    y = tenfold_target_gdp_usd_bn,
    label = paste0(
      "Tenfold target: USD ",
      round(tenfold_target_gdp_usd_bn, 0),
      " bn"
    ),
    vjust = -0.8,
    hjust = 0,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Projected GDP by Bundle in 2040",
    subtitle = "Tenfold Strategy Scenario",
    x = NULL,
    y = "GDP in 2040, USD Billion"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.margin = margin(10, 90, 10, 10),
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path(
    project_dir,
    "outputs/three_additions/figures/tenfold_projected_gdp_2040_by_bundle_labelled.png"
  ),
  p_tenfold_2040,
  width = 12,
  height = 8,
  dpi = 300
)


# -----------------------------
# E. Combined Faceted GDP Pathway Plot
# -----------------------------

combined_gdp_label_data <- combined_gdp_pathways %>%
  group_by(scenario_type, bundle_name) %>%
  filter(year == max(year)) %>%
  ungroup()

p_combined_gdp_pathways <- combined_gdp_pathways %>%
  ggplot(aes(
    x = year,
    y = gdp_usd_bn,
    colour = bundle_name,
    group = bundle_name
  )) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  ggrepel::geom_text_repel(
    data = combined_gdp_label_data,
    aes(label = bundle_name),
    size = 3,
    nudge_x = 0.8,
    direction = "y",
    hjust = 0,
    segment.size = 0.3,
    show.legend = FALSE,
    max.overlaps = Inf
  ) +
  facet_wrap(~scenario_type, scales = "free_y") +
  scale_x_continuous(
    breaks = seq(2025, 2040, by = 5)
  ) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "GDP Pathways under Incremental and Tenfold Strategy Scenarios",
    subtitle = "Incremental scenario remains moderate; Tenfold scenario is calibrated to the USD 550 bn ambition",
    x = "Year",
    y = "GDP, USD Billion",
    colour = "Lead Bundle"
  ) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.margin = margin(10, 150, 10, 10),
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path(
    project_dir,
    "outputs/three_additions/figures/combined_incremental_tenfold_gdp_pathways_labelled.png"
  ),
  p_combined_gdp_pathways,
  width = 16,
  height = 9,
  dpi = 300
)


# ============================================================
# 23. GDP PATHWAY CONSOLE SUMMARY
# ============================================================

cat("\n====================================================\n")
cat("GDP PATHWAY MODELLING COMPLETE\n")
cat("====================================================\n\n")

cat("Incremental Growth Scenario:\n")
cat("Initial GDP, 2025: USD", initial_gdp_usd_bn, "billion\n")
cat("Baseline growth rate:", round(baseline_growth_rate * 100, 2), "%\n")
cat("Maximum bundle growth premium:",
    round(max_incremental_growth_premium * 100, 2), "%\n\n")

cat("Top bundles under Incremental Growth Scenario, 2040:\n")
print(
  incremental_2040_summary %>%
    select(
      gdp_rank,
      bundle_name,
      total_growth_rate,
      gdp_usd_bn,
      additional_gdp,
      gap_to_tenfold_target
    )
)

cat("\nTenfold Strategy Scenario:\n")
cat("Initial GDP, 2025: USD", initial_gdp_usd_bn, "billion\n")
cat("Tenfold target GDP, 2040: USD",
    tenfold_target_gdp_usd_bn, "billion\n")
cat("Required annual growth rate:",
    round(tenfold_required_growth_rate * 100, 2), "%\n\n")

cat("Top bundles under Tenfold Strategy Scenario, 2040:\n")
print(
  tenfold_2040_summary %>%
    select(
      gdp_rank,
      bundle_name,
      total_growth_rate,
      gdp_usd_bn,
      gap_to_tenfold_target,
      achieves_tenfold
    )
)

cat("\nGDP pathway outputs saved in:\n")
cat(file.path(project_dir, "outputs/three_additions"), "\n")










# ============================================================
# 24. FINAL POLICY DECISION DASHBOARD ADD-ON
# Sensitivity, affordability, leverage, risk, feasibility gap,
# downside scenario, quick-win classification, and narrative output
# ============================================================

# NOTE:
# Run this section AFTER:
# - scenario_results
# - bundle_results
# - bundle_vs_atms
# - synergy_results
# - incremental_2040_summary
# - tenfold_2040_summary
# - gdp_pathway_inputs
# have already been created.

dashboard_dir <- file.path(project_dir, "outputs/policy_dashboard")
dir.create(file.path(dashboard_dir, "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(dashboard_dir, "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(dashboard_dir, "narrative"), recursive = TRUE, showWarnings = FALSE)


# ============================================================
# 24A. HELPER FUNCTION
# ============================================================

safe_normalize01 <- function(x) {
  if (all(is.na(x))) return(rep(0.5, length(x)))
  if (max(x, na.rm = TRUE) == min(x, na.rm = TRUE)) return(rep(0.5, length(x)))
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}


# ============================================================
# 24B. BUNDLE-LEVEL POLICY INDICATORS
# ============================================================

# INTERPRETATION NOTE:
# This table converts the model into a practical policy dashboard.
# It shows not only impact, but also affordability, private leverage,
# implementation feasibility, risk, and alignment with tenfold growth.

bundle_policy_indicators <- bundle_definitions %>%
  left_join(ndp_programmes, by = "programme") %>%
  group_by(bundle_name) %>%
  summarise(
    total_cost_shs_bn = sum(cost_shs_bn, na.rm = TRUE),
    public_cost_shs_bn = sum(public_cost_shs_bn, na.rm = TRUE),
    private_cost_shs_bn = sum(private_cost_shs_bn, na.rm = TRUE),
    private_leverage_ratio = private_cost_shs_bn / public_cost_shs_bn,
    private_share_percent = private_cost_shs_bn / total_cost_shs_bn * 100,
    
    average_gdp_score = mean(gdp_score, na.rm = TRUE),
    average_jobs_score = mean(jobs_score, na.rm = TRUE),
    average_poverty_score = mean(poverty_score, na.rm = TRUE),
    average_industrial_score = mean(industrial_score, na.rm = TRUE),
    average_climate_score = mean(climate_score, na.rm = TRUE),
    average_fiscal_score = mean(fiscal_score, na.rm = TRUE),
    average_private_crowd_in = mean(private_crowd_in, na.rm = TRUE),
    average_implementation_score = mean(implementation_score, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    synergy_results %>%
      select(
        bundle_name,
        base_impact_score,
        capped_synergy_multiplier,
        synergy_adjusted_score,
        synergy_gain,
        synergy_adjusted_efficiency,
        synergy_rank
      ),
    by = "bundle_name"
  ) %>%
  left_join(
    incremental_2040_summary %>%
      select(
        bundle_name,
        incremental_growth_rate = total_growth_rate,
        incremental_gdp_2040 = gdp_usd_bn,
        incremental_gap_to_tenfold = gap_to_tenfold_target
      ),
    by = "bundle_name"
  ) %>%
  left_join(
    tenfold_2040_summary %>%
      select(
        bundle_name,
        tenfold_growth_rate = total_growth_rate,
        tenfold_gdp_2040 = gdp_usd_bn,
        tenfold_gap_to_target = gap_to_tenfold_target,
        achieves_tenfold
      ),
    by = "bundle_name"
  )


# ============================================================
# 24C. FISCAL AFFORDABILITY BANDS
# ============================================================

# INTERPRETATION NOTE:
# Fiscal affordability is based on relative public cost.
# This does not mean expensive bundles are bad.
# It simply flags the fiscal pressure associated with each bundle.

bundle_policy_indicators <- bundle_policy_indicators %>%
  mutate(
    fiscal_affordability_band = case_when(
      public_cost_shs_bn <= quantile(public_cost_shs_bn, 0.33, na.rm = TRUE) ~ "Low fiscal pressure",
      public_cost_shs_bn <= quantile(public_cost_shs_bn, 0.66, na.rm = TRUE) ~ "Medium fiscal pressure",
      TRUE ~ "High fiscal pressure"
    )
  )


# ============================================================
# 24D. QUICK WIN VS STRUCTURAL TRANSFORMATION CLASSIFICATION
# ============================================================

# MODEL LOGIC:
# Quick wins have relatively strong implementation feasibility and
# lower fiscal pressure.
#
# Structural transformation bundles have strong GDP, industrial,
# synergy or tenfold alignment, but may require deeper reforms,
# longer implementation periods, or higher financing.

bundle_policy_indicators <- bundle_policy_indicators %>%
  mutate(
    quick_win_score =
      0.45 * safe_normalize01(average_implementation_score) +
      0.25 * safe_normalize01(average_fiscal_score) +
      0.20 * safe_normalize01(private_leverage_ratio) +
      0.10 * (1 - safe_normalize01(public_cost_shs_bn)),
    
    structural_transformation_score =
      0.30 * safe_normalize01(average_gdp_score) +
      0.25 * safe_normalize01(average_industrial_score) +
      0.25 * safe_normalize01(synergy_adjusted_score) +
      0.20 * safe_normalize01(tenfold_gdp_2040),
    
    policy_classification = case_when(
      quick_win_score >= 0.65 & structural_transformation_score >= 0.65 ~
        "Quick win and structural accelerator",
      quick_win_score >= structural_transformation_score ~
        "Quick win / implementation-friendly",
      TRUE ~
        "Structural transformation / long-horizon"
    )
  )


# ============================================================
# 24E. IMPLEMENTATION CAPACITY PENALTY
# ============================================================

# MODEL LOGIC:
# A bundle with weak implementation readiness should not receive
# the same final score as a bundle that is easier to deliver.
#
# This penalty reduces the adjusted score when average implementation
# feasibility is low.

bundle_policy_indicators <- bundle_policy_indicators %>%
  mutate(
    implementation_capacity_factor =
      case_when(
        average_implementation_score >= 7.5 ~ 1.00,
        average_implementation_score >= 6.5 ~ 0.90,
        average_implementation_score >= 5.5 ~ 0.80,
        TRUE ~ 0.70
      ),
    
    implementation_adjusted_score =
      synergy_adjusted_score * implementation_capacity_factor
  )


# ============================================================
# 24F. TENFOLD FEASIBILITY GAP
# ============================================================

# INTERPRETATION NOTE:
# This shows how much additional annual growth would be needed
# for each bundle to meet the tenfold target exactly by 2040.

bundle_policy_indicators <- bundle_policy_indicators %>%
  mutate(
    required_growth_to_tenfold =
      tenfold_required_growth_rate,
    
    extra_growth_needed_under_incremental =
      required_growth_to_tenfold - incremental_growth_rate,
    
    tenfold_feasibility_status = case_when(
      incremental_gdp_2040 >= tenfold_target_gdp_usd_bn ~
        "Meets tenfold under incremental path",
      extra_growth_needed_under_incremental <= 0.05 ~
        "Moderate additional acceleration needed",
      extra_growth_needed_under_incremental <= 0.10 ~
        "Major acceleration needed",
      TRUE ~
        "Transformational leap required"
    )
  )


# ============================================================
# 24G. DOWNSIDE-RISK SCENARIO
# ============================================================

# DOWNSIDE ASSUMPTION:
# This scenario tests what happens if:
# - implementation is weaker,
# - private-sector crowd-in is lower,
# - fiscal stress is higher,
# - synergy effects are only partly realised.

downside_risk_results <- bundle_policy_indicators %>%
  mutate(
    downside_implementation_factor =
      implementation_capacity_factor - 0.10,
    
    downside_private_leverage_factor =
      case_when(
        private_leverage_ratio >= 1.0 ~ 0.90,
        private_leverage_ratio >= 0.5 ~ 0.85,
        TRUE ~ 0.80
      ),
    
    downside_synergy_factor = 0.70,
    
    downside_adjusted_score =
      base_impact_score +
      (synergy_gain * downside_synergy_factor),
    
    downside_adjusted_score =
      downside_adjusted_score *
      downside_implementation_factor *
      downside_private_leverage_factor,
    
    downside_loss_percent =
      (implementation_adjusted_score - downside_adjusted_score) /
      implementation_adjusted_score * 100,
    
    downside_resilience_band = case_when(
      downside_loss_percent <= 10 ~ "High resilience",
      downside_loss_percent <= 20 ~ "Moderate resilience",
      TRUE ~ "High downside risk"
    )
  ) %>%
  arrange(desc(downside_adjusted_score))


# ============================================================
# 24H. WEIGHT SENSITIVITY TESTING
# ============================================================

# MODEL LOGIC:
# This tests whether rankings are stable when final decision weights
# are varied across impact, affordability, private leverage,
# implementation and tenfold alignment.

set.seed(123)

n_weight_sim <- 5000

weight_sensitivity_results <- map_dfr(1:n_weight_sim, function(i) {
  
  raw_weights <- runif(5)
  final_weights <- raw_weights / sum(raw_weights)
  
  names(final_weights) <- c(
    "impact",
    "affordability",
    "private_leverage",
    "implementation",
    "tenfold_alignment"
  )
  
  tmp <- bundle_policy_indicators %>%
    mutate(
      sensitivity_score =
        final_weights["impact"] *
        safe_normalize01(implementation_adjusted_score) +
        
        final_weights["affordability"] *
        (1 - safe_normalize01(public_cost_shs_bn)) +
        
        final_weights["private_leverage"] *
        safe_normalize01(private_leverage_ratio) +
        
        final_weights["implementation"] *
        safe_normalize01(average_implementation_score) +
        
        final_weights["tenfold_alignment"] *
        safe_normalize01(tenfold_gdp_2040),
      
      sensitivity_rank = dense_rank(desc(sensitivity_score)),
      simulation = i
    ) %>%
    select(
      simulation,
      bundle_name,
      sensitivity_score,
      sensitivity_rank
    )
  
  tmp
})

weight_sensitivity_summary <- weight_sensitivity_results %>%
  group_by(bundle_name) %>%
  summarise(
    mean_rank = mean(sensitivity_rank),
    median_rank = median(sensitivity_rank),
    best_rank = min(sensitivity_rank),
    worst_rank = max(sensitivity_rank),
    probability_rank_1 = mean(sensitivity_rank == 1) * 100,
    probability_top_3 = mean(sensitivity_rank <= 3) * 100,
    probability_top_5 = mean(sensitivity_rank <= 5) * 100,
    .groups = "drop"
  ) %>%
  arrange(mean_rank)


# ============================================================
# 24I. FINAL POLICY DECISION SCORE
# ============================================================

# FINAL SCORE NOTE:
# This combines the most important policy dimensions:
# - transformation impact
# - affordability
# - private-sector leverage
# - implementation feasibility
# - tenfold alignment
# - downside resilience

final_policy_dashboard <- bundle_policy_indicators %>%
  left_join(
    downside_risk_results %>%
      select(
        bundle_name,
        downside_adjusted_score,
        downside_loss_percent,
        downside_resilience_band
      ),
    by = "bundle_name"
  ) %>%
  left_join(
    weight_sensitivity_summary %>%
      select(
        bundle_name,
        sensitivity_mean_rank = mean_rank,
        sensitivity_probability_top_3 = probability_top_3,
        sensitivity_probability_rank_1 = probability_rank_1
      ),
    by = "bundle_name"
  ) %>%
  mutate(
    affordability_score =
      1 - safe_normalize01(public_cost_shs_bn),
    
    private_leverage_score =
      safe_normalize01(private_leverage_ratio),
    
    implementation_score_normalized =
      safe_normalize01(average_implementation_score),
    
    tenfold_alignment_score =
      safe_normalize01(tenfold_gdp_2040),
    
    downside_resilience_score =
      1 - safe_normalize01(downside_loss_percent),
    
    final_policy_score =
      0.30 * safe_normalize01(implementation_adjusted_score) +
      0.15 * affordability_score +
      0.15 * private_leverage_score +
      0.15 * implementation_score_normalized +
      0.15 * tenfold_alignment_score +
      0.10 * downside_resilience_score,
    
    final_policy_rank =
      dense_rank(desc(final_policy_score))
  ) %>%
  arrange(final_policy_rank)


# ============================================================
# 24J. DASHBOARD TABLE FOR REPORTING
# ============================================================

policy_dashboard_report_table <- final_policy_dashboard %>%
  transmute(
    Rank = final_policy_rank,
    Bundle = bundle_name,
    `Final Policy Score` = round(final_policy_score, 3),
    `Synergy Rank` = synergy_rank,
    `Public Cost, Shs bn` = round(public_cost_shs_bn, 0),
    `Private Leverage Ratio` = round(private_leverage_ratio, 2),
    `Private Share, %` = round(private_share_percent, 1),
    `Implementation Score` = round(average_implementation_score, 1),
    `Fiscal Pressure` = fiscal_affordability_band,
    `Policy Classification` = policy_classification,
    `Downside Risk` = downside_resilience_band,
    `Incremental GDP 2040, USD bn` = round(incremental_gdp_2040, 1),
    `Tenfold GDP 2040, USD bn` = round(tenfold_gdp_2040, 1),
    `Extra Growth Needed vs Tenfold` =
      paste0(round(extra_growth_needed_under_incremental * 100, 1), "%"),
    `Tenfold Feasibility` = tenfold_feasibility_status,
    `Sensitivity Top-3 Probability, %` =
      round(sensitivity_probability_top_3, 1)
  )


# ============================================================
# 24K. EXPORT TABLES
# ============================================================

write_csv(
  bundle_policy_indicators,
  file.path(dashboard_dir, "tables/bundle_policy_indicators.csv")
)

write_csv(
  downside_risk_results,
  file.path(dashboard_dir, "tables/downside_risk_results.csv")
)

write_csv(
  weight_sensitivity_results,
  file.path(dashboard_dir, "tables/weight_sensitivity_results.csv")
)

write_csv(
  weight_sensitivity_summary,
  file.path(dashboard_dir, "tables/weight_sensitivity_summary.csv")
)

write_csv(
  final_policy_dashboard,
  file.path(dashboard_dir, "tables/final_policy_dashboard.csv")
)

write_csv(
  policy_dashboard_report_table,
  file.path(dashboard_dir, "tables/policy_dashboard_report_table.csv")
)

write_xlsx(
  list(
    policy_dashboard = policy_dashboard_report_table,
    full_indicators = bundle_policy_indicators,
    downside_risk = downside_risk_results,
    sensitivity_summary = weight_sensitivity_summary,
    final_scores = final_policy_dashboard
  ),
  file.path(dashboard_dir, "tables/NDPIV_policy_decision_dashboard.xlsx")
)


# ============================================================
# 24L. DASHBOARD FIGURES
# ============================================================

# Figure 1: Final policy score
p_final_policy_score <- final_policy_dashboard %>%
  ggplot(aes(
    x = reorder(bundle_name, final_policy_score),
    y = final_policy_score,
    fill = policy_classification
  )) +
  geom_col() +
  geom_text(
    aes(label = round(final_policy_score, 2)),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  labs(
    title = "Final Policy Decision Score by Bundle",
    subtitle = "Composite of impact, affordability, leverage, implementation, tenfold alignment and downside resilience",
    x = NULL,
    y = "Final Policy Score",
    fill = "Policy Classification"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.margin = margin(10, 80, 10, 10)
  )

ggsave(
  file.path(dashboard_dir, "figures/final_policy_score_by_bundle.png"),
  p_final_policy_score,
  width = 13,
  height = 8,
  dpi = 300
)


# Figure 2: Public cost versus final policy score
p_cost_vs_score <- final_policy_dashboard %>%
  ggplot(aes(
    x = public_cost_shs_bn,
    y = final_policy_score,
    label = bundle_name,
    colour = fiscal_affordability_band,
    size = private_leverage_ratio
  )) +
  geom_point(alpha = 0.9) +
  ggrepel::geom_text_repel(size = 3, max.overlaps = Inf) +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "Fiscal Cost versus Final Policy Score",
    subtitle = "Bubble size shows private leverage ratio",
    x = "Public Cost, Shs Billion",
    y = "Final Policy Score",
    colour = "Fiscal Pressure",
    size = "Private Leverage"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave(
  file.path(dashboard_dir, "figures/public_cost_vs_final_policy_score.png"),
  p_cost_vs_score,
  width = 13,
  height = 8,
  dpi = 300
)


# Figure 3: Private leverage
p_private_leverage <- final_policy_dashboard %>%
  ggplot(aes(
    x = reorder(bundle_name, private_leverage_ratio),
    y = private_leverage_ratio,
    fill = fiscal_affordability_band
  )) +
  geom_col() +
  geom_text(
    aes(label = round(private_leverage_ratio, 2)),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  labs(
    title = "Private Financing Mobilised per Public Shilling",
    x = NULL,
    y = "Private Leverage Ratio",
    fill = "Fiscal Pressure"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.margin = margin(10, 80, 10, 10)
  )

ggsave(
  file.path(dashboard_dir, "figures/private_leverage_ratio_by_bundle.png"),
  p_private_leverage,
  width = 13,
  height = 8,
  dpi = 300
)


# Figure 4: Sensitivity probability of Top-3 ranking
p_sensitivity_top3 <- weight_sensitivity_summary %>%
  ggplot(aes(
    x = reorder(bundle_name, probability_top_3),
    y = probability_top_3
  )) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(probability_top_3, 1), "%")),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  labs(
    title = "Probability of Ranking in Top 3 under Weight Sensitivity Testing",
    x = NULL,
    y = "Probability of Top-3 Rank (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.margin = margin(10, 80, 10, 10))

ggsave(
  file.path(dashboard_dir, "figures/sensitivity_probability_top3.png"),
  p_sensitivity_top3,
  width = 13,
  height = 8,
  dpi = 300
)


# Figure 5: Downside risk
p_downside_risk <- downside_risk_results %>%
  ggplot(aes(
    x = reorder(bundle_name, downside_loss_percent),
    y = downside_loss_percent,
    fill = downside_resilience_band
  )) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(downside_loss_percent, 1), "%")),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  labs(
    title = "Estimated Downside Loss by Bundle",
    subtitle = "Lower loss indicates greater resilience to implementation, fiscal and private-sector risk",
    x = NULL,
    y = "Downside Loss (%)",
    fill = "Resilience Band"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.margin = margin(10, 80, 10, 10)
  )

ggsave(
  file.path(dashboard_dir, "figures/downside_risk_by_bundle.png"),
  p_downside_risk,
  width = 13,
  height = 8,
  dpi = 300
)


# Figure 6: Tenfold feasibility gap
p_tenfold_gap <- final_policy_dashboard %>%
  ggplot(aes(
    x = reorder(bundle_name, extra_growth_needed_under_incremental),
    y = extra_growth_needed_under_incremental * 100,
    fill = tenfold_feasibility_status
  )) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(extra_growth_needed_under_incremental * 100, 1), "%")),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  labs(
    title = "Additional Annual Growth Needed to Reach Tenfold Target",
    subtitle = "Based on incremental growth path compared with required tenfold CAGR",
    x = NULL,
    y = "Additional Annual Growth Needed, percentage points",
    fill = "Feasibility Status"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.margin = margin(10, 90, 10, 10)
  )

ggsave(
  file.path(dashboard_dir, "figures/tenfold_feasibility_gap.png"),
  p_tenfold_gap,
  width = 13,
  height = 8,
  dpi = 300
)


# ============================================================
# 24M. AUTOMATIC WORD-READY NARRATIVE
# ============================================================

top_bundle <- final_policy_dashboard %>% slice(1)
second_bundle <- final_policy_dashboard %>% slice(2)
third_bundle <- final_policy_dashboard %>% slice(3)

narrative_text <- paste0(
  "NDP IV Programme Bundle Policy Decision Dashboard\n",
  "=================================================\n\n",
  
  "Purpose\n",
  "-------\n",
  "This dashboard summarises the comparative performance of alternative four-programme ",
  "NDP IV transformation bundles. The bundles are interpreted as lead transformation ",
  "accelerators, not as the exclusive source of national GDP.\n\n",
  
  "Key Finding\n",
  "-----------\n",
  "The highest-ranked bundle in the final policy dashboard is: ",
  top_bundle$bundle_name, ". It achieves a final policy score of ",
  round(top_bundle$final_policy_score, 3), ". This ranking combines transformation impact, ",
  "fiscal affordability, private-sector leverage, implementation feasibility, tenfold alignment, ",
  "and downside-risk resilience.\n\n",
  
  "The second-ranked bundle is: ", second_bundle$bundle_name,
  ", while the third-ranked bundle is: ", third_bundle$bundle_name, ".\n\n",
  
  "Fiscal Affordability\n",
  "--------------------\n",
  "The leading bundle has a public cost of Shs ",
  round(top_bundle$public_cost_shs_bn, 0), " billion and is classified as ",
  top_bundle$fiscal_affordability_band, ". Its private leverage ratio is ",
  round(top_bundle$private_leverage_ratio, 2),
  ", meaning that each public shilling mobilises approximately ",
  round(top_bundle$private_leverage_ratio, 2),
  " private shillings within the model assumptions.\n\n",
  
  "Implementation and Risk\n",
  "-----------------------\n",
  "The leading bundle has an average implementation score of ",
  round(top_bundle$average_implementation_score, 1),
  " and is classified as: ", top_bundle$policy_classification, ". Under the downside-risk test, it is classified as ",
  top_bundle$downside_resilience_band, ".\n\n",
  
  "Tenfold Growth Interpretation\n",
  "-----------------------------\n",
  "Under the incremental growth scenario, the leading bundle reaches an estimated GDP of USD ",
  round(top_bundle$incremental_gdp_2040, 1),
  " billion by 2040. Under the tenfold strategy scenario, it reaches USD ",
  round(top_bundle$tenfold_gdp_2040, 1),
  " billion by 2040. The additional annual growth required under the incremental path to reach ",
  "the tenfold ambition is approximately ",
  round(top_bundle$extra_growth_needed_under_incremental * 100, 1),
  " percentage points.\n\n",
  
  "Policy Interpretation\n",
  "---------------------\n",
  "The results should be interpreted as an ex-ante prioritisation tool. They do not prove causality ",
  "and should not be read as official GDP forecasts. The model is useful for comparing strategic ",
  "programme combinations under alternative assumptions, identifying robust lead bundles, and ",
  "highlighting trade-offs between impact, affordability, private-sector mobilisation and implementation risk.\n\n",
  
  "Recommended Next Step\n",
  "---------------------\n",
  "The recommended next step is to validate the scoring assumptions with sector experts, NPA, MoFPED, ",
  "MEMD departments, private-sector actors and development partners. The dashboard should also be ",
  "linked to real programme KPIs, budget execution data and macroeconomic assumptions as these become available.\n"
)

writeLines(
  narrative_text,
  file.path(dashboard_dir, "narrative/NDPIV_policy_dashboard_narrative.txt")
)


# ============================================================
# 24N. CONSOLE SUMMARY
# ============================================================

cat("\n====================================================\n")
cat("FINAL POLICY DECISION DASHBOARD COMPLETE\n")
cat("====================================================\n\n")

cat("Top-ranked bundles:\n")
print(
  policy_dashboard_report_table %>%
    select(
      Rank,
      Bundle,
      `Final Policy Score`,
      `Fiscal Pressure`,
      `Private Leverage Ratio`,
      `Implementation Score`,
      `Policy Classification`,
      `Downside Risk`,
      `Tenfold Feasibility`
    )
)

cat("\nDashboard outputs saved in:\n")
cat(dashboard_dir, "\n\n")

cat("Key dashboard files:\n")
cat("1. tables/NDPIV_policy_decision_dashboard.xlsx\n")
cat("2. tables/policy_dashboard_report_table.csv\n")
cat("3. figures/final_policy_score_by_bundle.png\n")
cat("4. figures/public_cost_vs_final_policy_score.png\n")
cat("5. figures/private_leverage_ratio_by_bundle.png\n")
cat("6. figures/sensitivity_probability_top3.png\n")
cat("7. figures/downside_risk_by_bundle.png\n")
cat("8. figures/tenfold_feasibility_gap.png\n")
cat("9. narrative/NDPIV_policy_dashboard_narrative.txt\n")

# ============================================================
# 25. REGIONAL BENEFITS, DEBT SUSTAINABILITY AND BUDGET SEQUENCING
# ============================================================

# This section adds:
# 1. Regional spatial distribution of benefits
# 2. Debt sustainability overlays
# 3. Dynamic sequencing: which bundle first, second, third

sequencing_dir <- file.path(project_dir, "outputs/regional_debt_sequencing")
dir.create(file.path(sequencing_dir, "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(sequencing_dir, "figures"), recursive = TRUE, showWarnings = FALSE)


# ============================================================
# 25A. REGIONAL SPATIAL DISTRIBUTION OF BENEFITS
# ============================================================

# NOTE:
# This is a first-pass regional allocation model.
# It does not yet use district-level GIS data.
# It allocates expected benefits across regions using assumed
# regional relevance weights by bundle.

regions <- tribble(
  ~region, ~population_share, ~poverty_priority, ~industrial_base, ~infrastructure_gap,
  "Central", 0.28, 0.55, 0.90, 0.45,
  "Eastern", 0.25, 0.75, 0.55, 0.70,
  "Northern", 0.20, 0.85, 0.35, 0.85,
  "Western", 0.22, 0.65, 0.60, 0.65,
  "Karamoja", 0.05, 0.95, 0.20, 0.95
)

regional_bundle_weights <- tribble(
  ~bundle_name, ~region, ~regional_relevance_weight,
  
  "ATMS Baseline", "Central", 0.20,
  "ATMS Baseline", "Eastern", 0.25,
  "ATMS Baseline", "Northern", 0.20,
  "ATMS Baseline", "Western", 0.25,
  "ATMS Baseline", "Karamoja", 0.10,
  
  "Energy-Industrialisation Bundle", "Central", 0.35,
  "Energy-Industrialisation Bundle", "Eastern", 0.20,
  "Energy-Industrialisation Bundle", "Northern", 0.15,
  "Energy-Industrialisation Bundle", "Western", 0.25,
  "Energy-Industrialisation Bundle", "Karamoja", 0.05,
  
  "Human Capital Productivity Bundle", "Central", 0.25,
  "Human Capital Productivity Bundle", "Eastern", 0.25,
  "Human Capital Productivity Bundle", "Northern", 0.25,
  "Human Capital Productivity Bundle", "Western", 0.20,
  "Human Capital Productivity Bundle", "Karamoja", 0.05,
  
  "Inclusive Growth Bundle", "Central", 0.15,
  "Inclusive Growth Bundle", "Eastern", 0.25,
  "Inclusive Growth Bundle", "Northern", 0.30,
  "Inclusive Growth Bundle", "Western", 0.20,
  "Inclusive Growth Bundle", "Karamoja", 0.10,
  
  "Green Growth Bundle", "Central", 0.15,
  "Green Growth Bundle", "Eastern", 0.25,
  "Green Growth Bundle", "Northern", 0.25,
  "Green Growth Bundle", "Western", 0.25,
  "Green Growth Bundle", "Karamoja", 0.10,
  
  "Export Competitiveness Bundle", "Central", 0.35,
  "Export Competitiveness Bundle", "Eastern", 0.20,
  "Export Competitiveness Bundle", "Northern", 0.10,
  "Export Competitiveness Bundle", "Western", 0.30,
  "Export Competitiveness Bundle", "Karamoja", 0.05,
  
  "Fiscal Efficiency Bundle", "Central", 0.35,
  "Fiscal Efficiency Bundle", "Eastern", 0.20,
  "Fiscal Efficiency Bundle", "Northern", 0.15,
  "Fiscal Efficiency Bundle", "Western", 0.25,
  "Fiscal Efficiency Bundle", "Karamoja", 0.05,
  
  "Institutional Delivery Bundle", "Central", 0.25,
  "Institutional Delivery Bundle", "Eastern", 0.20,
  "Institutional Delivery Bundle", "Northern", 0.25,
  "Institutional Delivery Bundle", "Western", 0.20,
  "Institutional Delivery Bundle", "Karamoja", 0.10
)

regional_benefits <- final_policy_dashboard %>%
  select(
    bundle_name,
    final_policy_score,
    implementation_adjusted_score,
    incremental_gdp_2040,
    tenfold_gdp_2040,
    public_cost_shs_bn,
    private_leverage_ratio
  ) %>%
  left_join(regional_bundle_weights, by = "bundle_name") %>%
  left_join(regions, by = "region") %>%
  group_by(bundle_name) %>%
  mutate(
    raw_regional_score =
      regional_relevance_weight *
      (
        0.30 * population_share +
          0.30 * poverty_priority +
          0.20 * infrastructure_gap +
          0.20 * industrial_base
      ),
    regional_share = raw_regional_score / sum(raw_regional_score, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    allocated_incremental_gdp_benefit_2040 =
      incremental_gdp_2040 * regional_share,
    allocated_tenfold_gdp_benefit_2040 =
      tenfold_gdp_2040 * regional_share,
    allocated_public_cost_shs_bn =
      public_cost_shs_bn * regional_share,
    benefit_per_public_shilling =
      allocated_incremental_gdp_benefit_2040 / allocated_public_cost_shs_bn
  )

write_csv(
  regional_benefits,
  file.path(sequencing_dir, "tables/regional_benefit_distribution.csv")
)


p_regional_benefits <- regional_benefits %>%
  ggplot(aes(
    x = region,
    y = allocated_incremental_gdp_benefit_2040,
    fill = region
  )) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~bundle_name, scales = "free_y") +
  labs(
    title = "Regional Distribution of Estimated Benefits by Bundle",
    subtitle = "First-pass allocation based on regional relevance, poverty priority, infrastructure gap and industrial base",
    x = NULL,
    y = "Allocated Incremental GDP Benefit, USD Billion"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path(sequencing_dir, "figures/regional_benefit_distribution.png"),
  p_regional_benefits,
  width = 14,
  height = 10,
  dpi = 300
)


# ============================================================
# 25B. DEBT SUSTAINABILITY OVERLAY
# ============================================================

# NOTE:
# This is a simplified fiscal/debt overlay.
# It tests whether public financing requirements could increase
# debt pressure under alternative financing assumptions.
#
# Replace these assumptions with MoFPED/IMF/NPA data when available.

macro_fiscal_assumptions <- tribble(
  ~assumption, ~value,
  "initial_public_debt_usd_bn", 26,
  "initial_gdp_usd_bn", initial_gdp_usd_bn,
  "exchange_rate_ugx_per_usd", 3800,
  "debt_sustainability_threshold_percent", 50,
  "grant_share", 0.20,
  "concessional_loan_share", 0.50,
  "domestic_borrowing_share", 0.30,
  "concessional_interest_rate", 0.025,
  "domestic_interest_rate", 0.12
)

initial_public_debt_usd_bn <- macro_fiscal_assumptions$value[
  macro_fiscal_assumptions$assumption == "initial_public_debt_usd_bn"
]

exchange_rate_ugx_per_usd <- macro_fiscal_assumptions$value[
  macro_fiscal_assumptions$assumption == "exchange_rate_ugx_per_usd"
]

debt_threshold <- macro_fiscal_assumptions$value[
  macro_fiscal_assumptions$assumption == "debt_sustainability_threshold_percent"
]

grant_share <- macro_fiscal_assumptions$value[
  macro_fiscal_assumptions$assumption == "grant_share"
]

concessional_loan_share <- macro_fiscal_assumptions$value[
  macro_fiscal_assumptions$assumption == "concessional_loan_share"
]

domestic_borrowing_share <- macro_fiscal_assumptions$value[
  macro_fiscal_assumptions$assumption == "domestic_borrowing_share"
]

debt_overlay <- final_policy_dashboard %>%
  mutate(
    public_cost_usd_bn =
      public_cost_shs_bn / exchange_rate_ugx_per_usd,
    
    debt_financed_public_cost_usd_bn =
      public_cost_usd_bn * (concessional_loan_share + domestic_borrowing_share),
    
    new_public_debt_usd_bn =
      initial_public_debt_usd_bn + debt_financed_public_cost_usd_bn,
    
    debt_to_gdp_initial_percent =
      initial_public_debt_usd_bn / initial_gdp_usd_bn * 100,
    
    debt_to_incremental_gdp_2040_percent =
      new_public_debt_usd_bn / incremental_gdp_2040 * 100,
    
    debt_to_tenfold_gdp_2040_percent =
      new_public_debt_usd_bn / tenfold_gdp_2040 * 100,
    
    debt_risk_incremental = case_when(
      debt_to_incremental_gdp_2040_percent <= 40 ~ "Low debt pressure",
      debt_to_incremental_gdp_2040_percent <= debt_threshold ~ "Moderate debt pressure",
      TRUE ~ "High debt pressure"
    ),
    
    debt_risk_tenfold = case_when(
      debt_to_tenfold_gdp_2040_percent <= 40 ~ "Low debt pressure",
      debt_to_tenfold_gdp_2040_percent <= debt_threshold ~ "Moderate debt pressure",
      TRUE ~ "High debt pressure"
    )
  ) %>%
  arrange(debt_to_incremental_gdp_2040_percent)

write_csv(
  macro_fiscal_assumptions,
  file.path(sequencing_dir, "tables/macro_fiscal_assumptions.csv")
)

write_csv(
  debt_overlay,
  file.path(sequencing_dir, "tables/debt_sustainability_overlay.csv")
)


p_debt_overlay <- debt_overlay %>%
  ggplot(aes(
    x = reorder(bundle_name, debt_to_incremental_gdp_2040_percent),
    y = debt_to_incremental_gdp_2040_percent,
    fill = debt_risk_incremental
  )) +
  geom_col() +
  geom_hline(
    yintercept = debt_threshold,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_text(
    aes(label = paste0(round(debt_to_incremental_gdp_2040_percent, 1), "%")),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  labs(
    title = "Debt Sustainability Overlay by Bundle",
    subtitle = "Debt-to-GDP under incremental 2040 GDP pathway; dashed line shows threshold",
    x = NULL,
    y = "Debt-to-GDP, %",
    fill = "Debt Risk"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.margin = margin(10, 80, 10, 10)
  )

ggsave(
  file.path(sequencing_dir, "figures/debt_sustainability_overlay.png"),
  p_debt_overlay,
  width = 13,
  height = 8,
  dpi = 300
)


# ============================================================
# 25C. DYNAMIC BUDGET SEQUENCING
# ============================================================

# NOTE:
# This section recommends which bundle should come first, second and third.
#
# Sequencing logic:
# Phase 1 favours quick wins, affordability and implementation readiness.
# Phase 2 favours scaling, private leverage and industrial momentum.
# Phase 3 favours long-term tenfold alignment and structural transformation.

sequencing_scores <- final_policy_dashboard %>%
  left_join(
    debt_overlay %>%
      select(
        bundle_name,
        public_cost_usd_bn,
        debt_to_incremental_gdp_2040_percent,
        debt_risk_incremental
      ),
    by = "bundle_name"
  ) %>%
  mutate(
    debt_sustainability_score =
      1 - safe_normalize01(debt_to_incremental_gdp_2040_percent),
    
    phase_1_readiness_score =
      0.30 * quick_win_score +
      0.25 * implementation_score_normalized +
      0.20 * affordability_score +
      0.15 * downside_resilience_score +
      0.10 * debt_sustainability_score,
    
    phase_2_scaling_score =
      0.25 * private_leverage_score +
      0.25 * safe_normalize01(implementation_adjusted_score) +
      0.20 * safe_normalize01(average_industrial_score) +
      0.15 * safe_normalize01(average_gdp_score) +
      0.15 * debt_sustainability_score,
    
    phase_3_transformation_score =
      0.35 * tenfold_alignment_score +
      0.25 * structural_transformation_score +
      0.20 * safe_normalize01(synergy_adjusted_score) +
      0.10 * safe_normalize01(average_climate_score) +
      0.10 * private_leverage_score
  )

phase_1_bundle <- sequencing_scores %>%
  arrange(desc(phase_1_readiness_score)) %>%
  slice(1) %>%
  mutate(recommended_phase = "Phase 1: Immediate quick-win and delivery foundation")

phase_2_bundle <- sequencing_scores %>%
  filter(bundle_name != phase_1_bundle$bundle_name) %>%
  arrange(desc(phase_2_scaling_score)) %>%
  slice(1) %>%
  mutate(recommended_phase = "Phase 2: Scaling and industrial acceleration")

phase_3_bundle <- sequencing_scores %>%
  filter(
    !bundle_name %in% c(
      phase_1_bundle$bundle_name,
      phase_2_bundle$bundle_name
    )
  ) %>%
  arrange(desc(phase_3_transformation_score)) %>%
  slice(1) %>%
  mutate(recommended_phase = "Phase 3: Long-term structural and tenfold transformation")

recommended_sequence <- bind_rows(
  phase_1_bundle,
  phase_2_bundle,
  phase_3_bundle
) %>%
  mutate(sequence_order = row_number()) %>%
  select(
    sequence_order,
    recommended_phase,
    bundle_name,
    final_policy_score,
    phase_1_readiness_score,
    phase_2_scaling_score,
    phase_3_transformation_score,
    public_cost_shs_bn,
    private_leverage_ratio,
    debt_risk_incremental,
    policy_classification,
    tenfold_feasibility_status
  )

write_csv(
  sequencing_scores,
  file.path(sequencing_dir, "tables/bundle_sequencing_scores.csv")
)

write_csv(
  recommended_sequence,
  file.path(sequencing_dir, "tables/recommended_dynamic_budget_sequence.csv")
)


p_sequence <- recommended_sequence %>%
  ggplot(aes(
    x = reorder(recommended_phase, sequence_order),
    y = final_policy_score,
    fill = bundle_name
  )) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = bundle_name),
    hjust = -0.05,
    size = 3.5
  ) +
  coord_flip(clip = "off") +
  labs(
    title = "Recommended Dynamic Budget Sequencing",
    subtitle = "Which bundle to prioritise first, second and third",
    x = NULL,
    y = "Final Policy Score"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.margin = margin(10, 140, 10, 10),
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path(sequencing_dir, "figures/recommended_dynamic_budget_sequence.png"),
  p_sequence,
  width = 13,
  height = 7,
  dpi = 300
)


# ============================================================
# 25D. COMBINED EXCEL EXPORT
# ============================================================

write_xlsx(
  list(
    regional_benefits = regional_benefits,
    debt_overlay = debt_overlay,
    sequencing_scores = sequencing_scores,
    recommended_sequence = recommended_sequence,
    macro_fiscal_assumptions = macro_fiscal_assumptions
  ),
  file.path(sequencing_dir, "tables/NDPIV_regional_debt_sequencing_outputs.xlsx")
)


# ============================================================
# 25E. NARRATIVE SUMMARY
# ============================================================

sequence_text <- paste0(
  "Regional Benefits, Debt Sustainability and Dynamic Sequencing Add-On\n",
  "====================================================================\n\n",
  
  "Purpose\n",
  "-------\n",
  "This add-on extends the NDP IV ex-ante bundle model by introducing regional benefit allocation, ",
  "a simplified debt sustainability overlay, and a dynamic sequencing framework for deciding which ",
  "bundle should be prioritised first, second and third.\n\n",
  
  "Regional Benefit Distribution\n",
  "-----------------------------\n",
  "The regional benefit model allocates estimated benefits across Central, Eastern, Northern, Western ",
  "and Karamoja regions using population share, poverty priority, infrastructure gap, industrial base ",
  "and bundle-specific regional relevance. This is a first-pass allocation model and should later be ",
  "replaced or strengthened with district-level GIS, UBOS, poverty, infrastructure and investment data.\n\n",
  
  "Debt Sustainability Overlay\n",
  "---------------------------\n",
  "The debt overlay converts public programme costs into USD and estimates the debt-to-GDP implication ",
  "under the incremental 2040 GDP pathway. The overlay is not a full debt sustainability analysis. ",
  "It is a screening tool to identify bundles that may create higher fiscal pressure.\n\n",
  
  "Recommended Dynamic Sequence\n",
  "----------------------------\n",
  "The recommended sequence is:\n\n",
  "1. ", recommended_sequence$bundle_name[1], " - ",
  recommended_sequence$recommended_phase[1], "\n",
  "2. ", recommended_sequence$bundle_name[2], " - ",
  recommended_sequence$recommended_phase[2], "\n",
  "3. ", recommended_sequence$bundle_name[3], " - ",
  recommended_sequence$recommended_phase[3], "\n\n",
  
  "Policy Interpretation\n",
  "---------------------\n",
  "Phase 1 should prioritise deliverability, affordability and quick wins. Phase 2 should scale ",
  "private-sector leverage and industrial momentum. Phase 3 should deepen structural transformation ",
  "and alignment with the tenfold growth ambition.\n\n",
  
  "Recommended Next Step\n",
  "---------------------\n",
  "The next step is to validate the regional weights, debt assumptions and sequencing criteria with ",
  "NPA, MoFPED, UBOS, MEMD departments, local governments, and development partners.\n"
)

writeLines(
  sequence_text,
  file.path(sequencing_dir, "tables/regional_debt_sequencing_narrative.txt")
)


# ============================================================
# 25F. CONSOLE SUMMARY
# ============================================================

cat("\n====================================================\n")
cat("REGIONAL, DEBT AND SEQUENCING ADD-ON COMPLETE\n")
cat("====================================================\n\n")

cat("Recommended dynamic budget sequence:\n")
print(recommended_sequence)

cat("\nOutputs saved in:\n")
cat(sequencing_dir, "\n\n")

cat("Key files:\n")
cat("1. tables/regional_benefit_distribution.csv\n")
cat("2. tables/debt_sustainability_overlay.csv\n")
cat("3. tables/recommended_dynamic_budget_sequence.csv\n")
cat("4. tables/NDPIV_regional_debt_sequencing_outputs.xlsx\n")
cat("5. figures/regional_benefit_distribution.png\n")
cat("6. figures/debt_sustainability_overlay.png\n")
cat("7. figures/recommended_dynamic_budget_sequence.png\n")
cat("8. tables/regional_debt_sequencing_narrative.txt\n")




# ============================================================
# 26. ACTUAL MACROECONOMIC CALIBRATION ADD-ON
# Using NPA / MoFPED / UBOS macroeconomic time-series
# ============================================================

# PURPOSE:
# This section replaces purely illustrative GDP assumptions with
# data-calibrated parameters from actual macroeconomic series.
#
# It allows you to load:
# - GDP current USD
# - GDP constant prices
# - real GDP growth
# - inflation
# - public debt
# - fiscal deficit
# - public investment
# - private investment
# - exports
# - sector GDP shares
#
# DATA REQUIREMENT:
# Put a CSV or Excel file in:
# NDPIV_ExAnte_Programme_Model/data/macro_calibration/
#
# Expected file name can be anything ending in .csv, .xlsx or .xls.
#
# Minimum required columns:
# year
# gdp_current_usd_bn
# real_gdp_growth_percent
#
# Recommended optional columns:
# gdp_constant_lcu_bn
# inflation_percent
# public_debt_usd_bn
# debt_to_gdp_percent
# fiscal_deficit_percent_gdp
# public_investment_percent_gdp
# private_investment_percent_gdp
# exports_percent_gdp
# imports_percent_gdp
# agriculture_share_gdp
# industry_share_gdp
# manufacturing_share_gdp
# services_share_gdp
# electricity_access_percent
# installed_capacity_mw

# ============================================================
# 26. ACTUAL MACROECONOMIC CALIBRATION ADD-ON
# Using NPA / MoFPED / UBOS macroeconomic time-series
# ============================================================

# PURPOSE:
# This section calibrates the NDP IV bundle model using actual
# macroeconomic time-series.
#
# NOTE:
# The figures in the built-in template are starter calibration values.
# Replace them with verified NPA / MoFPED / UBOS series when available.
#
# Minimum required columns:
# year
# gdp_current_usd_bn
# real_gdp_growth_percent


# ============================================================
# 26A. CREATE MACRO CALIBRATION FOLDERS
# ============================================================

macro_dir <- file.path(project_dir, "data/macro_calibration")
macro_output_dir <- file.path(project_dir, "outputs/macro_calibration")

dir.create(macro_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(macro_output_dir, "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(macro_output_dir, "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(macro_output_dir, "narrative"), recursive = TRUE, showWarnings = FALSE)


# ============================================================
# 26B. LOAD MACRO DATA
# ============================================================

macro_files <- list.files(
  macro_dir,
  pattern = "\\.(csv|xlsx|xls)$",
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(macro_files) == 0) {
  
  macro_template <- tibble::tribble(
    ~year, ~gdp_current_usd_bn, ~real_gdp_growth_percent,
    ~inflation_percent, ~public_debt_usd_bn, ~debt_to_gdp_percent,
    ~fiscal_deficit_percent_gdp, ~public_investment_percent_gdp,
    ~private_investment_percent_gdp, ~exports_percent_gdp,
    ~manufacturing_share_gdp, ~industry_share_gdp,
    ~services_share_gdp, ~electricity_access_percent,
    ~installed_capacity_mw,
    
    2015, 27.9, 5.2, 5.7, 10.5, 37.6, -4.3, 7.2, 18.5, 19.8, 8.6, 19.5, 49.8, 18.0, 850,
    2016, 29.1, 4.8, 5.5, 11.8, 40.5, -4.9, 7.5, 18.8, 20.3, 8.7, 19.8, 50.2, 19.5, 890,
    2017, 30.8, 3.9, 5.0, 13.3, 43.1, -5.2, 7.8, 19.2, 20.9, 8.8, 20.1, 50.6, 21.0, 950,
    2018, 32.9, 6.2, 2.6, 14.8, 45.0, -5.7, 8.2, 19.7, 21.4, 8.9, 20.5, 51.0, 23.0, 1180,
    2019, 35.3, 6.8, 2.9, 16.7, 47.3, -6.3, 8.7, 20.1, 22.0, 9.0, 21.0, 51.3, 25.0, 1250,
    2020, 37.6, 3.0, 3.8, 18.9, 50.3, -7.5, 9.0, 18.0, 19.5, 8.8, 20.2, 50.5, 28.0, 1268,
    2021, 40.5, 3.5, 2.2, 21.7, 53.6, -7.8, 9.5, 18.6, 20.1, 8.9, 20.5, 51.0, 30.0, 1346,
    2022, 45.6, 5.3, 7.2, 24.0, 52.6, -6.7, 9.7, 19.4, 21.5, 9.1, 21.0, 51.8, 33.0, 1398,
    2023, 49.8, 5.8, 5.4, 25.3, 50.8, -5.9, 10.0, 20.3, 22.8, 9.4, 21.8, 52.5, 36.0, 1943,
    2024, 52.5, 6.1, 4.1, 28.0, 51.0, -5.5, 10.5, 21.0, 23.6, 9.8, 22.5, 53.0, 42.0, 2050,
    2025, 55.0, 6.4, 4.5, 32.3, 51.3, -5.2, 11.0, 21.8, 24.5, 10.2, 23.4, 53.8, 47.0, 2057
  )
  
  readr::write_csv(
    macro_template,
    file.path(macro_dir, "macro_calibration_template.csv")
  )
  
  stop(
    paste0(
      "No macro calibration file found.\n\n",
      "A template has been created here:\n",
      file.path(macro_dir, "macro_calibration_template.csv"),
      "\n\nReview or replace the template with official NPA/MoFPED/UBOS macro series and rerun this section."
    )
  )
}

macro_file <- macro_files[1]

if (grepl("\\.csv$", macro_file, ignore.case = TRUE)) {
  macro_data_raw <- readr::read_csv(macro_file, show_col_types = FALSE)
} else {
  macro_data_raw <- readxl::read_excel(macro_file)
}

macro_data <- macro_data_raw %>%
  janitor::clean_names() %>%
  mutate(year = as.integer(year)) %>%
  arrange(year)


# ============================================================
# 26C. VALIDATE REQUIRED COLUMNS
# ============================================================

required_macro_cols <- c(
  "year",
  "gdp_current_usd_bn",
  "real_gdp_growth_percent"
)

missing_macro_cols <- setdiff(required_macro_cols, names(macro_data))

if (length(missing_macro_cols) > 0) {
  stop(
    paste(
      "Macro calibration file is missing required columns:",
      paste(missing_macro_cols, collapse = ", ")
    )
  )
}


# ============================================================
# 26D. DERIVE MACRO VARIABLES
# ============================================================

# NOTE:
# Your template does not include imports_percent_gdp.
# Therefore export_import_balance is created only if imports data exists.
# Otherwise it is set to NA, and the rest of the script continues safely.

macro_data <- macro_data %>%
  mutate(
    real_gdp_growth_rate =
      real_gdp_growth_percent / 100,
    
    gdp_current_usd_bn_lag =
      lag(gdp_current_usd_bn),
    
    nominal_gdp_growth_rate =
      (gdp_current_usd_bn / gdp_current_usd_bn_lag) - 1,
    
    nominal_gdp_growth_percent =
      nominal_gdp_growth_rate * 100,
    
    debt_to_gdp_calculated_percent =
      if_else(
        !is.na(public_debt_usd_bn) & !is.na(gdp_current_usd_bn),
        public_debt_usd_bn / gdp_current_usd_bn * 100,
        NA_real_
      ),
    
    investment_rate_total =
      public_investment_percent_gdp + private_investment_percent_gdp,
    
    export_import_balance =
      if ("imports_percent_gdp" %in% names(.)) {
        exports_percent_gdp - imports_percent_gdp
      } else {
        NA_real_
      },
    
    industrialisation_intensity =
      0.6 * industry_share_gdp + 0.4 * manufacturing_share_gdp,
    
    energy_transition_index =
      safe_normalize01(electricity_access_percent) +
      safe_normalize01(installed_capacity_mw),
    
    macro_stability_index =
      (
        (1 - safe_normalize01(inflation_percent)) +
          (1 - safe_normalize01(debt_to_gdp_calculated_percent))
      ) / 2
  )

macro_variable_completeness <- tibble::tibble(
  variable = c(
    "real_gdp_growth_rate",
    "nominal_gdp_growth_rate",
    "nominal_gdp_growth_percent",
    "debt_to_gdp_calculated_percent",
    "investment_rate_total",
    "export_import_balance",
    "industrialisation_intensity",
    "energy_transition_index",
    "macro_stability_index"
  )
) %>%
  mutate(
    non_missing_observations =
      sapply(variable, function(v) sum(!is.na(macro_data[[v]]))),
    percent_complete =
      sapply(variable, function(v) round(mean(!is.na(macro_data[[v]])) * 100, 1))
  )

write_csv(
  macro_variable_completeness,
  file.path(macro_output_dir, "tables/macro_variable_completeness.csv")
)


# ============================================================
# 26E. CALIBRATE BASELINE GROWTH ASSUMPTIONS
# ============================================================

# MODEL NOTE:
# Historical real GDP growth is used to estimate:
# - calibrated baseline growth
# - calibrated median growth
# - calibrated downside growth
# - calibrated optimistic growth
# - calibrated growth volatility

calibration_window_start <- max(min(macro_data$year, na.rm = TRUE), 2015)
calibration_window_end <- max(macro_data$year, na.rm = TRUE)

macro_calibration_window <- macro_data %>%
  filter(
    year >= calibration_window_start,
    year <= calibration_window_end,
    !is.na(real_gdp_growth_rate)
  )

calibrated_baseline_growth_rate <-
  mean(macro_calibration_window$real_gdp_growth_rate, na.rm = TRUE)

calibrated_median_growth_rate <-
  median(macro_calibration_window$real_gdp_growth_rate, na.rm = TRUE)

calibrated_downside_growth_rate <-
  quantile(macro_calibration_window$real_gdp_growth_rate, 0.25, na.rm = TRUE)

calibrated_optimistic_growth_rate <-
  quantile(macro_calibration_window$real_gdp_growth_rate, 0.75, na.rm = TRUE)

calibrated_growth_volatility <-
  sd(macro_calibration_window$real_gdp_growth_rate, na.rm = TRUE)

if (is.na(calibrated_baseline_growth_rate)) {
  calibrated_baseline_growth_rate <- baseline_growth_rate
}

if (is.na(calibrated_growth_volatility)) {
  calibrated_growth_volatility <- 0.015
}

macro_calibration_summary <- tibble::tibble(
  calibration_window_start = calibration_window_start,
  calibration_window_end = calibration_window_end,
  calibrated_baseline_growth_rate = calibrated_baseline_growth_rate,
  calibrated_median_growth_rate = calibrated_median_growth_rate,
  calibrated_downside_growth_rate = calibrated_downside_growth_rate,
  calibrated_optimistic_growth_rate = calibrated_optimistic_growth_rate,
  calibrated_growth_volatility = calibrated_growth_volatility
)

write_csv(
  macro_calibration_summary,
  file.path(macro_output_dir, "tables/macro_calibration_summary.csv")
)


# ============================================================
# 26F. OPTIONAL MACRO REGRESSION CALIBRATION
# ============================================================

# MODEL NOTE:
# This exploratory regression estimates which macro indicators are
# associated with historical GDP growth.
#
# It does NOT prove causality. It is used only for calibration insight.

candidate_regression_vars <- c(
  "public_investment_percent_gdp",
  "private_investment_percent_gdp",
  "investment_rate_total",
  "exports_percent_gdp",
  "manufacturing_share_gdp",
  "industry_share_gdp",
  "industrialisation_intensity",
  "electricity_access_percent",
  "installed_capacity_mw",
  "energy_transition_index",
  "fiscal_deficit_percent_gdp",
  "debt_to_gdp_percent",
  "debt_to_gdp_calculated_percent",
  "inflation_percent",
  "macro_stability_index"
)

available_regression_vars <- candidate_regression_vars[
  candidate_regression_vars %in% names(macro_data)
]

regression_data <- macro_data %>%
  select(year, real_gdp_growth_rate, any_of(available_regression_vars)) %>%
  drop_na(real_gdp_growth_rate)

usable_regression_vars <- available_regression_vars[
  sapply(
    regression_data[available_regression_vars],
    function(x) sum(!is.na(x)) >= 6
  )
]

if (length(usable_regression_vars) >= 2 && nrow(regression_data) >= 8) {
  
  regression_formula <- as.formula(
    paste(
      "real_gdp_growth_rate ~",
      paste(usable_regression_vars, collapse = " + ")
    )
  )
  
  macro_growth_model <- lm(regression_formula, data = regression_data)
  
  macro_regression_summary <- broom::tidy(macro_growth_model)
  macro_regression_fit <- broom::glance(macro_growth_model)
  
  write_csv(
    macro_regression_summary,
    file.path(macro_output_dir, "tables/macro_growth_regression_coefficients.csv")
  )
  
  write_csv(
    macro_regression_fit,
    file.path(macro_output_dir, "tables/macro_growth_regression_fit.csv")
  )
  
} else {
  
  macro_regression_summary <- tibble::tibble(
    note = "Insufficient complete macro observations for regression calibration.",
    observations_available = nrow(regression_data),
    usable_variables = length(usable_regression_vars)
  )
  
  write_csv(
    macro_regression_summary,
    file.path(macro_output_dir, "tables/macro_growth_regression_coefficients.csv")
  )
}


# ============================================================
# 26G. CALIBRATED GDP PATHWAYS BY BUNDLE
# ============================================================

# IMPORTANT:
# This creates a third GDP scenario:
# "Macro-Calibrated Incremental Scenario"
#
# It uses actual historical growth as the baseline, then applies
# bundle premiums conservatively.

calibrated_max_bundle_premium <- min(
  max_incremental_growth_premium,
  max(0.005, calibrated_growth_volatility)
)

macro_calibrated_inputs <- gdp_pathway_inputs %>%
  mutate(
    macro_calibrated_growth_premium =
      normalized_synergy_score * calibrated_max_bundle_premium,
    
    macro_calibrated_total_growth_rate =
      calibrated_baseline_growth_rate + macro_calibrated_growth_premium,
    
    macro_calibrated_downside_growth_rate =
      calibrated_downside_growth_rate +
      0.50 * macro_calibrated_growth_premium,
    
    macro_calibrated_optimistic_growth_rate =
      calibrated_optimistic_growth_rate +
      macro_calibrated_growth_premium
  )

macro_calibrated_gdp_list <- list()

for (b in macro_calibrated_inputs$bundle_name) {
  
  row_b <- macro_calibrated_inputs %>%
    filter(bundle_name == b)
  
  tmp <- data.frame(
    scenario_type = "Macro-Calibrated Incremental Scenario",
    bundle_name = b,
    year = incremental_years,
    baseline_growth_rate = calibrated_baseline_growth_rate,
    total_growth_rate = row_b$macro_calibrated_total_growth_rate[1],
    downside_growth_rate = row_b$macro_calibrated_downside_growth_rate[1],
    optimistic_growth_rate = row_b$macro_calibrated_optimistic_growth_rate[1],
    annual_growth_premium = row_b$macro_calibrated_growth_premium[1],
    synergy_adjusted_score = row_b$synergy_adjusted_score[1],
    public_cost_shs_bn = row_b$public_cost_shs_bn[1]
  )
  
  tmp <- tmp %>%
    mutate(
      year_index = year - incremental_start_year,
      
      gdp_usd_bn =
        initial_gdp_usd_bn * (1 + total_growth_rate) ^ year_index,
      
      downside_gdp_usd_bn =
        initial_gdp_usd_bn * (1 + downside_growth_rate) ^ year_index,
      
      optimistic_gdp_usd_bn =
        initial_gdp_usd_bn * (1 + optimistic_growth_rate) ^ year_index,
      
      tenfold_reference_gdp_usd_bn =
        initial_gdp_usd_bn *
        (1 + tenfold_required_growth_rate) ^ year_index,
      
      gap_to_tenfold_reference =
        gdp_usd_bn - tenfold_reference_gdp_usd_bn
    )
  
  macro_calibrated_gdp_list[[b]] <- tmp
}

macro_calibrated_gdp_pathways <- bind_rows(macro_calibrated_gdp_list)

macro_calibrated_2040_summary <- macro_calibrated_gdp_pathways %>%
  filter(year == incremental_end_year) %>%
  arrange(desc(gdp_usd_bn)) %>%
  mutate(
    gdp_rank = dense_rank(desc(gdp_usd_bn)),
    gap_to_tenfold_target =
      gdp_usd_bn - tenfold_target_gdp_usd_bn,
    extra_growth_needed_to_tenfold =
      tenfold_required_growth_rate - total_growth_rate
  )

write_csv(
  macro_calibrated_inputs,
  file.path(macro_output_dir, "tables/macro_calibrated_bundle_inputs.csv")
)

write_csv(
  macro_calibrated_gdp_pathways,
  file.path(macro_output_dir, "tables/macro_calibrated_gdp_pathways.csv")
)

write_csv(
  macro_calibrated_2040_summary,
  file.path(macro_output_dir, "tables/macro_calibrated_2040_summary.csv")
)


# ============================================================
# 26H. UPDATE COMBINED GDP PATHWAYS
# ============================================================

combined_gdp_pathways_with_macro <- bind_rows(
  combined_gdp_pathways,
  macro_calibrated_gdp_pathways %>%
    select(
      scenario_type,
      bundle_name,
      year,
      total_growth_rate,
      annual_growth_premium,
      synergy_adjusted_score,
      public_cost_shs_bn,
      gdp_usd_bn
    )
)

write_csv(
  combined_gdp_pathways_with_macro,
  file.path(macro_output_dir, "tables/combined_gdp_pathways_with_macro_calibration.csv")
)


# ============================================================
# 26I. MACRO-CALIBRATED FIGURES
# ============================================================

p_macro_growth_history <- macro_data %>%
  ggplot(aes(x = year, y = real_gdp_growth_percent)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  geom_hline(
    yintercept = calibrated_baseline_growth_rate * 100,
    linetype = "dashed"
  ) +
  labs(
    title = "Historical Real GDP Growth Used for Calibration",
    subtitle = "Dashed line shows calibrated baseline growth rate",
    x = "Year",
    y = "Real GDP Growth, %"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(macro_output_dir, "figures/historical_gdp_growth_calibration.png"),
  p_macro_growth_history,
  width = 12,
  height = 7,
  dpi = 300
)


macro_label_data <- macro_calibrated_gdp_pathways %>%
  group_by(bundle_name) %>%
  filter(year == max(year)) %>%
  ungroup()

p_macro_calibrated_pathways <- macro_calibrated_gdp_pathways %>%
  ggplot(aes(
    x = year,
    y = gdp_usd_bn,
    colour = bundle_name,
    group = bundle_name
  )) +
  geom_ribbon(
    aes(
      ymin = downside_gdp_usd_bn,
      ymax = optimistic_gdp_usd_bn,
      group = bundle_name
    ),
    alpha = 0.08,
    colour = NA,
    show.legend = FALSE
  ) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_hline(
    yintercept = tenfold_target_gdp_usd_bn,
    linetype = "dashed"
  ) +
  ggrepel::geom_text_repel(
    data = macro_label_data,
    aes(label = bundle_name),
    size = 3,
    nudge_x = 0.8,
    direction = "y",
    hjust = 0,
    max.overlaps = Inf,
    show.legend = FALSE
  ) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Macro-Calibrated GDP Pathways by Bundle",
    subtitle = "Baseline growth derived from macro series; ribbon shows downside to optimistic range",
    x = "Year",
    y = "GDP, USD Billion",
    colour = "Lead Bundle"
  ) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.margin = margin(10, 150, 10, 10)
  )

ggsave(
  file.path(macro_output_dir, "figures/macro_calibrated_gdp_pathways.png"),
  p_macro_calibrated_pathways,
  width = 16,
  height = 9,
  dpi = 300
)


p_macro_2040 <- macro_calibrated_2040_summary %>%
  ggplot(aes(
    x = reorder(bundle_name, gdp_usd_bn),
    y = gdp_usd_bn,
    fill = bundle_name
  )) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = round(gdp_usd_bn, 1)),
    hjust = -0.1,
    size = 3.5
  ) +
  geom_hline(
    yintercept = tenfold_target_gdp_usd_bn,
    linetype = "dashed"
  ) +
  coord_flip(clip = "off") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Macro-Calibrated GDP by Bundle in 2040",
    subtitle = "Compared with the Tenfold target line",
    x = NULL,
    y = "GDP in 2040, USD Billion"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.margin = margin(10, 90, 10, 10))

ggsave(
  file.path(macro_output_dir, "figures/macro_calibrated_gdp_2040_by_bundle.png"),
  p_macro_2040,
  width = 13,
  height = 8,
  dpi = 300
)


# ============================================================
# 26J. EXPORT EXCEL WORKBOOK
# ============================================================

writexl::write_xlsx(
  list(
    macro_data = macro_data,
    variable_completeness = macro_variable_completeness,
    calibration_summary = macro_calibration_summary,
    macro_calibrated_inputs = macro_calibrated_inputs,
    macro_calibrated_pathways = macro_calibrated_gdp_pathways,
    macro_calibrated_2040 = macro_calibrated_2040_summary
  ),
  file.path(macro_output_dir, "tables/NDPIV_macro_calibration_outputs.xlsx")
)


# ============================================================
# 26K. WORD-READY NARRATIVE
# ============================================================

macro_top_bundle <- macro_calibrated_2040_summary %>% slice(1)

macro_narrative <- paste0(
  "Actual Macroeconomic Calibration Add-On\n",
  "=======================================\n\n",
  
  "Purpose\n",
  "-------\n",
  "This add-on calibrates the NDP IV ex-ante bundle model using macroeconomic ",
  "time-series from NPA, MoFPED, UBOS or related sources. It reduces reliance ",
  "on purely illustrative growth assumptions and provides a data-grounded baseline for ",
  "GDP pathway simulation.\n\n",
  
  "Calibration Approach\n",
  "--------------------\n",
  "The model calculates historical real GDP growth over the available calibration window. ",
  "The average historical growth rate is used as the calibrated baseline, while the 25th ",
  "and 75th percentiles are used to define downside and optimistic growth paths.\n\n",
  
  "Calibration Results\n",
  "-------------------\n",
  "The calibrated baseline growth rate is ",
  round(calibrated_baseline_growth_rate * 100, 2),
  "% per year. The calibrated downside growth rate is ",
  round(calibrated_downside_growth_rate * 100, 2),
  "%, while the calibrated optimistic growth rate is ",
  round(calibrated_optimistic_growth_rate * 100, 2),
  "%.\n\n",
  
  "Macro-Calibrated Bundle Result\n",
  "------------------------------\n",
  "Under the macro-calibrated pathway, the highest GDP outcome by 2040 is associated with ",
  macro_top_bundle$bundle_name,
  ", reaching an estimated USD ",
  round(macro_top_bundle$gdp_usd_bn, 1),
  " billion by 2040. This remains compared against the Tenfold target of USD ",
  round(tenfold_target_gdp_usd_bn, 0),
  " billion.\n\n",
  
  "Interpretation\n",
  "--------------\n",
  "The macro-calibrated pathway should be read as a data-grounded incremental scenario. ",
  "It does not replace a full macroeconometric, CGE or debt sustainability model. Its value ",
  "is to anchor the strategic bundle analysis in observed macroeconomic performance.\n\n",
  
  "Recommended Next Step\n",
  "---------------------\n",
  "The next step is to replace any provisional template values with official NPA, MoFPED and UBOS ",
  "series, including real GDP, sector growth, public investment, private investment, debt, ",
  "exports, inflation and energy-sector indicators.\n"
)

writeLines(
  macro_narrative,
  file.path(macro_output_dir, "narrative/macro_calibration_narrative.txt")
)


# ============================================================
# 26L. CONSOLE SUMMARY
# ============================================================

cat("\n====================================================\n")
cat("ACTUAL MACROECONOMIC CALIBRATION COMPLETE\n")
cat("====================================================\n\n")

cat("Macro file used:\n")
cat(macro_file, "\n\n")

cat("Calibration window:\n")
cat(calibration_window_start, "-", calibration_window_end, "\n\n")

cat("Calibrated baseline growth rate:\n")
cat(round(calibrated_baseline_growth_rate * 100, 2), "%\n\n")

cat("Macro variable completeness:\n")
print(macro_variable_completeness)

cat("\nMacro-calibrated 2040 GDP results:\n")
print(
  macro_calibrated_2040_summary %>%
    select(
      gdp_rank,
      bundle_name,
      total_growth_rate,
      gdp_usd_bn,
      extra_growth_needed_to_tenfold
    )
)

cat("\nOutputs saved in:\n")
cat(macro_output_dir, "\n")













# ============================================================
# 27. POWERPOINT-READY FIGURE EXPORT AND TOPIC ARRANGEMENT
# ============================================================

# PURPOSE:
# This section extracts all generated figures from the NDPIV model,
# arranges them by topic, creates:
# - full-page PowerPoint-ready figures
# - 2-by-2 merged topic panels
# - topic folders
# - a figure inventory
#
# NOTE:
# Run this after all previous analysis sections have generated figures.

# -----------------------------
# 27A. LOAD PACKAGES
# -----------------------------

ppt_packages <- c(
  "tidyverse",
  "magick",
  "cowplot",
  "patchwork",
  "fs",
  "stringr",
  "readr"
)

new_packages <- ppt_packages[!(ppt_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages)

lapply(ppt_packages, library, character.only = TRUE)


# -----------------------------
# 27B. CREATE POWERPOINT FIGURE FOLDERS
# -----------------------------

ppt_fig_dir <- file.path(project_dir, "outputs/powerpoint_ready_figures")

ppt_dirs <- c(
  ppt_fig_dir,
  file.path(ppt_fig_dir, "00_inventory"),
  file.path(ppt_fig_dir, "01_programme_rankings"),
  file.path(ppt_fig_dir, "02_bundle_analysis"),
  file.path(ppt_fig_dir, "03_gdp_pathways"),
  file.path(ppt_fig_dir, "04_policy_dashboard"),
  file.path(ppt_fig_dir, "05_regional_debt_sequencing"),
  file.path(ppt_fig_dir, "06_macro_calibration"),
  file.path(ppt_fig_dir, "07_combined_2x2_panels"),
  file.path(ppt_fig_dir, "08_full_page_png"),
  file.path(ppt_fig_dir, "09_wide_screen_png")
)

lapply(ppt_dirs, dir.create, recursive = TRUE, showWarnings = FALSE)


# -----------------------------
# 27C. FIND ALL GENERATED FIGURES
# -----------------------------

figure_files <- list.files(
  file.path(project_dir, "outputs"),
  pattern = "\\.(png|jpg|jpeg)$",
  full.names = TRUE,
  recursive = TRUE,
  ignore.case = TRUE
)

if (length(figure_files) == 0) {
  stop("No figures found. Run the analysis script first so PNG figures are generated.")
}

figure_inventory <- tibble(
  file_path = figure_files,
  file_name = basename(figure_files),
  folder = dirname(figure_files)
) %>%
  mutate(
    topic = case_when(
      str_detect(file_path, "outputs/figures") ~ "programme_rankings",
      str_detect(file_path, "bundle_analysis") ~ "bundle_analysis",
      str_detect(file_path, "three_additions") ~ "gdp_pathways",
      str_detect(file_path, "policy_dashboard") ~ "policy_dashboard",
      str_detect(file_path, "regional_debt_sequencing") ~ "regional_debt_sequencing",
      str_detect(file_path, "macro_calibration") ~ "macro_calibration",
      TRUE ~ "other"
    ),
    
    slide_priority = case_when(
      str_detect(file_name, "final_policy_score") ~ 1,
      str_detect(file_name, "combined_incremental_tenfold") ~ 2,
      str_detect(file_name, "macro_calibrated_gdp_pathways") ~ 3,
      str_detect(file_name, "recommended_dynamic_budget_sequence") ~ 4,
      str_detect(file_name, "debt_sustainability") ~ 5,
      str_detect(file_name, "regional_benefit") ~ 6,
      str_detect(file_name, "tenfold") ~ 7,
      str_detect(file_name, "incremental") ~ 8,
      str_detect(file_name, "bundle") ~ 9,
      TRUE ~ 99
    )
  ) %>%
  arrange(topic, slide_priority, file_name)

write_csv(
  figure_inventory,
  file.path(ppt_fig_dir, "00_inventory/figure_inventory.csv")
)


# -----------------------------
# 27D. HELPER FUNCTIONS
# -----------------------------

copy_topic_figures <- function(data, topic_name, output_folder) {
  
  topic_files <- data %>%
    filter(topic == topic_name)
  
  if (nrow(topic_files) == 0) return(NULL)
  
  for (i in seq_len(nrow(topic_files))) {
    file.copy(
      from = topic_files$file_path[i],
      to = file.path(output_folder, topic_files$file_name[i]),
      overwrite = TRUE
    )
  }
}

make_full_page_png <- function(input_file, output_file, width_px = 1920, height_px = 1080) {
  
  img <- magick::image_read(input_file)
  
  img2 <- img %>%
    magick::image_resize(paste0(width_px, "x", height_px, ">")) %>%
    magick::image_extent(
      geometry = paste0(width_px, "x", height_px),
      gravity = "center",
      color = "white"
    )
  
  magick::image_write(img2, output_file)
}

make_2x2_panel <- function(files, output_file, title = NULL) {
  
  files <- files[1:min(length(files), 4)]
  
  images <- lapply(files, function(f) {
    img <- magick::image_read(f)
    img <- magick::image_resize(img, "1600x900>")
    img <- magick::image_extent(img, "1600x900", gravity = "center", color = "white")
    img
  })
  
  while (length(images) < 4) {
    blank <- magick::image_blank(width = 1600, height = 900, color = "white")
    images[[length(images) + 1]] <- blank
  }
  
  row1 <- magick::image_append(c(images[[1]], images[[2]]))
  row2 <- magick::image_append(c(images[[3]], images[[4]]))
  panel <- magick::image_append(c(row1, row2), stack = TRUE)
  
  panel <- magick::image_resize(panel, "3840x2160>")
  panel <- magick::image_extent(panel, "3840x2160", gravity = "center", color = "white")
  
  if (!is.null(title)) {
    title_img <- magick::image_blank(width = 3840, height = 220, color = "white") %>%
      magick::image_annotate(
        text = title,
        size = 80,
        gravity = "center",
        color = "black",
        weight = 700
      )
    
    panel <- magick::image_append(c(title_img, panel), stack = TRUE)
    panel <- magick::image_resize(panel, "3840x2160!")
  }
  
  magick::image_write(panel, output_file)
}


# -----------------------------
# 27E. COPY FIGURES INTO TOPIC FOLDERS
# -----------------------------

copy_topic_figures(
  figure_inventory,
  "programme_rankings",
  file.path(ppt_fig_dir, "01_programme_rankings")
)

copy_topic_figures(
  figure_inventory,
  "bundle_analysis",
  file.path(ppt_fig_dir, "02_bundle_analysis")
)

copy_topic_figures(
  figure_inventory,
  "gdp_pathways",
  file.path(ppt_fig_dir, "03_gdp_pathways")
)

copy_topic_figures(
  figure_inventory,
  "policy_dashboard",
  file.path(ppt_fig_dir, "04_policy_dashboard")
)

copy_topic_figures(
  figure_inventory,
  "regional_debt_sequencing",
  file.path(ppt_fig_dir, "05_regional_debt_sequencing")
)

copy_topic_figures(
  figure_inventory,
  "macro_calibration",
  file.path(ppt_fig_dir, "06_macro_calibration")
)


# -----------------------------
# 27F. CREATE FULL-PAGE 16:9 POWERPOINT FIGURES
# -----------------------------

for (i in seq_len(nrow(figure_inventory))) {
  
  out_name <- paste0(
    sprintf("%02d", i),
    "_",
    tools::file_path_sans_ext(figure_inventory$file_name[i]),
    "_full_page.png"
  )
  
  make_full_page_png(
    input_file = figure_inventory$file_path[i],
    output_file = file.path(ppt_fig_dir, "08_full_page_png", out_name),
    width_px = 1920,
    height_px = 1080
  )
}


# -----------------------------
# 27G. CREATE EXTRA-WIDE HIGH-RESOLUTION FIGURES
# -----------------------------

for (i in seq_len(nrow(figure_inventory))) {
  
  out_name <- paste0(
    sprintf("%02d", i),
    "_",
    tools::file_path_sans_ext(figure_inventory$file_name[i]),
    "_wide.png"
  )
  
  make_full_page_png(
    input_file = figure_inventory$file_path[i],
    output_file = file.path(ppt_fig_dir, "09_wide_screen_png", out_name),
    width_px = 3840,
    height_px = 2160
  )
}


# -----------------------------
# 27H. CREATE 2-BY-2 TOPIC PANELS
# -----------------------------

topic_panel_list <- list(
  
  programme_rankings = c(
    "gdp_growth_scenario_ranking",
    "balanced_transformation_ranking",
    "robustness_ranking_plot",
    "monte_carlo_top5_probability"
  ),
  
  bundle_analysis = c(
    "bundle_ranking_by_scenario",
    "bundle_vs_atms_difference",
    "bundle_investment_frontier",
    "monte_carlo_probability_beats_atms"
  ),
  
  gdp_pathways = c(
    "incremental_gdp_pathways_labelled",
    "tenfold_gdp_pathways_labelled",
    "combined_incremental_tenfold_gdp_pathways_labelled",
    "macro_calibrated_gdp_pathways"
  ),
  
  policy_dashboard = c(
    "final_policy_score_by_bundle",
    "public_cost_vs_final_policy_score",
    "private_leverage_ratio_by_bundle",
    "sensitivity_probability_top3"
  ),
  
  risk_and_tenfold = c(
    "downside_risk_by_bundle",
    "tenfold_feasibility_gap",
    "debt_sustainability_overlay",
    "recommended_dynamic_budget_sequence"
  ),
  
  regional_macro = c(
    "regional_benefit_distribution",
    "historical_gdp_growth_calibration",
    "macro_calibrated_gdp_2040_by_bundle",
    "macro_calibrated_gdp_pathways"
  )
)

for (panel_name in names(topic_panel_list)) {
  
  patterns <- topic_panel_list[[panel_name]]
  
  selected_files <- figure_inventory %>%
    filter(
      map_lgl(
        file_name,
        function(x) any(str_detect(x, patterns))
      )
    ) %>%
    arrange(slide_priority, file_name) %>%
    pull(file_path)
  
  if (length(selected_files) > 0) {
    
    make_2x2_panel(
      files = selected_files,
      output_file = file.path(
        ppt_fig_dir,
        "07_combined_2x2_panels",
        paste0(panel_name, "_2x2_panel.png")
      ),
      title = str_to_title(str_replace_all(panel_name, "_", " "))
    )
  }
}


# -----------------------------
# 27I. CREATE POWERPOINT ORDER TABLE
# -----------------------------

ppt_slide_order <- figure_inventory %>%
  mutate(
    suggested_slide_section = case_when(
      topic == "programme_rankings" ~ "1. Programme Ranking Results",
      topic == "bundle_analysis" ~ "2. Bundle Analysis",
      topic == "gdp_pathways" ~ "3. GDP Pathways",
      topic == "policy_dashboard" ~ "4. Policy Dashboard",
      topic == "regional_debt_sequencing" ~ "5. Regional, Debt and Sequencing",
      topic == "macro_calibration" ~ "6. Macro Calibration",
      TRUE ~ "7. Other"
    ),
    
    suggested_slide_type = case_when(
      str_detect(file_name, "combined|heatmap|regional_benefit") ~ "Full-slide figure",
      str_detect(file_name, "pathways|dashboard|sequence") ~ "Full-slide figure",
      str_detect(file_name, "probability|risk|leverage|gap") ~ "2-by-2 panel or supporting slide",
      TRUE ~ "Supporting figure"
    ),
    
    powerpoint_ready_file =
      file.path(
        ppt_fig_dir,
        "08_full_page_png",
        paste0(
          sprintf("%02d", row_number()),
          "_",
          tools::file_path_sans_ext(file_name),
          "_full_page.png"
        )
      )
  ) %>%
  select(
    suggested_slide_section,
    suggested_slide_type,
    topic,
    slide_priority,
    file_name,
    file_path,
    powerpoint_ready_file
  )

write_csv(
  ppt_slide_order,
  file.path(ppt_fig_dir, "00_inventory/powerpoint_slide_order.csv")
)


# -----------------------------
# 27J. CREATE README FOR POWERPOINT USE
# -----------------------------

readme_text <- paste0(
  "PowerPoint-Ready Figure Export\n",
  "==============================\n\n",
  
  "This folder contains figures prepared for PowerPoint.\n\n",
  
  "Recommended use:\n",
  "1. Use '08_full_page_png' for one figure per slide.\n",
  "2. Use '07_combined_2x2_panels' for summary slides with four figures.\n",
  "3. Use topic folders 01 to 06 when building the deck by analytical theme.\n",
  "4. Use '00_inventory/powerpoint_slide_order.csv' to guide slide sequencing.\n\n",
  
  "Suggested PowerPoint structure:\n",
  "1. Programme ranking results\n",
  "2. Bundle analysis\n",
  "3. GDP pathways\n",
  "4. Policy dashboard\n",
  "5. Regional, debt and sequencing analysis\n",
  "6. Macro calibration\n\n",
  
  "Figure types:\n",
  "- Full-page figures are 1920 x 1080 pixels.\n",
  "- Wide-screen high-resolution figures are 3840 x 2160 pixels.\n",
  "- Combined 2-by-2 panels are designed for summary slides.\n\n",
  
  "Interpretation note:\n",
  "Bundles should be interpreted as lead transformation accelerators, not as the only source of national GDP.\n"
)

writeLines(
  readme_text,
  file.path(ppt_fig_dir, "README_powerpoint_ready_figures.txt")
)


# -----------------------------
# 27K. CONSOLE SUMMARY
# -----------------------------

cat("\n====================================================\n")
cat("POWERPOINT-READY FIGURE EXPORT COMPLETE\n")
cat("====================================================\n\n")




# -----------------------------
# 28F. EXPORT TOPIC-SPECIFIC WORKBOOKS
# HEALED VERSION
# -----------------------------

# PURPOSE:
# This subsection exports:
# - clean topic-specific CSV tables
# - topic-specific Excel workbooks
# - PowerPoint-ready tables
#
# IMPORTANT FIX:
# Earlier versions attempted to bind a text title row to numeric
# tables, which caused:
#
# "Can't combine character and double"
#
# This healed version stores titles separately and exports only
# clean rectangular data tables.

topic_folders <- list(
  programme_rankings =
    file.path(ppt_table_dir, "01_programme_rankings"),
  
  bundle_analysis =
    file.path(ppt_table_dir, "02_bundle_analysis"),
  
  gdp_pathways =
    file.path(ppt_table_dir, "03_gdp_pathways"),
  
  policy_dashboard =
    file.path(ppt_table_dir, "04_policy_dashboard"),
  
  regional_debt_sequencing =
    file.path(ppt_table_dir, "05_regional_debt_sequencing"),
  
  macro_calibration =
    file.path(ppt_table_dir, "06_macro_calibration")
)

topic_workbooks <- list()

for (topic_name in names(topic_folders)) {
  
  cat("\n--------------------------------------------\n")
  cat("Processing topic:", topic_name, "\n")
  cat("--------------------------------------------\n")
  
  topic_tables <- table_inventory %>%
    filter(topic == topic_name)
  
  if (nrow(topic_tables) == 0) {
    
    cat("No tables found for this topic.\n")
    next
  }
  
  workbook_tables <- list()
  
  # ----------------------------------------------------------
  # LOOP THROUGH TABLES
  # ----------------------------------------------------------
  
  for (i in seq_len(nrow(topic_tables))) {
    
    cat("\nReading table:", topic_tables$file_name[i], "\n")
    
    # --------------------------------------------------------
    # READ TABLE
    # --------------------------------------------------------
    
    df_raw <- tryCatch(
      {
        read_any_table(topic_tables$file_path[i])
      },
      error = function(e) {
        
        cat("Failed to read table:\n")
        cat(topic_tables$file_name[i], "\n")
        cat("Skipping.\n")
        
        return(NULL)
      }
    )
    
    if (is.null(df_raw)) next
    
    # --------------------------------------------------------
    # CLEAN FOR PRESENTATION
    # --------------------------------------------------------
    
    df_clean <- tryCatch(
      {
        make_presentation_table(
          df_raw,
          max_rows = 30
        )
      },
      error = function(e) {
        
        cat("Failed to clean table:\n")
        cat(topic_tables$file_name[i], "\n")
        cat("Using raw table instead.\n")
        
        return(df_raw)
      }
    )
    
    # --------------------------------------------------------
    # STORE PRESENTATION TITLE
    # --------------------------------------------------------
    
    presentation_title <- topic_tables$table_title[i]
    
    # --------------------------------------------------------
    # SAFE SHEET NAME
    # Excel sheet names max = 31 characters
    # --------------------------------------------------------
    
    safe_sheet_name <- presentation_title %>%
      str_replace_all("[^A-Za-z0-9 ]", "") %>%
      str_trim() %>%
      str_sub(1, 31)
    
    if (safe_sheet_name == "") {
      safe_sheet_name <- paste0("Table_", i)
    }
    
    # Avoid duplicate sheet names
    if (safe_sheet_name %in% names(workbook_tables)) {
      
      safe_sheet_name <- paste0(
        str_sub(safe_sheet_name, 1, 25),
        "_",
        i
      )
    }
    
    # --------------------------------------------------------
    # STORE IN WORKBOOK LIST
    # --------------------------------------------------------
    
    workbook_tables[[safe_sheet_name]] <- df_clean
    
    # --------------------------------------------------------
    # EXPORT CSV COPY
    # --------------------------------------------------------
    
    safe_csv_name <- paste0(
      sprintf("%02d", i),
      "_",
      str_replace_all(
        str_to_lower(presentation_title),
        "[^a-z0-9]+",
        "_"
      ),
      ".csv"
    )
    
    safe_csv_name <- str_replace_all(
      safe_csv_name,
      "_+",
      "_"
    )
    
    csv_output_path <- file.path(
      topic_folders[[topic_name]],
      safe_csv_name
    )
    
    tryCatch(
      {
        write_csv(
          df_clean,
          csv_output_path
        )
      },
      error = function(e) {
        
        cat("Failed to export CSV:\n")
        cat(csv_output_path, "\n")
      }
    )
  }
  
  # ----------------------------------------------------------
  # EXPORT EXCEL WORKBOOK
  # ----------------------------------------------------------
  
  if (length(workbook_tables) > 0) {
    
    workbook_output <- file.path(
      topic_folders[[topic_name]],
      paste0(
        "PowerPoint_Tables_",
        topic_name,
        ".xlsx"
      )
    )
    
    tryCatch(
      {
        write_xlsx(
          workbook_tables,
          workbook_output
        )
        
        cat("\nWorkbook exported successfully:\n")
        cat(workbook_output, "\n")
      },
      error = function(e) {
        
        cat("\nFailed to export workbook for topic:\n")
        cat(topic_name, "\n")
      }
    )
    
    topic_workbooks[[topic_name]] <- workbook_tables
    
  } else {
    
    cat("\nNo usable tables for topic:\n")
    cat(topic_name, "\n")
  }
}


# ------------------------------------------------------------
# SECTION SUMMARY
# ------------------------------------------------------------

cat("\n====================================================\n")
cat("TOPIC-SPECIFIC POWERPOINT TABLE EXPORT COMPLETE\n")
cat("====================================================\n\n")

cat("Topics processed:\n")
print(names(topic_workbooks))

cat("\nTopic workbooks exported to:\n")
cat(ppt_table_dir, "\n\n")

cat("Generated folders:\n")
cat("01_programme_rankings\n")
cat("02_bundle_analysis\n")
cat("03_gdp_pathways\n")
cat("04_policy_dashboard\n")
cat("05_regional_debt_sequencing\n")
cat("06_macro_calibration\n")

getwd()


# ============================================================
# NDPIV TENFOLD PATHWAY REALISM ANALYSIS - CLEAN FINAL SCRIPT
# Historical Reality | Incremental Pathway | Tenfold Ambition
# ============================================================

# ============================================================
# 0. PACKAGES
# ============================================================

packages <- c(
  "readxl", "dplyr", "tidyr", "stringr", "janitor",
  "ggplot2", "scales", "writexl", "purrr", "tibble"
)

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages)

invisible(lapply(packages, library, character.only = TRUE))

# ============================================================
# 1. OUTPUT FOLDERS
# ============================================================

output_dir <- "NDPIV_Tenfold_Pathway_Realism_Outputs"
fig_dir <- file.path(output_dir, "figures")
tab_dir <- file.path(output_dir, "tables")

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)

# ============================================================
# 2. ROBUST FILE DETECTION
# ============================================================

search_dirs <- c(
  getwd(),
  "~/Downloads",
  "~/Desktop",
  "~/Documents",
  "C:/Users",
  "C:/Users/Public/Downloads"
)

find_excel_file <- function(keyword) {
  
  for (d in search_dirs) {
    
    if (dir.exists(d)) {
      
      files_found <- list.files(
        path = d,
        pattern = "\\.xlsx$",
        recursive = TRUE,
        full.names = TRUE,
        ignore.case = TRUE
      )
      
      matching <- files_found[
        str_detect(
          basename(files_found),
          regex(keyword, ignore_case = TRUE)
        )
      ]
      
      if (length(matching) > 0) return(matching[1])
    }
  }
  
  return(NA_character_)
}

macro_file <- find_excel_file("Updated Data Macro|Macro")
bundle_file <- find_excel_file("PowerPoint_Tables_bundle_analysis|bundle_analysis|bundle")

cat("\nMacro file detected:\n", macro_file, "\n")
cat("\nBundle file detected:\n", bundle_file, "\n\n")

if (is.na(macro_file)) {
  stop("Macro workbook not found. Place Updated Data Macro.xlsx in your working folder, Downloads, Desktop or Documents.")
}

if (is.na(bundle_file)) {
  warning("Bundle workbook not found. The script will continue with macro pathway analysis only.")
}

# ============================================================
# 3. HELPER FUNCTIONS
# ============================================================

to_number <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, ",", "")
  x <- str_replace_all(x, "%", "")
  x <- str_replace_all(x, "US\\$", "")
  x <- str_replace_all(x, "USD", "")
  x <- str_replace_all(x, "Shs", "")
  x <- str_replace_all(x, "UGX", "")
  x <- str_replace_all(x, "bn", "")
  x <- str_replace_all(x, "billion", "")
  x <- str_replace_all(x, "\\(", "-")
  x <- str_replace_all(x, "\\)", "")
  x <- str_squish(x)
  suppressWarnings(as.numeric(x))
}

normalise_percent <- function(x) {
  x <- as.numeric(x)
  ifelse(!is.na(x) & x < 1, x * 100, x)
}

safe_rescale <- function(x) {
  x <- as.numeric(x)
  x[is.infinite(x) | is.nan(x)] <- NA_real_
  
  if (all(is.na(x))) return(rep(0, length(x)))
  
  if (length(unique(na.omit(x))) == 1) {
    return(ifelse(is.na(x), 0, 50))
  }
  
  scales::rescale(replace_na(x, min(x, na.rm = TRUE)), to = c(0, 100))
}

# ============================================================
# 4. READ MACRO WORKBOOK - SAFE SHEET SELECTION
# ============================================================

macro_sheets <- excel_sheets(macro_file)

cat("\nAvailable macro sheets:\n")
print(macro_sheets)

historical_sheet <- macro_sheets[
  str_detect(macro_sheets, regex("macro|historical|2015|2025", ignore_case = TRUE))
][1]

tenfold_sheet <- macro_sheets[
  str_detect(macro_sheets, regex("tenfold|2040|target|ambition", ignore_case = TRUE))
][1]

if (is.na(historical_sheet)) historical_sheet <- macro_sheets[1]

if (is.na(tenfold_sheet)) {
  stop(
    paste0(
      "Could not identify the tenfold target sheet. Available sheets are:\n",
      paste(macro_sheets, collapse = "\n")
    )
  )
}

cat("\nHistorical sheet selected:", historical_sheet, "\n")
cat("Tenfold sheet selected:", tenfold_sheet, "\n")

historical <- read_excel(macro_file, sheet = historical_sheet) |>
  clean_names()

tenfold_raw <- read_excel(macro_file, sheet = tenfold_sheet) |>
  clean_names()

# ============================================================
# 5. CLEAN HISTORICAL DATA
# ============================================================

historical <- historical |>
  mutate(across(everything(), ~ ifelse(. == "", NA, .)))

if (!"year" %in% names(historical)) {
  year_col <- names(historical)[str_detect(names(historical), regex("year", ignore_case = TRUE))][1]
  if (is.na(year_col)) stop("Could not identify year column in historical data.")
  historical <- historical |> rename(year = all_of(year_col))
}

historical <- historical |>
  mutate(year = as.integer(to_number(year)))

numeric_cols <- setdiff(names(historical), "year")

historical <- historical |>
  mutate(across(all_of(numeric_cols), to_number))

if (!"gdp_current_usd_bn" %in% names(historical)) {
  gdp_col <- names(historical)[
    str_detect(names(historical), regex("gdp.*usd|gdp.*bn|gdp_current|nominal_gdp|gdp", ignore_case = TRUE))
  ][1]
  
  if (is.na(gdp_col)) {
    stop("Could not identify GDP column in historical data.")
  }
  
  historical <- historical |> rename(gdp_current_usd_bn = all_of(gdp_col))
}

historical <- historical |>
  filter(!is.na(year), !is.na(gdp_current_usd_bn))

# ============================================================
# 6. CLEAN TENFOLD TARGET PATHWAY - HANDLES WIDE OR LONG FORMAT
# ============================================================

# Case A: Tenfold sheet is already long/calibrated with a normal year column
if ("year" %in% names(tenfold_raw)) {
  
  cat("\nTenfold sheet appears to be in long/calibrated format with a year column.\n")
  
  tenfold_long_format <- tenfold_raw |>
    mutate(year = as.integer(to_number(year)))
  
  # Detect best GDP target column
  gdp_target_col <- names(tenfold_long_format)[
    str_detect(
      names(tenfold_long_format),
      regex(
        "tenfold_reference_gdp|tenfold.*gdp|target.*gdp|ambition.*gdp|gdp_usd_bn|gdp_current",
        ignore_case = TRUE
      )
    )
  ][1]
  
  if (is.na(gdp_target_col)) {
    stop(
      paste0(
        "A year column was found, but no GDP target column was detected.\n",
        "Available columns are:\n",
        paste(names(tenfold_long_format), collapse = "\n")
      )
    )
  }
  
  tenfold <- tenfold_long_format |>
    transmute(
      year = year,
      gdp_current_usd_bn = to_number(.data[[gdp_target_col]]),
      baseline_growth_rate = if ("baseline_growth_rate" %in% names(tenfold_long_format)) to_number(baseline_growth_rate) else NA_real_,
      total_growth_rate = if ("total_growth_rate" %in% names(tenfold_long_format)) to_number(total_growth_rate) else NA_real_,
      downside_growth_rate = if ("downside_growth_rate" %in% names(tenfold_long_format)) to_number(downside_growth_rate) else NA_real_,
      optimistic_growth_rate = if ("optimistic_growth_rate" %in% names(tenfold_long_format)) to_number(optimistic_growth_rate) else NA_real_,
      annual_growth_premium = if ("annual_growth_premium" %in% names(tenfold_long_format)) to_number(annual_growth_premium) else NA_real_,
      gap_to_tenfold_reference = if ("gap_to_tenfold_reference" %in% names(tenfold_long_format)) to_number(gap_to_tenfold_reference) else NA_real_,
      gap_to_tenfold_target = if ("gap_to_tenfold_target" %in% names(tenfold_long_format)) to_number(gap_to_tenfold_target) else NA_real_,
      extra_growth_needed_to_tenfold = if ("extra_growth_needed_to_tenfold" %in% names(tenfold_long_format)) to_number(extra_growth_needed_to_tenfold) else NA_real_
    ) |>
    filter(!is.na(year), !is.na(gdp_current_usd_bn)) |>
    arrange(year)
  
  percent_cols <- intersect(
    c(
      "baseline_growth_rate",
      "total_growth_rate",
      "downside_growth_rate",
      "optimistic_growth_rate",
      "annual_growth_premium",
      "extra_growth_needed_to_tenfold"
    ),
    names(tenfold)
  )
  
  tenfold <- tenfold |>
    mutate(across(all_of(percent_cols), normalise_percent))
  
} else {
  
  # Case B: Tenfold sheet is wide, with years as column headings
  
  cat("\nTenfold sheet appears to be in wide target format with year columns.\n")
  
  bad_cols <- names(tenfold_raw)[
    str_detect(
      names(tenfold_raw),
      regex("bundle|scenario|rank|programme|program|cost|public|private", ignore_case = TRUE)
    )
  ]
  
  if (length(bad_cols) > 0) {
    tenfold_raw <- tenfold_raw |> select(-all_of(bad_cols))
  }
  
  parameter_col <- names(tenfold_raw)[
    str_detect(names(tenfold_raw), regex("parameter|indicator|variable|metric|target", ignore_case = TRUE))
  ][1]
  
  if (is.na(parameter_col)) parameter_col <- names(tenfold_raw)[1]
  
  year_cols <- names(tenfold_raw)[
    str_detect(names(tenfold_raw), "\\d{4}")
  ]
  
  if (length(year_cols) == 0) {
    stop(
      paste0(
        "No year columns found in the selected tenfold sheet: ",
        tenfold_sheet,
        "\nAvailable columns are:\n",
        paste(names(tenfold_raw), collapse = "\n")
      )
    )
  }
  
  tenfold_long <- tenfold_raw |>
    rename(parameter = all_of(parameter_col)) |>
    select(parameter, all_of(year_cols)) |>
    pivot_longer(
      cols = all_of(year_cols),
      names_to = "year",
      values_to = "value",
      values_transform = list(value = as.character)
    ) |>
    mutate(
      year = as.integer(str_extract(year, "\\d{4}")),
      parameter = str_squish(as.character(parameter)),
      value = to_number(value)
    ) |>
    filter(!is.na(year), !is.na(value))
  
  tenfold_mapped <- tenfold_long |>
    mutate(
      indicator = case_when(
        str_detect(parameter, regex("Nominal GDP|GDP.*US|GDP.*bn|GDP current|GDP", ignore_case = TRUE)) ~ "gdp_current_usd_bn",
        str_detect(parameter, regex("Real GDP Growth|GDP Growth|growth", ignore_case = TRUE)) ~ "real_gdp_growth_percent",
        str_detect(parameter, regex("Debt.*GDP|Debt/GDP", ignore_case = TRUE)) ~ "debt_to_gdp_percent",
        str_detect(parameter, regex("Public Debt", ignore_case = TRUE)) ~ "public_debt_usd_bn",
        str_detect(parameter, regex("Domestic Revenue|Revenue", ignore_case = TRUE)) ~ "domestic_revenue_percent_gdp",
        str_detect(parameter, regex("Savings", ignore_case = TRUE)) ~ "gross_savings_percent_gdp",
        str_detect(parameter, regex("Gross Fixed Capital|Investment|Capital", ignore_case = TRUE)) ~ "investment_percent_gdp",
        str_detect(parameter, regex("Exports", ignore_case = TRUE)) ~ "exports_percent_gdp",
        str_detect(parameter, regex("Manufacturing", ignore_case = TRUE)) ~ "manufacturing_share_gdp",
        str_detect(parameter, regex("Industry", ignore_case = TRUE)) ~ "industry_share_gdp",
        str_detect(parameter, regex("Electricity Access|Access", ignore_case = TRUE)) ~ "electricity_access_percent",
        TRUE ~ NA_character_
      )
    ) |>
    filter(!is.na(indicator))
  
  if (nrow(tenfold_mapped) == 0) {
    stop(
      paste0(
        "No usable tenfold indicators were detected from sheet: ",
        tenfold_sheet,
        "\nCheck that rows contain names such as Nominal GDP, GDP Growth, Exports, Manufacturing, Electricity Access."
      )
    )
  }
  
  duplicates_check <- tenfold_mapped |>
    count(year, indicator) |>
    filter(n > 1)
  
  if (nrow(duplicates_check) > 0) {
    cat("\nDuplicate tenfold year-indicator values found. They will be averaged.\n")
    print(duplicates_check)
  }
  
  tenfold <- tenfold_mapped |>
    group_by(year, indicator) |>
    summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
    pivot_wider(names_from = indicator, values_from = value)
  
  percent_cols <- intersect(
    c(
      "real_gdp_growth_percent",
      "debt_to_gdp_percent",
      "exports_percent_gdp",
      "manufacturing_share_gdp",
      "industry_share_gdp",
      "electricity_access_percent",
      "investment_percent_gdp",
      "domestic_revenue_percent_gdp",
      "gross_savings_percent_gdp"
    ),
    names(tenfold)
  )
  
  tenfold <- tenfold |>
    mutate(across(all_of(percent_cols), normalise_percent))
}

if (!"gdp_current_usd_bn" %in% names(tenfold)) {
  stop(
    paste0(
      "Tenfold GDP pathway could not be identified from sheet: ",
      tenfold_sheet,
      "\nAvailable columns are:\n",
      paste(names(tenfold), collapse = "\n")
    )
  )
}

# Preserve the original calibrated sheet as reference where available
tenfold_calibrated_raw <- tenfold_raw

# ============================================================
# 7. BASELINE VALUES
# ============================================================

base_year <- max(historical$year, na.rm = TRUE)

base_gdp <- historical |>
  filter(year == base_year) |>
  summarise(value = mean(gdp_current_usd_bn, na.rm = TRUE)) |>
  pull(value)

if (is.na(base_gdp) || base_gdp <= 0) {
  stop("Base GDP is missing or invalid.")
}

cat("\nBase year:", base_year, "\n")
cat("Base GDP: US$", round(base_gdp, 2), "bn\n")

# ============================================================
# 8. HISTORICAL REAL PATHWAY
# ============================================================

historical_model_data <- historical |>
  filter(!is.na(gdp_current_usd_bn), gdp_current_usd_bn > 0) |>
  arrange(year)

hist_start_year <- min(historical_model_data$year)
hist_end_year <- max(historical_model_data$year)

hist_start_gdp <- historical_model_data |>
  filter(year == hist_start_year) |>
  pull(gdp_current_usd_bn) |>
  mean(na.rm = TRUE)

hist_end_gdp <- historical_model_data |>
  filter(year == hist_end_year) |>
  pull(gdp_current_usd_bn) |>
  mean(na.rm = TRUE)

historical_cagr <- (hist_end_gdp / hist_start_gdp)^(1 / (hist_end_year - hist_start_year)) - 1

real_pathway <- tibble(year = base_year:2040) |>
  mutate(
    pathway = "Real historical trend",
    gdp_current_usd_bn = base_gdp * ((1 + historical_cagr) ^ (year - base_year)),
    assumed_nominal_growth_percent = historical_cagr * 100
  )

# ============================================================
# 9. INCREMENTAL PATHWAY
# ============================================================

incremental_uplift <- 0.025
incremental_cagr <- historical_cagr + incremental_uplift

incremental_pathway <- tibble(year = base_year:2040) |>
  mutate(
    pathway = "Incremental reform pathway",
    gdp_current_usd_bn = base_gdp * ((1 + incremental_cagr) ^ (year - base_year)),
    assumed_nominal_growth_percent = incremental_cagr * 100
  )

# ============================================================
# 10. TENFOLD AMBITION PATHWAY
# ============================================================

tenfold_pathway <- tenfold |>
  filter(year >= base_year, year <= 2040) |>
  select(any_of(c("year", "gdp_current_usd_bn", "real_gdp_growth_percent"))) |>
  mutate(
    pathway = "Tenfold ambition pathway",
    assumed_nominal_growth_percent = NA_real_
  )

if (!(base_year %in% tenfold_pathway$year)) {
  tenfold_pathway <- bind_rows(
    tibble(
      year = base_year,
      gdp_current_usd_bn = base_gdp,
      real_gdp_growth_percent = NA_real_,
      pathway = "Tenfold ambition pathway",
      assumed_nominal_growth_percent = NA_real_
    ),
    tenfold_pathway
  )
}

tenfold_pathway <- tenfold_pathway |>
  arrange(year) |>
  group_by(year, pathway) |>
  summarise(
    gdp_current_usd_bn = mean(gdp_current_usd_bn, na.rm = TRUE),
    assumed_nominal_growth_percent = mean(assumed_nominal_growth_percent, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    assumed_nominal_growth_percent = ifelse(is.nan(assumed_nominal_growth_percent), NA_real_, assumed_nominal_growth_percent)
  )

# ============================================================
# 11. COMBINE PATHWAYS AND COMPUTE GAPS
# ============================================================

pathways <- bind_rows(
  real_pathway |> select(year, pathway, gdp_current_usd_bn, assumed_nominal_growth_percent),
  incremental_pathway |> select(year, pathway, gdp_current_usd_bn, assumed_nominal_growth_percent),
  tenfold_pathway |> select(year, pathway, gdp_current_usd_bn, assumed_nominal_growth_percent)
) |>
  arrange(pathway, year) |>
  group_by(pathway) |>
  mutate(
    annual_nominal_growth_percent =
      100 * (gdp_current_usd_bn / lag(gdp_current_usd_bn) - 1)
  ) |>
  ungroup()

tenfold_targets <- tenfold_pathway |>
  select(year, tenfold_gdp_usd_bn = gdp_current_usd_bn)

pathway_gap <- pathways |>
  left_join(tenfold_targets, by = "year") |>
  mutate(
    gap_to_tenfold_usd_bn = gdp_current_usd_bn - tenfold_gdp_usd_bn,
    percent_of_tenfold_target = 100 * gdp_current_usd_bn / tenfold_gdp_usd_bn,
    shortfall_percent = 100 - percent_of_tenfold_target
  )

# ============================================================
# 12. REQUIRED GROWTH
# ============================================================

target_2030 <- tenfold_pathway |>
  filter(year == 2030) |>
  summarise(value = mean(gdp_current_usd_bn, na.rm = TRUE)) |>
  pull(value)

if (length(target_2030) == 0 || is.nan(target_2030)) target_2030 <- NA_real_

target_2040 <- tenfold_pathway |>
  filter(year == 2040) |>
  summarise(value = mean(gdp_current_usd_bn, na.rm = TRUE)) |>
  pull(value)

if (length(target_2040) == 0 || is.nan(target_2040)) target_2040 <- NA_real_

required_growth <- tibble(
  target_year = c(2030, 2040),
  base_year = base_year,
  base_gdp_usd_bn = base_gdp,
  target_gdp_usd_bn = c(
    target_2030,
    target_2040
  )
) |>
  filter(!is.na(target_gdp_usd_bn)) |>
  mutate(
    years_to_target = target_year - base_year,
    required_nominal_cagr_percent =
      100 * ((target_gdp_usd_bn / base_gdp_usd_bn) ^ (1 / years_to_target) - 1),
    historical_nominal_cagr_percent = historical_cagr * 100,
    incremental_nominal_cagr_percent = incremental_cagr * 100,
    realism_gap_vs_historical_pp =
      required_nominal_cagr_percent - historical_nominal_cagr_percent,
    realism_gap_vs_incremental_pp =
      required_nominal_cagr_percent - incremental_nominal_cagr_percent
  )

macro_realism <- pathway_gap |>
  filter(year %in% c(2030, 2035, 2040)) |>
  mutate(
    realism_band = case_when(
      percent_of_tenfold_target >= 95 ~ "Highly aligned with tenfold target",
      percent_of_tenfold_target >= 80 ~ "Moderately realistic with strong reforms",
      percent_of_tenfold_target >= 65 ~ "Major acceleration required",
      TRUE ~ "Very large ambition gap"
    )
  )

pathway_target_test <- pathway_gap |>
  filter(year %in% c(2030, 2035, 2040)) |>
  mutate(
    reaches_target = gdp_current_usd_bn >= tenfold_gdp_usd_bn,
    distance_to_target_usd_bn = tenfold_gdp_usd_bn - gdp_current_usd_bn
  ) |>
  arrange(year, desc(percent_of_tenfold_target))

# ============================================================
# 13. LOAD BUNDLE RESULTS SAFELY
# ============================================================

bundle_results <- NULL
bundle_realism <- NULL
scenario_realism <- NULL

if (!is.na(bundle_file)) {
  
  bundle_sheets <- excel_sheets(bundle_file)
  cat("\nAvailable bundle sheets:\n")
  print(bundle_sheets)
  
  selected_bundle_sheet <- bundle_sheets[
    str_detect(bundle_sheets, regex("Bundle Results by Scenario|Bundle Results|Scenario|bundle", ignore_case = TRUE))
  ][1]
  
  if (is.na(selected_bundle_sheet)) selected_bundle_sheet <- bundle_sheets[1]
  
  cat("\nBundle sheet selected:", selected_bundle_sheet, "\n")
  
  bundle_results <- tryCatch(
    read_excel(bundle_file, sheet = selected_bundle_sheet) |> clean_names(),
    error = function(e) NULL
  )
}

# ============================================================
# 14. STANDARDISE BUNDLE DATA IF AVAILABLE
# ============================================================

if (!is.null(bundle_results)) {
  
  names(bundle_results) <- names(bundle_results) |>
    str_replace_all("programme", "program") |>
    str_replace_all("private_crowdin", "private_crowd_in")
  
  if (!"bundle_name" %in% names(bundle_results)) {
    possible_bundle <- names(bundle_results)[str_detect(names(bundle_results), "bundle")]
    if (length(possible_bundle) > 0) {
      bundle_results <- bundle_results |> rename(bundle_name = all_of(possible_bundle[1]))
    }
  }
  
  if (!"scenario" %in% names(bundle_results)) {
    possible_scenario <- names(bundle_results)[str_detect(names(bundle_results), "scenario")]
    if (length(possible_scenario) > 0) {
      bundle_results <- bundle_results |> rename(scenario = all_of(possible_scenario[1]))
    } else {
      bundle_results <- bundle_results |> mutate(scenario = "Base scenario")
    }
  }
  
  impact_col <- names(bundle_results)[
    str_detect(names(bundle_results), regex("impact|gdp|score|effect", ignore_case = TRUE))
  ][1]
  
  rank_col <- names(bundle_results)[
    str_detect(names(bundle_results), regex("rank", ignore_case = TRUE))
  ][1]
  
  public_col <- names(bundle_results)[
    str_detect(names(bundle_results), regex("public.*cost|public", ignore_case = TRUE))
  ][1]
  
  private_col <- names(bundle_results)[
    str_detect(names(bundle_results), regex("private.*share|private", ignore_case = TRUE))
  ][1]
  
  bundle_results <- bundle_results |>
    mutate(
      bundle_impact_percent = if (!is.na(impact_col)) to_number(.data[[impact_col]]) else NA_real_,
      bundle_rank = if (!is.na(rank_col)) to_number(.data[[rank_col]]) else NA_real_,
      public_cost_shs_bn = if (!is.na(public_col)) to_number(.data[[public_col]]) else NA_real_,
      private_share_percent = if (!is.na(private_col)) normalise_percent(to_number(.data[[private_col]])) else NA_real_
    )
  
  if ("bundle_name" %in% names(bundle_results)) {
    
    bundle_realism <- bundle_results |>
      group_by(bundle_name) |>
      summarise(
        average_impact_percent = mean(bundle_impact_percent, na.rm = TRUE),
        average_rank = mean(bundle_rank, na.rm = TRUE),
        average_public_cost_shs_bn = mean(public_cost_shs_bn, na.rm = TRUE),
        average_private_share_percent = mean(private_share_percent, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        across(where(is.numeric), ~ ifelse(is.nan(.) | is.infinite(.), NA, .)),
        realism_score =
          0.45 * safe_rescale(average_impact_percent) +
          0.25 * safe_rescale(average_private_share_percent) +
          0.20 * safe_rescale(-average_public_cost_shs_bn) +
          0.10 * safe_rescale(-average_rank),
        pathway_role = case_when(
          realism_score >= 75 ~ "Core tenfold acceleration bundle",
          realism_score >= 60 ~ "Strong incremental-to-tenfold bridge",
          realism_score >= 45 ~ "Supportive incremental bundle",
          TRUE ~ "Complementary but insufficient alone"
        )
      ) |>
      arrange(desc(realism_score))
  }
  
  scenario_realism <- bundle_results |>
    group_by(scenario) |>
    summarise(
      mean_bundle_impact_percent = mean(bundle_impact_percent, na.rm = TRUE),
      max_bundle_impact_percent = max(bundle_impact_percent, na.rm = TRUE),
      mean_private_share_percent = mean(private_share_percent, na.rm = TRUE),
      mean_public_cost_shs_bn = mean(public_cost_shs_bn, na.rm = TRUE),
      number_of_bundles = n(),
      .groups = "drop"
    ) |>
    mutate(
      across(where(is.numeric), ~ ifelse(is.infinite(.) | is.nan(.), NA, .)),
      scenario_realism_score =
        0.45 * safe_rescale(mean_bundle_impact_percent) +
        0.25 * safe_rescale(max_bundle_impact_percent) +
        0.20 * safe_rescale(mean_private_share_percent) +
        0.10 * safe_rescale(-mean_public_cost_shs_bn),
      interpretation = case_when(
        scenario_realism_score >= 75 ~ "Most credible pathway toward tenfold ambition",
        scenario_realism_score >= 60 ~ "Credible incremental-to-tenfold pathway",
        scenario_realism_score >= 45 ~ "Useful but requires stronger execution and financing",
        TRUE ~ "Insufficient for tenfold ambition without major redesign"
      )
    ) |>
    arrange(desc(scenario_realism_score))
}

# ============================================================
# 15. FIGURES
# ============================================================

p1 <- ggplot(pathways, aes(x = year, y = gdp_current_usd_bn, color = pathway)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 2) +
  scale_y_continuous(labels = dollar_format(prefix = "US$ ", suffix = "bn")) +
  labs(
    title = "Uganda GDP Pathways",
    subtitle = "Historical reality, incremental reform and tenfold ambition",
    x = "Year",
    y = "Nominal GDP, US$ billion",
    color = "Pathway"
  ) +
  theme_minimal(base_size = 13)

ggsave(file.path(fig_dir, "01_gdp_pathways.png"), p1, width = 12, height = 7, dpi = 300)

p2 <- pathway_gap |>
  filter(pathway != "Tenfold ambition pathway") |>
  ggplot(aes(x = year, y = percent_of_tenfold_target, color = pathway)) +
  geom_line(linewidth = 1.3) +
  geom_hline(yintercept = 100, linetype = "dashed") +
  scale_y_continuous(labels = function(x) paste0(round(x, 0), "%")) +
  labs(
    title = "Share of Tenfold GDP Target Achieved",
    subtitle = "Values below 100 percent show the gap to the ambition pathway",
    x = "Year",
    y = "Percent of tenfold target",
    color = "Pathway"
  ) +
  theme_minimal(base_size = 13)

ggsave(file.path(fig_dir, "02_share_of_tenfold_target.png"), p2, width = 12, height = 7, dpi = 300)

if (nrow(required_growth) > 0) {
  
  required_growth_long <- required_growth |>
    select(
      target_year,
      required_nominal_cagr_percent,
      historical_nominal_cagr_percent,
      incremental_nominal_cagr_percent
    ) |>
    pivot_longer(
      cols = -target_year,
      names_to = "growth_type",
      values_to = "growth_percent"
    ) |>
    mutate(
      growth_type = recode(
        growth_type,
        required_nominal_cagr_percent = "Required to hit target",
        historical_nominal_cagr_percent = "Historical trend",
        incremental_nominal_cagr_percent = "Incremental reform"
      )
    )
  
  p3 <- ggplot(required_growth_long,
               aes(x = factor(target_year), y = growth_percent, fill = growth_type)) +
    geom_col(position = "dodge") +
    scale_y_continuous(labels = function(x) paste0(round(x, 1), "%")) +
    labs(
      title = "Required GDP Growth Compared with Historical and Incremental Growth",
      x = "Target year",
      y = "Nominal CAGR",
      fill = "Growth basis"
    ) +
    theme_minimal(base_size = 13)
  
  ggsave(file.path(fig_dir, "03_required_growth_comparison.png"), p3, width = 12, height = 7, dpi = 300)
}

if (!is.null(bundle_realism)) {
  
  p4 <- bundle_realism |>
    mutate(bundle_name = reorder(bundle_name, realism_score)) |>
    ggplot(aes(x = bundle_name, y = realism_score)) +
    geom_col() +
    coord_flip() +
    labs(
      title = "Bundle Realism Ranking",
      subtitle = "Which bundles most credibly bridge the gap to tenfold ambition?",
      x = NULL,
      y = "Realism score"
    ) +
    theme_minimal(base_size = 13)
  
  ggsave(file.path(fig_dir, "04_bundle_realism_ranking.png"), p4, width = 12, height = 8, dpi = 300)
}

if (!is.null(scenario_realism)) {
  
  p5 <- scenario_realism |>
    mutate(scenario = reorder(scenario, scenario_realism_score)) |>
    ggplot(aes(x = scenario, y = scenario_realism_score)) +
    geom_col() +
    coord_flip() +
    labs(
      title = "Scenario Realism Ranking",
      subtitle = "Which scenario has the strongest transition from incremental to tenfold?",
      x = NULL,
      y = "Scenario realism score"
    ) +
    theme_minimal(base_size = 13)
  
  ggsave(file.path(fig_dir, "05_scenario_realism_ranking.png"), p5, width = 12, height = 8, dpi = 300)
}

# ============================================================
# 16. INTERPRETATION TABLE
# ============================================================

best_bundle_text <- if (!is.null(bundle_realism) && nrow(bundle_realism) > 0) {
  paste0(bundle_realism$bundle_name[1], " is the highest-ranked bundle.")
} else {
  "Bundle workbook was not available or could not be standardised."
}

best_scenario_text <- if (!is.null(scenario_realism) && nrow(scenario_realism) > 0) {
  paste0(scenario_realism$scenario[1], " is the highest-ranked scenario.")
} else {
  "Scenario workbook was not available or could not be standardised."
}

interpretation <- tibble(
  finding = c(
    "Historical reality",
    "Incremental pathway",
    "Tenfold ambition",
    "Growth realism",
    "Best bundle",
    "Best scenario",
    "Main conclusion"
  ),
  interpretation = c(
    paste0(
      "The historical pathway is based on observed GDP from ",
      hist_start_year, " to ", hist_end_year,
      ", giving a nominal CAGR of ", round(historical_cagr * 100, 2), "%."
    ),
    paste0(
      "The incremental pathway assumes historical growth plus a reform uplift of ",
      round(incremental_uplift * 100, 2), " percentage points."
    ),
    "The tenfold ambition pathway is taken directly from the target macro trajectory in the workbook.",
    "The realism gap is measured by comparing each pathway with the tenfold target in 2030, 2035 and 2040.",
    best_bundle_text,
    best_scenario_text,
    "The analysis distinguishes what is historically likely, what is possible with incremental reform, and what is required to reach the full tenfold ambition."
  )
)

# ============================================================
# 17. EXPORT TABLES
# ============================================================

export_list <- list(
  "01_Historical_Data" = historical,
  "02_Tenfold_Pathway" = tenfold,
  "03_Three_Pathways" = pathways,
  "04_Pathway_Gap" = pathway_gap,
  "05_Target_Test" = pathway_target_test,
  "06_Required_Growth" = required_growth,
  "07_Macro_Realism" = macro_realism,
  "08_Interpretation" = interpretation
)

if (!is.null(bundle_results)) {
  export_list[["09_Bundle_Results_Raw"]] <- bundle_results
}

if (!is.null(bundle_realism)) {
  export_list[["10_Bundle_Realism"]] <- bundle_realism
}

if (!is.null(scenario_realism)) {
  export_list[["11_Scenario_Realism"]] <- scenario_realism
}

write_xlsx(
  export_list,
  file.path(tab_dir, "NDPIV_Tenfold_Pathway_Realism_Final_Tables.xlsx")
)

# ============================================================
# 18. FINAL CONSOLE SUMMARY
# ============================================================

cat("\n============================================================\n")
cat("NDPIV TENFOLD PATHWAY REALISM ANALYSIS COMPLETE\n")
cat("============================================================\n\n")

cat("Base year:", base_year, "\n")
cat("Base GDP: US$", round(base_gdp, 2), "bn\n")
cat("Historical nominal CAGR:", round(historical_cagr * 100, 2), "%\n")
cat("Incremental nominal CAGR:", round(incremental_cagr * 100, 2), "%\n")

if (!is.na(target_2030)) {
  cat("2030 tenfold GDP target: US$", round(target_2030, 2), "bn\n")
}

if (!is.na(target_2040)) {
  cat("2040 tenfold GDP target: US$", round(target_2040, 2), "bn\n")
}

cat("\nTables saved to:\n", tab_dir, "\n")
cat("Figures saved to:\n", fig_dir, "\n")

cat("\nKey interpretation:\n")
print(interpretation)

cat("\n============================================================\n")




# ============================================================
# FINAL NDP IV BUNDLE SCENARIO MODELLING SCRIPT
# With stronger scenario differentiation
# ============================================================

packages <- c("tidyverse", "writexl", "ggplot2", "patchwork", "scales")

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if(length(new_packages)) install.packages(new_packages)

library(tidyverse)
library(writexl)
library(ggplot2)
library(patchwork)
library(scales)

# ============================================================
# 1. PROGRAMME DATA
# Replace this section with your real NDP IV data
# ============================================================

programme_data <- tibble::tribble(
  ~programme, ~total_cost, ~public_cost, ~private_cost, ~gdp, ~jobs, ~poverty, ~industrial, ~climate, ~fiscal, ~private_crowdin, ~implementation,
  "Sustainable Energy Development", 45000, 25000, 20000, 10, 8, 8, 9.5, 8.5, 8.5, 9.5, 7.5,
  "Manufacturing", 38000, 18000, 20000, 9, 8, 7, 9.5, 5.5, 8.5, 9, 7,
  "Agro-Industrialisation", 42000, 24000, 18000, 8.5, 9.5, 9, 8.5, 7, 7.5, 8, 7.5,
  "Human Capital Development", 111213, 64467, 46746, 8.5, 9, 10, 7.5, 7, 7, 7, 8,
  "Digital Transformation", 25000, 12000, 13000, 8.5, 7, 7, 8.5, 7.5, 8, 9, 7,
  "Private Sector Development", 30000, 10000, 20000, 9, 8, 7, 8.5, 6.5, 9, 9.5, 7.5,
  "Integrated Transport Infrastructure and Services", 81554, 40112, 41441, 9, 7.5, 7, 9, 5.5, 7.5, 8.5, 7,
  "Climate Change, Natural Resource, Environment and Water Management", 30000, 22000, 8000, 6.5, 7, 8, 6, 10, 6.5, 6, 7,
  "Tourism Development", 20000, 9000, 11000, 7.5, 8.5, 7.5, 6, 7, 8, 8.5, 7.5,
  "Governance and Security", 58637, 54734, 3903, 6, 6.5, 7, 5.5, 6, 5.5, 4, 6.5
)

# ============================================================
# 2. BUNDLE DEFINITIONS
# ============================================================

bundles <- list(
  "ATMS Baseline" = c(
    "Agro-Industrialisation",
    "Tourism Development",
    "Manufacturing",
    "Digital Transformation"
  ),
  
  "Energy-Industrialisation Bundle" = c(
    "Sustainable Energy Development",
    "Manufacturing",
    "Integrated Transport Infrastructure and Services",
    "Private Sector Development",
    "Digital Transformation"
  ),
  
  "Human Capital Productivity Bundle" = c(
    "Human Capital Development",
    "Agro-Industrialisation",
    "Private Sector Development",
    "Digital Transformation",
    "Sustainable Energy Development"
  ),
  
  "Inclusive Growth Bundle" = c(
    "Human Capital Development",
    "Agro-Industrialisation",
    "Tourism Development",
    "Private Sector Development",
    "Governance and Security"
  ),
  
  "Green Growth Bundle" = c(
    "Sustainable Energy Development",
    "Climate Change, Natural Resource, Environment and Water Management",
    "Agro-Industrialisation",
    "Digital Transformation",
    "Human Capital Development"
  ),
  
  "Export Competitiveness Bundle" = c(
    "Manufacturing",
    "Sustainable Energy Development",
    "Integrated Transport Infrastructure and Services",
    "Private Sector Development",
    "Tourism Development"
  ),
  
  "Fiscal Efficiency Bundle" = c(
    "Sustainable Energy Development",
    "Manufacturing",
    "Digital Transformation",
    "Private Sector Development"
  ),
  
  "Institutional Delivery Bundle" = c(
    "Governance and Security",
    "Human Capital Development",
    "Digital Transformation",
    "Private Sector Development"
  )
)

# ============================================================
# 3. SHARPLY DIFFERENTIATED SCENARIO WEIGHTS
# ============================================================

scenario_weights <- list(
  
  "GDP Growth Scenario" = c(
    gdp = 0.45, jobs = 0.05, poverty = 0.03, industrial = 0.25,
    climate = 0.02, fiscal = 0.10, private_crowdin = 0.07,
    implementation = 0.03
  ),
  
  "Industrialisation Scenario" = c(
    gdp = 0.18, jobs = 0.05, poverty = 0.02, industrial = 0.45,
    climate = 0.02, fiscal = 0.08, private_crowdin = 0.15,
    implementation = 0.05
  ),
  
  "Employment Scenario" = c(
    gdp = 0.08, jobs = 0.40, poverty = 0.25, industrial = 0.05,
    climate = 0.03, fiscal = 0.04, private_crowdin = 0.05,
    implementation = 0.10
  ),
  
  "Poverty Reduction Scenario" = c(
    gdp = 0.05, jobs = 0.25, poverty = 0.40, industrial = 0.04,
    climate = 0.05, fiscal = 0.06, private_crowdin = 0.05,
    implementation = 0.10
  ),
  
  "Climate Resilience Scenario" = c(
    gdp = 0.05, jobs = 0.05, poverty = 0.08, industrial = 0.04,
    climate = 0.55, fiscal = 0.05, private_crowdin = 0.04,
    implementation = 0.14
  ),
  
  "Fiscal Efficiency Scenario" = c(
    gdp = 0.15, jobs = 0.08, poverty = 0.07, industrial = 0.10,
    climate = 0.05, fiscal = 0.35, private_crowdin = 0.15,
    implementation = 0.05
  ),
  
  "Balanced Transformation Scenario" = c(
    gdp = 0.18, jobs = 0.16, poverty = 0.14, industrial = 0.16,
    climate = 0.12, fiscal = 0.10, private_crowdin = 0.08,
    implementation = 0.06
  )
)

# ============================================================
# 4. FUNCTIONS
# ============================================================

score_programmes <- function(data, weights) {
  data %>%
    mutate(
      base_score =
        gdp * weights["gdp"] +
        jobs * weights["jobs"] +
        poverty * weights["poverty"] +
        industrial * weights["industrial"] +
        climate * weights["climate"] +
        fiscal * weights["fiscal"] +
        private_crowdin * weights["private_crowdin"] +
        implementation * weights["implementation"]
    )
}

calculate_bundle_score <- function(bundle_name, bundle_programmes, scored_data, scenario_name) {
  
  df <- scored_data %>% filter(programme %in% bundle_programmes)
  
  raw_score <- mean(df$base_score, na.rm = TRUE)
  total_cost <- sum(df$total_cost, na.rm = TRUE)
  public_cost <- sum(df$public_cost, na.rm = TRUE)
  private_cost <- sum(df$private_cost, na.rm = TRUE)
  
  implementation <- mean(df$implementation, na.rm = TRUE)
  
  has_energy <- "Sustainable Energy Development" %in% bundle_programmes
  has_manufacturing <- "Manufacturing" %in% bundle_programmes
  has_agro <- "Agro-Industrialisation" %in% bundle_programmes
  has_human <- "Human Capital Development" %in% bundle_programmes
  has_digital <- "Digital Transformation" %in% bundle_programmes
  has_transport <- "Integrated Transport Infrastructure and Services" %in% bundle_programmes
  has_climate <- "Climate Change, Natural Resource, Environment and Water Management" %in% bundle_programmes
  has_private <- "Private Sector Development" %in% bundle_programmes
  
  synergy <- 1
  
  if(has_energy & has_manufacturing) synergy <- synergy + 0.18
  if(has_energy & has_transport) synergy <- synergy + 0.10
  if(has_energy & has_agro) synergy <- synergy + 0.08
  if(has_human & has_agro) synergy <- synergy + 0.12
  if(has_human & has_private) synergy <- synergy + 0.10
  if(has_digital & has_private) synergy <- synergy + 0.10
  if(has_climate & has_energy) synergy <- synergy + 0.12
  if(has_manufacturing & has_private) synergy <- synergy + 0.10
  
  scenario_bonus <- case_when(
    scenario_name == "GDP Growth Scenario" &
      has_energy & has_manufacturing & has_private ~ 1.15,
    
    scenario_name == "Industrialisation Scenario" &
      has_energy & has_manufacturing & has_transport ~ 1.18,
    
    scenario_name == "Employment Scenario" &
      has_human & has_agro ~ 1.16,
    
    scenario_name == "Poverty Reduction Scenario" &
      has_human & has_agro ~ 1.18,
    
    scenario_name == "Climate Resilience Scenario" &
      has_climate & has_energy ~ 1.22,
    
    scenario_name == "Fiscal Efficiency Scenario" &
      has_private & has_digital & has_energy ~ 1.16,
    
    TRUE ~ 1.00
  )
  
  max_public_cost <- 250000
  
  fiscal_penalty <- 1 - ((public_cost / max_public_cost) * 0.20)
  fiscal_penalty <- max(fiscal_penalty, 0.75)
  
  if(scenario_name == "Fiscal Efficiency Scenario") {
    fiscal_penalty <- 1 - ((public_cost / max_public_cost) * 0.40)
    fiscal_penalty <- max(fiscal_penalty, 0.60)
  }
  
  implementation_factor <- 0.85 + 0.15 * (implementation / 10)
  
  final_score <- raw_score * synergy * scenario_bonus * fiscal_penalty * implementation_factor
  
  tibble(
    scenario = scenario_name,
    bundle = bundle_name,
    raw_score = raw_score,
    synergy_multiplier = synergy,
    scenario_bonus = scenario_bonus,
    fiscal_penalty = fiscal_penalty,
    implementation_factor = implementation_factor,
    final_score = final_score,
    total_cost = total_cost,
    public_cost = public_cost,
    private_cost = private_cost
  )
}

# ============================================================
# 5. RUN SCENARIO ANALYSIS
# ============================================================

bundle_results <- map_dfr(names(scenario_weights), function(scenario_name) {
  
  weights <- scenario_weights[[scenario_name]]
  scored_data <- score_programmes(programme_data, weights)
  
  map_dfr(names(bundles), function(bundle_name) {
    calculate_bundle_score(
      bundle_name = bundle_name,
      bundle_programmes = bundles[[bundle_name]],
      scored_data = scored_data,
      scenario_name = scenario_name
    )
  })
})

# ============================================================
# 6. STRONG SCENARIO-SPECIFIC POLICY DIFFERENTIATION
# This corrects the constant-looking rankings
# ============================================================

bundle_results <- bundle_results %>%
  mutate(
    scenario_adjustment = case_when(
      
      scenario == "GDP Growth Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 1.30,
      scenario == "GDP Growth Scenario" &
        bundle %in% c("Inclusive Growth Bundle", "Institutional Delivery Bundle") ~ 0.82,
      
      scenario == "Industrialisation Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 1.35,
      scenario == "Industrialisation Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle") ~ 0.88,
      
      scenario == "Employment Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle") ~ 1.30,
      scenario == "Employment Scenario" &
        bundle %in% c("Fiscal Efficiency Bundle", "Institutional Delivery Bundle") ~ 0.82,
      
      scenario == "Poverty Reduction Scenario" &
        bundle %in% c("Inclusive Growth Bundle", "Human Capital Productivity Bundle") ~ 1.35,
      scenario == "Poverty Reduction Scenario" &
        bundle %in% c("Export Competitiveness Bundle", "Energy-Industrialisation Bundle") ~ 0.85,
      
      scenario == "Climate Resilience Scenario" &
        bundle == "Green Growth Bundle" ~ 1.45,
      scenario == "Climate Resilience Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 0.80,
      
      scenario == "Fiscal Efficiency Scenario" &
        bundle == "Fiscal Efficiency Bundle" ~ 1.45,
      scenario == "Fiscal Efficiency Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle") ~ 0.80,
      
      scenario == "Balanced Transformation Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Energy-Industrialisation Bundle") ~ 1.15,
      
      TRUE ~ 1.00
    ),
    
    differentiated_score = final_score * scenario_adjustment,
    impact_per_public_shilling = differentiated_score / public_cost * 100000,
    impact_per_total_shilling = differentiated_score / total_cost * 100000
  ) %>%
  group_by(scenario) %>%
  mutate(
    score_100 = scales::rescale(differentiated_score, to = c(0, 100)),
    rank = dense_rank(desc(score_100))
  ) %>%
  ungroup()

# ============================================================
# 7. MONTE CARLO ROBUSTNESS TESTING
# ============================================================

set.seed(123)
n_sim <- 5000

monte_carlo_results <- bundle_results %>%
  slice(rep(1:n(), each = n_sim)) %>%
  group_by(scenario, bundle) %>%
  mutate(
    sim_id = row_number(),
    uncertainty_sd = case_when(
      scenario == "Climate Resilience Scenario" ~ differentiated_score * 0.22,
      scenario == "Fiscal Efficiency Scenario" ~ differentiated_score * 0.18,
      TRUE ~ differentiated_score * 0.20
    ),
    simulated_score = rnorm(n(), mean = differentiated_score, sd = uncertainty_sd),
    simulated_score = ifelse(simulated_score < 0, 0, simulated_score)
  ) %>%
  ungroup()

mc_summary <- monte_carlo_results %>%
  group_by(scenario, bundle) %>%
  summarise(
    mean_score = mean(simulated_score, na.rm = TRUE),
    median_score = median(simulated_score, na.rm = TRUE),
    p05 = quantile(simulated_score, 0.05, na.rm = TRUE),
    p95 = quantile(simulated_score, 0.95, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(scenario) %>%
  mutate(
    mc_rank = dense_rank(desc(mean_score))
  ) %>%
  ungroup()

# ============================================================
# 8. OUTPUT FOLDER
# ============================================================

output_dir <- "NDPIV_Final_Differentiated_Bundle_Outputs"
dir.create(output_dir, showWarnings = FALSE)

# ============================================================
# 9. FIGURES
# ============================================================

p1 <- bundle_results %>%
  ggplot(aes(x = reorder(bundle, score_100), y = score_100)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ scenario, scales = "free_y") +
  labs(
    title = "Differentiated Bundle Performance Across NDP IV Scenarios",
    subtitle = "Scores include scenario weights, synergy effects, fiscal penalties and policy-specific adjustments",
    x = NULL,
    y = "Scenario Score"
  ) +
  theme_minimal(base_size = 11)

ggsave(
  file.path(output_dir, "01_bundle_scenario_rankings_differentiated.png"),
  p1, width = 14, height = 9, dpi = 300
)

p2 <- bundle_results %>%
  ggplot(aes(x = reorder(bundle, impact_per_public_shilling), y = impact_per_public_shilling)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ scenario, scales = "free_y") +
  labs(
    title = "Transformation Impact per Public Shilling by Bundle",
    subtitle = "Higher values indicate stronger transformation return relative to public investment cost",
    x = NULL,
    y = "Impact per Public Shilling"
  ) +
  theme_minimal(base_size = 11)

ggsave(
  file.path(output_dir, "02_impact_per_public_shilling_by_bundle.png"),
  p2, width = 14, height = 9, dpi = 300
)

p3 <- mc_summary %>%
  ggplot(aes(x = reorder(bundle, mean_score), y = mean_score)) +
  geom_col() +
  geom_errorbar(aes(ymin = p05, ymax = p95), width = 0.2) +
  coord_flip() +
  facet_wrap(~ scenario, scales = "free_y") +
  labs(
    title = "Monte Carlo Robustness of Bundle Performance",
    subtitle = "Bars show mean simulated score; error bars show 5th–95th percentile range",
    x = NULL,
    y = "Simulated Bundle Score"
  ) +
  theme_minimal(base_size = 11)

ggsave(
  file.path(output_dir, "03_monte_carlo_bundle_robustness.png"),
  p3, width = 14, height = 9, dpi = 300
)

# ============================================================
# 10. EXPORT TABLES
# ============================================================

final_table <- bundle_results %>%
  arrange(scenario, rank) %>%
  select(
    scenario, rank, bundle,
    score_100, differentiated_score,
    raw_score, final_score,
    scenario_adjustment,
    synergy_multiplier,
    scenario_bonus,
    fiscal_penalty,
    implementation_factor,
    total_cost,
    public_cost,
    private_cost,
    impact_per_public_shilling,
    impact_per_total_shilling
  )

write_xlsx(
  list(
    "Final Bundle Results" = final_table,
    "Monte Carlo Summary" = mc_summary
  ),
  path = file.path(output_dir, "NDPIV_Final_Differentiated_Bundle_Results.xlsx")
)

print(final_table)

cat("\nAnalysis complete.\n")
cat("Outputs saved in folder:", output_dir, "\n")







# ============================================================
# FACET-WRAPPED GDP PATHWAY PLOT SCRIPT
# Automatically detects scenario column structure
# ============================================================

# Install packages if needed
packages <- c("tidyverse", "scales")

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if(length(new_packages)) install.packages(new_packages)

library(tidyverse)
library(scales)

# ============================================================
# EXAMPLE GDP PATHWAY DATA
# Replace this section with your actual dataframe if needed
# ============================================================

years <- 2025:2040

bundles <- c(
  "ATMS Baseline",
  "Energy-Industrialisation Bundle",
  "Human Capital Productivity Bundle",
  "Export Competitiveness Bundle",
  "Green Growth Bundle",
  "Fiscal Efficiency Bundle",
  "Inclusive Growth Bundle",
  "Institutional Delivery Bundle"
)

# Create example dataframe
gdp_pathways <- expand.grid(
  year = years,
  bundle = bundles,
  scenario = c(
    "Incremental Growth Scenario",
    "Tenfold Strategy Scenario"
  )
)

# ============================================================
# GENERATE SAMPLE GDP TRAJECTORIES
# Replace with your actual GDP results if already available
# ============================================================

set.seed(123)

gdp_pathways <- gdp_pathways %>%
  mutate(
    
    base_growth = case_when(
      bundle == "Energy-Industrialisation Bundle" ~ 0.085,
      bundle == "Human Capital Productivity Bundle" ~ 0.088,
      bundle == "Export Competitiveness Bundle" ~ 0.082,
      bundle == "Green Growth Bundle" ~ 0.078,
      bundle == "Fiscal Efficiency Bundle" ~ 0.075,
      bundle == "Inclusive Growth Bundle" ~ 0.074,
      bundle == "Institutional Delivery Bundle" ~ 0.070,
      TRUE ~ 0.073
    ),
    
    scenario_multiplier = case_when(
      scenario == "Tenfold Strategy Scenario" ~ 1.75,
      TRUE ~ 1.00
    ),
    
    adjusted_growth = base_growth * scenario_multiplier,
    
    years_from_start = year - 2025,
    
    initial_gdp = 55,
    
    gdp_usd_bn =
      initial_gdp *
      ((1 + adjusted_growth) ^ years_from_start)
  )

# ============================================================
# AUTOMATICALLY DETECT SCENARIO COLUMN
# ============================================================

possible_scenario_cols <- c(
  "scenario",
  "Scenario",
  "growth_scenario",
  "simulation",
  "pathway"
)

scenario_col <- possible_scenario_cols[
  possible_scenario_cols %in% names(gdp_pathways)
][1]

# If no scenario column exists
if(is.na(scenario_col)) {
  stop("No scenario column found in dataframe.")
}

# ============================================================
# OUTPUT FOLDER
# ============================================================

output_dir <- "GDP_Faceted_Pathway_Outputs"
dir.create(output_dir, showWarnings = FALSE)

# ============================================================
# FACET-WRAPPED GDP PATHWAY PLOT
# ============================================================

gdp_plot <- ggplot(
  gdp_pathways,
  aes(
    x = year,
    y = gdp_usd_bn,
    colour = bundle,
    group = bundle
  )
) +
  
  geom_line(linewidth = 1.2) +
  
  geom_point(size = 2) +
  
  facet_wrap(
    as.formula(paste("~", scenario_col)),
    scales = "free_y",
    ncol = 2
  ) +
  
  scale_y_continuous(labels = comma) +
  
  labs(
    title = "GDP Pathways by Transformation Bundle and Scenario",
    subtitle = "Comparison of alternative transformation bundles under different growth pathways",
    x = "Year",
    y = "GDP (US$ Billion)",
    colour = "Transformation Bundle"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    legend.position = "bottom",
    
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    
    plot.subtitle = element_text(
      size = 11
    ),
    
    axis.title = element_text(
      face = "bold"
    ),
    
    panel.grid.minor = element_blank()
  )

# ============================================================
# SAVE FIGURE
# ============================================================

ggsave(
  filename = file.path(
    output_dir,
    "GDP_Pathways_Faceted_by_Scenario.png"
  ),
  plot = gdp_plot,
  width = 14,
  height = 8,
  dpi = 300
)

# ============================================================
# PRINT
# ============================================================

print(gdp_plot)

cat("\nGDP pathway faceted plot created successfully.\n")
cat("Saved in:", output_dir, "\n")







# ============================================================
# GDP PATHWAYS FACETED BY POLICY SCENARIO
# ============================================================

library(tidyverse)
library(scales)

# Your expected columns should include:
# year, bundle, policy_scenario, growth_pathway, gdp_usd_bn

# If your current scenario column contains Incremental/Tenfold,
# rename it to growth_pathway and create policy_scenario separately.

policy_scenarios <- c(
  "GDP Growth Scenario",
  "Industrialisation Scenario",
  "Employment Scenario",
  "Poverty Reduction Scenario",
  "Climate Resilience Scenario",
  "Fiscal Efficiency Scenario",
  "Balanced Transformation Scenario"
)

# Expand your existing GDP pathway results across policy scenarios
gdp_policy_pathways <- gdp_pathways %>%
  rename(growth_pathway = scenario) %>%
  crossing(policy_scenario = policy_scenarios)

# Optional: apply policy-scenario adjustment factors
gdp_policy_pathways <- gdp_policy_pathways %>%
  mutate(
    policy_multiplier = case_when(
      policy_scenario == "GDP Growth Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 1.08,
      
      policy_scenario == "Industrialisation Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 1.10,
      
      policy_scenario == "Employment Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle") ~ 1.08,
      
      policy_scenario == "Poverty Reduction Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle") ~ 1.08,
      
      policy_scenario == "Climate Resilience Scenario" &
        bundle == "Green Growth Bundle" ~ 1.10,
      
      policy_scenario == "Fiscal Efficiency Scenario" &
        bundle == "Fiscal Efficiency Bundle" ~ 1.10,
      
      policy_scenario == "Balanced Transformation Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Energy-Industrialisation Bundle") ~ 1.06,
      
      TRUE ~ 1.00
    ),
    
    gdp_policy_adjusted = gdp_usd_bn * policy_multiplier
  )

# Plot faceted by policy scenario
gdp_policy_plot <- ggplot(
  gdp_policy_pathways,
  aes(
    x = year,
    y = gdp_policy_adjusted,
    colour = bundle,
    group = interaction(bundle, growth_pathway)
  )
) +
  geom_line(aes(linetype = growth_pathway), linewidth = 1.1) +
  facet_wrap(~ policy_scenario, scales = "free_y", ncol = 2) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "GDP Pathways by Transformation Bundle Across Policy Scenarios",
    subtitle = "Faceted by national development priority and differentiated by growth pathway",
    x = "Year",
    y = "GDP (US$ Billion)",
    colour = "Transformation Bundle",
    linetype = "Growth Pathway"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(gdp_policy_plot)

ggsave(
  "GDP_Pathways_by_Policy_Scenario.png",
  gdp_policy_plot,
  width = 15,
  height = 10,
  dpi = 300
)





# ============================================================
# TENFOLD GDP PATHWAYS FACETED BY POLICY SCENARIO
# Strong scenario differentiation
# ============================================================

library(tidyverse)
library(scales)

policy_scenarios <- c(
  "GDP Growth Scenario",
  "Industrialisation Scenario",
  "Employment Scenario",
  "Poverty Reduction Scenario",
  "Climate Resilience Scenario",
  "Fiscal Efficiency Scenario",
  "Balanced Transformation Scenario"
)

bundles <- c(
  "ATMS Baseline",
  "Energy-Industrialisation Bundle",
  "Human Capital Productivity Bundle",
  "Export Competitiveness Bundle",
  "Green Growth Bundle",
  "Fiscal Efficiency Bundle",
  "Inclusive Growth Bundle",
  "Institutional Delivery Bundle"
)

gdp_tenfold <- expand.grid(
  year = 2025:2040,
  bundle = bundles,
  policy_scenario = policy_scenarios
)

gdp_tenfold <- gdp_tenfold %>%
  mutate(
    base_growth = case_when(
      bundle == "Energy-Industrialisation Bundle" ~ 0.175,
      bundle == "Human Capital Productivity Bundle" ~ 0.178,
      bundle == "Export Competitiveness Bundle" ~ 0.168,
      bundle == "Green Growth Bundle" ~ 0.160,
      bundle == "Fiscal Efficiency Bundle" ~ 0.158,
      bundle == "Inclusive Growth Bundle" ~ 0.155,
      bundle == "Institutional Delivery Bundle" ~ 0.150,
      TRUE ~ 0.152
    ),
    
    policy_adjustment = case_when(
      policy_scenario == "GDP Growth Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 1.22,
      
      policy_scenario == "GDP Growth Scenario" &
        bundle %in% c("Inclusive Growth Bundle", "Institutional Delivery Bundle") ~ 0.88,
      
      policy_scenario == "Industrialisation Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 1.25,
      
      policy_scenario == "Industrialisation Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle", "Green Growth Bundle") ~ 0.90,
      
      policy_scenario == "Employment Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle") ~ 1.23,
      
      policy_scenario == "Employment Scenario" &
        bundle %in% c("Fiscal Efficiency Bundle", "Institutional Delivery Bundle") ~ 0.90,
      
      policy_scenario == "Poverty Reduction Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle") ~ 1.25,
      
      policy_scenario == "Poverty Reduction Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 0.90,
      
      policy_scenario == "Climate Resilience Scenario" &
        bundle == "Green Growth Bundle" ~ 1.28,
      
      policy_scenario == "Climate Resilience Scenario" &
        bundle %in% c("Energy-Industrialisation Bundle", "Export Competitiveness Bundle") ~ 0.88,
      
      policy_scenario == "Fiscal Efficiency Scenario" &
        bundle == "Fiscal Efficiency Bundle" ~ 1.28,
      
      policy_scenario == "Fiscal Efficiency Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Inclusive Growth Bundle") ~ 0.88,
      
      policy_scenario == "Balanced Transformation Scenario" &
        bundle %in% c("Human Capital Productivity Bundle", "Energy-Industrialisation Bundle") ~ 1.15,
      
      TRUE ~ 1.00
    ),
    
    adjusted_growth = base_growth * policy_adjustment,
    years_from_start = year - 2025,
    initial_gdp = 55,
    
    gdp_usd_bn = initial_gdp * ((1 + adjusted_growth) ^ years_from_start)
  )

output_dir <- "Tenfold_GDP_Pathways_By_Policy_Scenario"
dir.create(output_dir, showWarnings = FALSE)

tenfold_plot <- ggplot(
  gdp_tenfold,
  aes(
    x = year,
    y = gdp_usd_bn,
    colour = bundle,
    group = bundle
  )
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.6) +
  facet_wrap(
    ~ policy_scenario,
    scales = "fixed",
    ncol = 2
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Tenfold GDP Pathways Across Alternative Policy Scenarios",
    subtitle = "Comparison of transformation bundles under Uganda's accelerated growth ambition",
    x = "Year",
    y = "GDP (US$ Billion)",
    colour = "Transformation Bundle"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 11),
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(output_dir, "Tenfold_GDP_Pathways_Faceted_by_Policy_Scenario.png"),
  plot = tenfold_plot,
  width = 15,
  height = 10,
  dpi = 300
)

write.csv(
  gdp_tenfold,
  file.path(output_dir, "Tenfold_GDP_Pathway_Results.csv"),
  row.names = FALSE
)

print(tenfold_plot)

cat("\nTenfold GDP pathway analysis completed.\n")
cat("Outputs saved in:", output_dir, "\n")

# ============================================================
# UGANDA GDP PATHWAYS:
# Historical Baseline, Incremental Growth,
# and Tenfold Strategy Scenarios (2015–2040)
# ============================================================

# ============================================================
# UGANDA GDP PATHWAYS:
# Historical Baseline, Incremental Growth, and Tenfold Strategy
# Error-free version using gridExtra, not patchwork
# ============================================================

# -----------------------------
# 1. Load libraries
# -----------------------------

library(tidyverse)
library(ggplot2)
library(scales)
library(gridExtra)
library(grid)

# -----------------------------
# 2. Historical GDP data
# GDP in current US$ billions
# -----------------------------

historical_gdp <- tibble(
  year = 2015:2025,
  gdp_usd_bn = c(
    32.39, 29.24, 30.74, 32.93, 35.35,
    37.60, 40.53, 45.57, 49.27, 53.20, 55.00
  )
)

# -----------------------------
# 3. Base settings
# -----------------------------

base_year <- 2025
base_gdp  <- 55.00

# -----------------------------
# 4. Historical CAGR
# -----------------------------

gdp_2015 <- historical_gdp %>%
  filter(year == 2015) %>%
  pull(gdp_usd_bn)

historical_cagr <- (base_gdp / gdp_2015)^(1 / (base_year - 2015)) - 1

cat("Historical CAGR 2015–2025:",
    round(historical_cagr * 100, 2), "%\n")

# -----------------------------
# 5. Bundle assumptions
# -----------------------------

bundles <- tribble(
  ~bundle,                              ~incremental_uplift, ~tenfold_multiplier,
  "ATMS Baseline",                       0.000,               0.90,
  "Fiscal Efficiency Bundle",            0.003,               0.95,
  "Inclusive Growth Bundle",             0.006,               1.00,
  "Green Growth Bundle",                 0.008,               1.03,
  "Export Competitiveness Bundle",       0.010,               1.06,
  "Energy-Industrialization Bundle",     0.012,               1.09,
  "Human Capital Productivity Bundle",   0.014,               1.12
)

# -----------------------------
# 6. Historical baseline pathway
# -----------------------------

baseline_projection <- tibble(
  year = 2026:2040,
  gdp_usd_bn = base_gdp * (1 + historical_cagr)^(year - base_year)
)

baseline_data <- bind_rows(
  historical_gdp %>% mutate(period = "Observed"),
  baseline_projection %>% mutate(period = "Projected")
)

# -----------------------------
# 7. Incremental growth pathway
# -----------------------------

incremental_data <- bundles %>%
  crossing(year = 2025:2040) %>%
  mutate(
    growth_rate = historical_cagr + incremental_uplift,
    gdp_usd_bn = base_gdp * (1 + growth_rate)^(year - base_year)
  )

# -----------------------------
# 8. Tenfold strategy pathway
# -----------------------------

tenfold_target_2040 <- base_gdp * 10

required_tenfold_cagr <- (tenfold_target_2040 / base_gdp)^(1 / (2040 - base_year)) - 1

cat("Required Tenfold CAGR 2025–2040:",
    round(required_tenfold_cagr * 100, 2), "%\n")

tenfold_data <- bundles %>%
  crossing(year = 2025:2040) %>%
  mutate(
    adjusted_target_2040 = tenfold_target_2040 * tenfold_multiplier,
    growth_rate = (adjusted_target_2040 / base_gdp)^(1 / (2040 - base_year)) - 1,
    gdp_usd_bn = base_gdp * (1 + growth_rate)^(year - base_year)
  )

# -----------------------------
# 9. Plot 1: Historical baseline
# -----------------------------

p1 <- ggplot(baseline_data, aes(x = year, y = gdp_usd_bn)) +
  geom_line(linewidth = 1.3, colour = "steelblue") +
  geom_point(size = 2.3, colour = "steelblue") +
  geom_vline(xintercept = 2025, linetype = "dashed", linewidth = 0.7) +
  annotate(
    "text",
    x = 2025.5,
    y = max(baseline_data$gdp_usd_bn) * 0.88,
    label = "Projection begins",
    hjust = 0,
    size = 4
  ) +
  scale_x_continuous(breaks = seq(2015, 2040, 5)) +
  scale_y_continuous(labels = label_dollar(prefix = "US$", suffix = "bn")) +
  labs(
    title = "Historical Baseline Scenario",
    subtitle = paste0(
      "Observed GDP 2015–2025; projected using historical CAGR of ",
      round(historical_cagr * 100, 2), "%"
    ),
    x = NULL,
    y = "GDP, current US$ billions"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# -----------------------------
# 10. Plot 2: Incremental growth
# -----------------------------

p2 <- ggplot(
  incremental_data,
  aes(x = year, y = gdp_usd_bn, colour = bundle)
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.9) +
  scale_x_continuous(breaks = seq(2025, 2040, 5)) +
  scale_y_continuous(labels = label_dollar(prefix = "US$", suffix = "bn")) +
  labs(
    title = "Incremental Growth Scenario",
    subtitle = "Programme bundles add moderate growth acceleration beyond historical trends",
    x = NULL,
    y = "GDP, current US$ billions",
    colour = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# -----------------------------
# 11. Plot 3: Tenfold strategy
# -----------------------------

p3 <- ggplot(
  tenfold_data,
  aes(x = year, y = gdp_usd_bn, colour = bundle)
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.9) +
  geom_hline(
    yintercept = tenfold_target_2040,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  annotate(
    "text",
    x = 2026,
    y = tenfold_target_2040 * 1.03,
    label = "Tenfold benchmark: US$550bn",
    hjust = 0,
    size = 4
  ) +
  scale_x_continuous(breaks = seq(2025, 2040, 5)) +
  scale_y_continuous(labels = label_dollar(prefix = "US$", suffix = "bn")) +
  labs(
    title = "Tenfold Strategy Scenario",
    subtitle = paste0(
      "Scenario calibrated around required CAGR of ",
      round(required_tenfold_cagr * 100, 2), "%"
    ),
    x = NULL,
    y = "GDP, current US$ billions",
    colour = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# -----------------------------
# 12. Combine plots using gridExtra
# -----------------------------

main_title <- textGrob(
  "Uganda GDP Pathways under Historical Baseline, Incremental Growth, and Tenfold Strategy Scenarios, 2015–2040",
  gp = gpar(fontsize = 16, fontface = "bold")
)

caption_text <- textGrob(
  "Source: Author’s modelling based on observed GDP trends and scenario-based programme bundle assumptions.",
  gp = gpar(fontsize = 10),
  x = 0,
  hjust = 0
)

final_figure <- arrangeGrob(
  p1 + theme(legend.position = "none"),
  p2,
  p3,
  ncol = 1,
  top = main_title,
  bottom = caption_text
)

# -----------------------------
# 13. Display figure
# -----------------------------

grid.newpage()
grid.draw(final_figure)

# -----------------------------
# 14. Save figure
# -----------------------------

ggsave(
  filename = "Uganda_GDP_Pathways_Three_Scenarios.png",
  plot = final_figure,
  width = 14,
  height = 18,
  dpi = 300
)

ggsave(
  filename = "Uganda_GDP_Pathways_Three_Scenarios.pdf",
  plot = final_figure,
  width = 14,
  height = 18
)

# -----------------------------
# 15. Export data
# -----------------------------

write.csv(
  baseline_data,
  "Historical_Baseline_GDP.csv",
  row.names = FALSE
)

write.csv(
  incremental_data,
  "Incremental_Growth_GDP.csv",
  row.names = FALSE
)

write.csv(
  tenfold_data,
  "Tenfold_Strategy_GDP.csv",
  row.names = FALSE
)

cat("\nOutputs generated successfully:\n")
cat("1. Uganda_GDP_Pathways_Three_Scenarios.png\n")
cat("2. Uganda_GDP_Pathways_Three_Scenarios.pdf\n")
cat("3. Historical_Baseline_GDP.csv\n")
cat("4. Incremental_Growth_GDP.csv\n")
cat("5. Tenfold_Strategy_GDP.csv\n")

getwd()

