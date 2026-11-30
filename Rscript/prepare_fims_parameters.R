# Define selectivity updates for each fleet
selectivity_temp <- FIMS::setup_default_Selectivity(
  data = data_fims,
  fleet = fishing_fleet_name,
  module_type = "DoubleLogistic"
)

selectivity_fishing_fleet <- selectivity_temp |>
  dplyr::mutate(fleet = fishing_fleet_name) |>
  dplyr::rows_update(
    y = tibble::tibble(
      fleet = fishing_fleet_name,
      label = c("inflection_point_asc", "slope_asc", "inflection_point_desc", "slope_desc"),
      estimation_type = c(
        rep("fixed_effects", 4),
        rep("constant", 0)
      ),
      value = c(
        catch_selectivity_inflection_point_asc,
        catch_selectivity_slope_asc,
        catch_selectivity_inflection_point_desc,
        catch_selectivity_slope_desc
      )
    ),
    by = c("fleet", "label")
  )

selectivity_pp_fleet <- if (egg_production) selectivity_temp |>
  dplyr::mutate(fleet = pp_fleet_name) |>
  dplyr::rows_update(
    y = tibble::tibble(
      fleet = pp_fleet_name,
      label = c("inflection_point_asc", "slope_asc", "inflection_point_desc", "slope_desc"),
      estimation_type = "constant",
      value = c(
        yoy_inflection_point_asc,
        yoy_slope_asc,
        yoy_inflection_point_desc,
        yoy_slope_desc
      )
    ),
    by = c("fleet", "label")
  )

selectivity_yoy_fleet <- selectivity_temp |>
  dplyr::mutate(fleet = yoy_fleet_name) |>
  dplyr::rows_update(
    y = tibble::tibble(
      fleet = yoy_fleet_name,
      label = c("inflection_point_asc", "slope_asc", "inflection_point_desc", "slope_desc"),
      estimation_type = "constant",
      value = c(
        yoy_inflection_point_asc,
        yoy_slope_asc,
        yoy_inflection_point_desc,
        yoy_slope_desc
      )
    ),
    by = c("fleet", "label")
  )

selectivity_survey_fleet <- FIMS::setup_default_Selectivity(
  data = data_fims,
  fleet = survey_fleet_name,
  module_type = "Logistic"
) |>
  dplyr::rows_update(
    y = tibble::tibble(
      fleet = survey_fleet_name,
      label = c("inflection_point", "slope"),
      value = c(
        selectivity_inflection_point,
        selectivity_slope
      )
    ),
    by = c("fleet", "label")
  )
# Estimate maturity parameters
# TODO: check spawning proportion from EwE
maturity_parameters <- ecosystemom::estimate_true_maturity(
  ages = ages,
  spawning_proportion = c(0, 0, 0, 1, 1),
  functional_form = "logistic"
)

# Estimate recruitment log_sd
recruitment_ewe <- number_agecomp_om |>
  dplyr::filter(truth_group == "0yr") |>
  dplyr::pull(truth_value)

log_sd_proxy <- (sd(log(recruitment_ewe) - mean(log(recruitment_ewe)))) |>
  log()

# Approximate mean age-0 biomass from the OM to set a sensible starting q
b0_mean <- mean(
  (number_agecomp_om |> dplyr::filter(truth_group == "0yr") |> dplyr::pull(truth_value)) *
    (weight_agecomp_om |> dplyr::filter(truth_group == "0yr") |> dplyr::pull(truth_value))
)

# Initial catchability scalar: q ~ observed_index / selected_biomass
if (egg_production) {
  pp_initial_q <- mean(pp_index_sampled[["sampled_value"]]) / b0_mean
}

# Create default parameter values from the updated model configuration
parameters <- FIMS::setup_default_parameters(data = data_fims) |>
  dplyr::filter(
    !(fleet %in% c(
      fishing_fleet_name,
      survey_fleet_name,
      yoy_fleet_name,
      pp_fleet_name
    ) & module_name == "Selectivity")
  ) |>
  dplyr::bind_rows(
    selectivity_fishing_fleet,
    selectivity_survey_fleet,
    selectivity_yoy_fleet,
    selectivity_pp_fleet
  ) |>
  dplyr::rows_update(
    y = tibble::tibble(
      fleet = fishing_fleet_name,
      label = "log_Fmort",
      timing = fishing_mortality_index_om[["truth_year"]],
      value = fishing_mortality_index_om[["truth_value"]] |>
        log()
    ),
    by = c("fleet", "label", "timing")
  ) |>
  dplyr::rows_update(
    y = tibble::tibble(
      fleet = survey_fleet_name,
      label = c("log_q"),
      estimation_type = "fixed_effects",
      value = log(catchability_survey)
    ),
    by = c("fleet", "label")
  ) |>
  dplyr::rows_update(
    y = tibble::tibble(
      fleet = yoy_fleet_name,
      label = "log_q",
      estimation_type = "fixed_effects",
      value = log(yoy_q)
    ),
    by = c("fleet", "label")
  ) |>
  dplyr::rows_update(
    y = tibble::tibble(
      label = "log_rzero",
      module_type = "BevertonHolt",
      value = number_agecomp_om |>
        dplyr::filter(truth_group == "0yr") |>
        dplyr::pull(truth_value) |>
        (\(x) mean(log(x)))()
    ),
    by = c("label", "module_type")
  ) |>
  # TODO: check vulnerability matrix to get steepness
  dplyr::rows_update(
    y = tibble::tibble(
      label = "logit_steep",
      module_type = "BevertonHolt",
      # estimation_type = "fixed_effects",
      # estimate steepness from biomass and recruitment:
      # biomass: biomass_index_om |> dplyr::pull(truth_value)
      # recruitment: number_agecomp_om |> dplyr::filter(truth_group == "0yr") |> dplyr::pull(truth_value)
      # h ~0.2 or 0.75
      # value = -log(1.0 - 0.75) + log(0.75 - 0.2),
      # calculate from vulnerability matrix: v / (v + 1)
      # v = 1.01 + 1.62 + 8.4 + 1.9 + 1.35
      # v = 411.23 + 1.02 + 191.58 + 2 + 1016.36 + 12.18 + 2 + 403.26 = 2039.63
      # h = v / (v + 1) = 0.99
      value = -log(1.0 - 0.93) + log(0.93 - 0.2),
    ),
    by = c("label", "module_type")
  ) |>
  dplyr::rows_update(
    y = tibble::tibble(
      label = "log_sd",
      module_type = "BevertonHolt",
      estimation_type = "fixed_effects",
      value = log_sd_proxy
    ),
    by = c("label", "module_type")
  ) |>
  dplyr::rows_update(
    y = tibble::tibble(
      label = "log_devs",
      module_type = "BevertonHolt",
      estimation_type = "random_effects"
    ),
    by = c("label", "module_type")
  ) |>
  dplyr::filter(!(module_name == "Maturity")) |>
  dplyr::bind_rows(maturity_parameters) |>
  dplyr::rows_update(
    y = tibble::tibble(
      label = "log_M",
      age = unname(ages[natural_mortality_agecomp_om[["truth_group"]]]),
      timing = natural_mortality_agecomp_om[["truth_year"]],
      value = log(natural_mortality_agecomp_om[["truth_value"]])
    ),
    by = c("label", "age", "timing")
  ) |>
  dplyr::rows_update(
    y = tibble::tibble(
      label = "log_init_naa",
      age = number_agecomp_om |>
        dplyr::filter(truth_year == years[1]) |>
        dplyr::pull(truth_group) |>
        (\(x) unname(ages[x]))(),
      estimation_type = c(
        rep("fixed_effects", 4),
        rep("constant", 1)
      ),
      value = number_agecomp_om |>
        dplyr::filter(truth_year == years[1]) |>
        dplyr::pull(truth_value) |>
        log()
    ),
    by = c("label", "age")
  )

if (egg_production) {
  parameters <- parameters |>
    dplyr::rows_update(
      y = tibble::tibble(
        fleet = pp_fleet_name,
        label = "log_q",
        estimation_type = "fixed_effects",
        value = log(pp_initial_q)
      ),
      by = c("fleet", "label")
    )
}

# Compare PP treatments in egg runs and YOY inclusion in non-egg runs.
parameters_scenarios <- list(
  scenario_without_pp = parameters |>
    dplyr::filter(
      !(fleet %in% c(pp_fleet_name))
    )#,
  # scenario_without_known_M = parameters |>
  #   dplyr::filter(
  #     !(fleet %in% c(pp_fleet_name))
  #   ) |>
  #   # change natural mortality
  #   dplyr::mutate(
  #     value = dplyr::if_else(
  #       label == "log_M",
  #       value + log(0.01),
  #       value
  #     )
  #   )
)
if (egg_production) {
  parameters_scenarios <- c(parameters_scenarios, list(
    scenario_with_pp_only = parameters |>
      dplyr::filter(
        !(fleet %in% c(yoy_fleet_name))
      ),
    scenario_with_pp_all_yoy = parameters,
    scenario_with_pp_partial_yoy = parameters
  ))
}

# If label == log_devs, change estimation_type to be fixed_effects
# and change estimation_type to constant
parameters_fixed_effects_logdevs <- parameters_scenarios |>
  lapply(function(params) {
    params |>
      dplyr::mutate(
        estimation_type = dplyr::if_else(
          label == "log_devs",
          "fixed_effects",
          estimation_type
        )
      ) |>
      dplyr::mutate(
        estimation_type = dplyr::if_else(
          label == "log_sd" & module_type == "BevertonHolt",
          "constant",
          estimation_type
        )
      ) #|>
      # dplyr::mutate(
      #   value = dplyr::if_else(
      #     label == "log_sd" & module_type == "BevertonHolt",
      #     -0.413,
      #     value
      #   )
      # )
  })
