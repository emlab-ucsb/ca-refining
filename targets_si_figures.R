# SI versions of the paper figures for the other demand scenarios (CEC runs)
# ------------------------------------------------------------------------------
# Sourced by _targets.R; si_figure_targets is included in the pipeline's target
# list. These targets repeat the main-text figure chains with the SI demand
# scenarios (si_dem_scens, e.g. AATE2 + AATE4) against the same Reference
# (reference_demand_scenario + historic production). See
# R/figures/figure_scenarios.R for how figure inputs are translated.
# For ITS runs there are no SI demand scenarios, so every target here is skipped:
# targets that other targets depend on return NULL (a cancelled target can't be
# loaded by its dependents), and the rest are cancelled (targets::tar_cancel()).

si_figure_targets <- list(

  # Figure 3 (SI): state NPV of health and labor impacts
  ## the function also writes fig3_low_legend_si.pdf and fig3_high_legend_si.pdf
  ## to figures-si (file_suffix / fig_folder)
  tar_target(
    name = npv_plot_result_si,
    command = {
      if (length(si_dem_scens) != 2) return(NULL) # ITS runs: NULL (not cancel) so dependent SI targets can load it and cancel
      plot_npv_health_labor(
        main_path,
        save_path,
        recode_dem_scens_for_figs(refining_mortality, si_dem_scens, reference_demand_scenario),
        recode_dem_scens_for_figs(state_ghg_output, si_dem_scens, reference_demand_scenario),
        dt_ghg_2019,
        recode_dem_scens_for_figs(annual_all_impacts_labor, si_dem_scens, reference_demand_scenario),
        dem_slot_labels = si_slot_labels,
        file_suffix = "_si",
        fig_folder = "figures-si"
      )
    }
  ),
  tar_target(
    name = npv_plot_si,
    command = {
      if (length(si_dem_scens) != 2) return(NULL) # ITS runs: NULL (not cancel) so dependent SI targets can load it and cancel
      npv_plot_result_si$fig3_plot_grid_ab_2020ppx_bc
    }
  ),
  tar_target(
    name = save_npv_fig_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      simple_ggsave_repo(
        npv_plot_si,
        NULL,
        "state_npv_fig_2020_ppx_bartik_si",
        width = 10,
        save_path = save_path,
        file_type = "figure",
        figure_number = "figures-si",
        height = 5,
        dpi = 600
      )
    },
    format = "file"
  ),
  tar_target(
    name = save_npv_fig_inputs_health_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      simple_fwrite_repo(
        data = npv_plot_result_si$plot_data_health,
        folder_path = NULL,
        filename = "state_npv_fig_inputs_health_si.csv",
        save_path = save_path,
        file_type = "figure",
        figure_number = "figures-si"
      )
    },
    format = "file"
  ),
  tar_target(
    name = save_npv_fig_inputs_labor_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      simple_fwrite_repo(
        data = npv_plot_result_si$plot_data_labor,
        folder_path = NULL,
        filename = "state_npv_fig_inputs_labor_si.csv",
        save_path = save_path,
        file_type = "figure",
        figure_number = "figures-si"
      )
    },
    format = "file"
  ),

  # Figure 4 (SI): health and labor gaps per million people
  ## fig4_hl_pmil() saves the figure itself (..._2020ppx_no_reemp_si, and
  ## ..._2020ppx_si, the main version of which goes to extra-figure-4), both to
  ## figures-si. The target returns the PNG paths it wrote (as save targets do),
  ## not the returned plot.
  tar_target(
    name = health_labor_gaps_pmil_plot_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      fig4_hl_pmil(
        main_path,
        save_path,
        recode_dem_scens_for_figs(health_grp, si_dem_scens, reference_demand_scenario),
        recode_dem_scens_for_figs(ref_labor_demog_yr, si_dem_scens, reference_demand_scenario),
        recode_dem_scens_for_figs(refining_mortality, si_dem_scens, reference_demand_scenario),
        pop_ratios,
        dem_slot_labels = si_slot_labels,
        file_suffix = "_si",
        fig_folder = "figures-si"
      )
      file.path(
        get_structured_path(save_path, "figure", NULL, "figures-si"),
        c(
          "health_labor_gaps_pmil_plot_2020ppx_si.png",
          "health_labor_gaps_pmil_plot_2020ppx_no_reemp_si.png"
        )
      )
    },
    format = "file"
  ),

  # Figure 4 (SI): health and labor gaps, figure inputs
  ## same as health_gaps_processed / labor_gaps_processed with the SI scenarios
  tar_target(
    name = health_gaps_processed_si,
    command = {
      if (length(si_dem_scens) != 2) return(NULL) # ITS runs: NULL (not cancel) so dependent SI targets can load it and cancel
      process_health_gaps_data(
        recode_dem_scens_for_figs(health_grp, si_dem_scens, reference_demand_scenario),
        dem_slot_labels = si_slot_labels
      )
    }
  ),
  tar_target(
    name = labor_gaps_processed_si,
    command = {
      if (length(si_dem_scens) != 2) return(NULL) # ITS runs: NULL (not cancel) so dependent SI targets can load it and cancel
      process_labor_gaps_data(
        recode_dem_scens_for_figs(ref_labor_demog_yr, si_dem_scens, reference_demand_scenario),
        dem_slot_labels = si_slot_labels
      )
    }
  ),
  tar_target(
    name = save_labor_levels_fig_gaps_pmil_inputs_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      simple_fwrite_repo(
        data = labor_gaps_processed_si,
        folder_path = NULL,
        filename = "state_labor_levels_fig_gaps_pmil_inputs_si.csv",
        save_path = save_path,
        file_type = "figure",
        figure_number = "figures-si"
      )
    },
    format = "file"
  ),
  tar_target(
    name = save_levels_fig_gaps_pmil_inputs_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      simple_fwrite_repo(
        data = health_gaps_processed_si,
        folder_path = NULL,
        filename = "state_levels_fig_gaps_pmil_inputs_si.csv",
        save_path = save_path,
        file_type = "figure",
        figure_number = "figures-si"
      )
    },
    format = "file"
  ),

  # Figure 5 (SI): demographic NPV, figure inputs
  ## demographic_npv_df_si is already in slot codes, so npv_pc_processed_si uses
  ## it as is (only refining_mortality is translated, as in npv_pc_processed)
  tar_target(
    name = demographic_npv_df_si,
    command = {
      if (length(si_dem_scens) != 2) return(NULL) # ITS runs: NULL (not cancel) so dependent SI targets can load it and cancel
      plot_hl_levels_df(
        main_path,
        save_path,
        recode_dem_scens_for_figs(ref_mortality_demog, si_dem_scens, reference_demand_scenario),
        recode_dem_scens_for_figs(ref_labor_demog, si_dem_scens, reference_demand_scenario),
        recode_dem_scens_for_figs(state_ghg_output, si_dem_scens, reference_demand_scenario),
        dt_ghg_2019,
        dem_slot_labels = si_slot_labels
      )
    }
  ),
  tar_target(
    name = npv_pc_processed_si,
    command = {
      if (length(si_dem_scens) != 2) return(NULL) # ITS runs: NULL (not cancel) so dependent SI targets can load it and cancel
      process_npv_pc_data(
        demographic_npv_df_si,
        recode_dem_scens_for_figs(refining_mortality, si_dem_scens, reference_demand_scenario),
        pop_ratios
      )
    }
  ),
  tar_target(
    name = save_disaggregated_npv_fig_inputs_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      simple_fwrite_repo(
        data = demographic_npv_df_si,
        folder_path = NULL,
        filename = "state_disaggregated_npv_fig_inputs_si.csv",
        save_path = save_path,
        file_type = "figure",
        figure_number = "figures-si"
      )
    },
    format = "file"
  ),
  tar_target(
    name = save_disaggregated_npv_pc_fig_inputs_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      simple_fwrite_repo(
        data = npv_pc_processed_si,
        folder_path = NULL,
        filename = "state_disaggregated_npv_pc_fig_inputs_si.csv",
        save_path = save_path,
        file_type = "figure",
        figure_number = "figures-si"
      )
    },
    format = "file"
  ),

  # Figure 5 (SI): demographic NPV per capita
  ## plot_hl_levels_pc() saves the figure itself (demographic_npv_pc_fig_2020ppx_si
  ## in figures-si). The target returns that PNG path, not the returned plot.
  tar_target(
    name = demographic_npv_plot_pc_si,
    command = {
      if (length(si_dem_scens) != 2) targets::tar_cancel()
      plot_hl_levels_pc(
        demographic_npv_df_si,
        recode_dem_scens_for_figs(refining_mortality, si_dem_scens, reference_demand_scenario),
        pop_ratios,
        main_path,
        save_path,
        dem_slot_labels = si_slot_labels,
        file_suffix = "_si",
        fig_folder = "figures-si"
      )
      file.path(
        get_structured_path(save_path, "figure", NULL, "figures-si"),
        "demographic_npv_pc_fig_2020ppx_si.png"
      )
    },
    format = "file"
  )
)
