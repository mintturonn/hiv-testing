## run_figures.R -- produce all manuscript and supplement figures/tables after calibration.
## Sourced at the end of stan_model/base_model_sex-temp.R. Outputs:
##   output/main/   manuscript figures (fig1A ... fig4C)
##   output/supp/   supplement figures (figS6A ... figS15)
##   output/checks/ diagnostic plots not in the paper
##   output_csv/    tables (tableS6..S9, totals), suffixed with the report year
## Figure numbering/filenames are defined in one place: fig_files in setup_figures.R.

source(here::here("code_figures/setup_figures.R"))
source(here::here("code_figures/main_figures.R"))
source(here::here("code_figures/supp_calibration_figures.R"))
source(here::here("code_figures/supp_parameter_figures.R"))
source(here::here("code_figures/supp_results.R"))
message("Figures written to ", out_root, "/main and ", out_root, "/supp; tables to ", csv_root, "/")
