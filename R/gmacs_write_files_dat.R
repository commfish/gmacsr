#' Write gmacs.dat file
#'
#' Write GMACS gmacs.dat file in R
#' @param input Named list of data needed to write file (need more info here), look at output of gmacs_read_files_dat()
#' @param file NULL. File path to write gmacs.dat file

#' @return File saved in specified location.
#' @examples gmacs_write_dat(input, file = "./AIGKC/models/2024/may/EAG/23.1b/gmacs.dat")
#'
#' @export
#'
gmacs_write_files_dat <- function(input, file) {

  if(is.null(input$version)){input$version = "3.00.03"}
  if(input$version %in% c("3.00.01", "3.00.02", "3.00.03")){
    # setup ----

    # create output matrix
    out <- matrix(nrow = 1e6)
    last <- 0 # location tracker

    # version ----
    out[last + 1,] <- "##==============================================================="; last <- last + 1
    out[last + 1,] <- paste("# GMACS", input$version, "Setup File"); last <- last + 1
    if(!is.null(input$model_name)){out[last + 1,] <- paste("# Model", input$model_name); last <- last + 1}
    out[last + 1,] <- "##==============================================================="; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # stock ----
    out[last + 1,] <- "# StockName"; last <- last + 1
    out[last + 1,] <- input$stock; last <- last + 1

    # files ----
    out[last + 1,] <- "# datafile"; last <- last + 1
    out[last + 1,] <- input$dat_file; last <- last + 1
    out[last + 1,] <- "# controlfile"; last <- last + 1
    out[last + 1,] <- input$ctl_file; last <- last + 1
    out[last + 1,] <- "# projectfile"; last <- last + 1
    out[last + 1,] <- input$prj_file; last <- last + 1

    # model dimensions ----
    out[last + 1,] <- paste(input$start_year, "# initial (start year)"); last <- last + 1
    out[last + 1,] <- paste(input$terminal_year, "# terminal (end year)"); last <- last + 1
    out[last + 1,] <- paste(input$n_season, "# Number of seasons"); last <- last + 1
    out[last + 1,] <- paste(input$n_sex, "# Number of sexes"); last <- last + 1
    out[last + 1,] <- paste(input$n_shell, "# Number of shell condition types"); last <- last + 1
    out[last + 1,] <- paste(input$n_maturity, "# Number of maturity types"); last <- last + 1
    out[last + 1,] <- paste(input$n_size_bins, "# Number of size-classes in the model"); last <- last + 1
    out[last + 1,] <- "# size_breaks (a vector giving the break points between size intervals with dimension nclass+1, lower limits of bins)"; last <- last + 1
    out[last + 1,] <- paste(input$size_bins, collapse = " "); last <- last + 1
    out[last + 1,] <- "# maximum size-class (males then females)"; last <- last + 1
    out[last + 1,] <- paste(input$max_size_bin, collapse = " "); last <- last + 1

    # fleets ----
    out[last + 1,] <- paste(input$n_fleets, "# Number of distinct data groups (fleet, among fishing fleets and surveys)"); last <- last + 1
    out[last + 1,] <- "# fleetname"; last <- last + 1
    out[last + 1,] <- paste(input$fleet_names, collapse = " "); last <- last + 1

    # seasons ----
    out[last + 1,] <- "# Season type: Set to 1 for continuous F and 0 for instantanous F"; last <- last + 1
    out[last + 1,] <- paste(input$season_type, collapse = " "); last <- last + 1
    out[last + 1,] <- paste(input$recruitment_season, "# Season recruitment occurs"); last <- last + 1
    out[last + 1,] <- paste(input$growth_season, "# Season molting and growth occurs"); last <- last + 1
    out[last + 1,] <- paste(input$ssb_season, "# Season to calculate SSB"); last <- last + 1
    out[last + 1,] <- paste(input$n_matrix_season, "# Season for N output"); last <- last + 1

    # units ----
    out[last + 1,] <- "# weightunit"; last <- last + 1
    out[last + 1,] <- input$wt_unit; last <- last + 1
    out[last + 1,] <- "# numbersunit"; last <- last + 1
    out[last + 1,] <- input$n_unit; last <- last + 1

    # run options ----
    if(is.null(input$max_phase)){input$max_phase <- 10}
    out[last + 1,] <- paste(input$max_phase, "# Maximum phase (stop the estimation after this phase)", sep = " "); last <- last + 1
    if(is.null(input$max_function_calls)){input$max_function_calls <- -1}
    out[last + 1,] <- paste(input$max_function_calls, "# Maximum number of function calls", sep = " "); last <- last + 1
    if(is.null(input$use_pin)){input$use_pin <- 0}
    out[last + 1,] <- paste(input$use_pin, "# use pin file (0=no, 1=yes)", sep = " "); last <- last + 1
    if(is.null(input$verbose)){input$verbose <- 1}
    out[last + 1,] <- paste(input$verbose, "# VERBOSE FLAG (0 = off, 1 = on, 2 = objective func; 3 diagnostics)", sep = " "); last <- last + 1

    # retro peels, projections, mse ----
    if(is.null(input$nyr_retro)){input$nyr_retro <- 0}
    out[last + 1,] <- paste(input$nyr_retro, "# Number of retrospective peels", sep = " "); last <- last + 1
    if(is.null(input$n_proj)){input$n_proj <- 0}
    out[last + 1,] <- paste(input$n_proj, "# Number of years to project", sep = " "); last <- last + 1
    if(is.null(input$do_mse)){input$do_mse <- 0}
    out[last + 1,] <- paste(input$do_mse, "# Perform MSE (0=no, 1=yes)", sep = " "); last <- last + 1
    if(is.null(input$mse_file)){input$mse_file <- "none"}
    out[last + 1,] <- paste(input$mse_file, "# MSE file (a name is needed even if not used)", sep = " "); last <- last + 1

    # jittering ----
    if(is.null(input$jitter)){input$jitter <- 0}
    out[last + 1,] <- paste(input$jitter, "# IsJittered", sep = " "); last <- last + 1
    if(is.null(input$jitter_use_pin)){input$jitter_use_pin <- 0}
    out[last + 1,] <- paste(input$jitter_use_pin, "# Jitter_use_pin", sep = " "); last <- last + 1
    if(is.null(input$jitter_sd)){input$jitter_sd <- 0.1}
    out[last + 1,] <- paste(input$jitter_sd, "# sdJitter", sep = " "); last <- last + 1

    # out options ----
    if(is.null(input$calc_ref_points)){input$calc_ref_points <- 1}
    out[last + 1,] <- paste(input$calc_ref_points, "# Calculate reference points (0=no)", sep = " "); last <- last + 1
    if(is.null(input$out_ref_pars)){input$out_ref_pars <- 1}
    out[last + 1,] <- paste(input$out_ref_pars, "# OutRefPars", sep = " "); last <- last + 1
    if(is.null(input$out_recruit)){input$out_recruit <- 0}
    out[last + 1,] <- paste(input$out_recruit, "# OutRecruit", sep = " "); last <- last + 1
    if(is.null(input$out_ssb)){input$out_ssb <- 0}
    out[last + 1,] <- paste(input$out_ssb, "# OutSSB", sep = " "); last <- last + 1
    if(is.null(input$out_fbar)){input$out_fbar <- 0}
    out[last + 1,] <- paste(input$out_fbar, "# Outfbar", sep = " "); last <- last + 1
    if(is.null(input$out_dynb0)){input$out_dynb0 <- 0}
    out[last + 1,] <- paste(input$out_dynb0, "# OutDynB0", sep = " "); last <- last + 1

    ## eof
    out[last + 1,] <- "# eof"; last <- last + 1
    out[last + 1,] <- "9999"; last <- last + 1


  }
  if(input$version %in% c("2.20.34", "2.20.34a", "2.20.34b", "2.20.39", "2.20.44")){
    # setup ----

    # create output matrix
    out <- matrix(nrow = 1e6)
    last <- 0 # location tracker

    # version ----
    out[last + 1,] <- "##==============================================================="; last <- last + 1
    out[last + 1,] <- paste("# GMACS", input$version, "Setup File"); last <- last + 1
    if(!is.null(input$model_name)){out[last + 1,] <- paste("# Model", input$model_name); last <- last + 1}
    out[last + 1,] <- "##==============================================================="; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # files ----
    out[last + 1,] <- "# datafile"; last <- last + 1
    out[last + 1,] <- input$dat_file; last <- last + 1
    out[last + 1,] <- "# controlfile"; last <- last + 1
    out[last + 1,] <- input$ctl_file; last <- last + 1
    out[last + 1,] <- "# projectfile"; last <- last + 1
    out[last + 1,] <- input$prj_file; last <- last + 1

    # units ----
    out[last + 1,] <- "# weightunit"; last <- last + 1
    out[last + 1,] <- input$wt_unit; last <- last + 1
    out[last + 1,] <- "# numbersunit"; last <- last + 1
    out[last + 1,] <- input$n_unit; last <- last + 1

    # stock ----
    out[last + 1,] <- "# StockName"; last <- last + 1
    out[last + 1,] <- input$stock; last <- last + 1

    # jittering ----
    out[last + 1,] <- "# IsJittered"; last <- last + 1
    out[last + 1,] <- input$jitter; last <- last + 1
    out[last + 1,] <- "# Jitter_use_pin"; last <- last + 1
    out[last + 1,] <- input$jitter_use_pin; last <- last + 1
    out[last + 1,] <- "# sdJitter"; last <- last + 1
    out[last + 1,] <- input$jitter_sd; last <- last + 1

    # out options ----
    out[last + 1,] <- "# OutRefPars"; last <- last + 1
    out[last + 1,] <- input$out_ref_pars; last <- last + 1
    out[last + 1,] <- "# OutRecruit"; last <- last + 1
    out[last + 1,] <- input$out_recruit; last <- last + 1
    out[last + 1,] <- "# OutSSB"; last <- last + 1
    out[last + 1,] <- input$out_ssb; last <- last + 1
    out[last + 1,] <- "# Outfbar"; last <- last + 1
    out[last + 1,] <- input$out_fbar; last <- last + 1
    out[last + 1,] <- "# OutDynB0"; last <- last + 1
    out[last + 1,] <- input$out_dynb0; last <- last + 1


    # retro peels ----
    out[last + 1,] <- "# nyrRetro"; last <- last + 1
    out[last + 1,] <- input$nyr_retro; last <- last + 1

    # run options ----
    out[last + 1,] <- paste(input$max_phase, "# Maximum phase (stop the estimation after this phase)", sep = " "); last <- last + 1
    if(is.null(input$max_function_calls)){input$max_function_calls <- -1}
    out[last + 1,] <- paste(input$max_function_calls, "# Maximum number of function calls", sep = " "); last <- last + 1
    if(is.null(input$calc_ref_points)){input$calc_ref_points <- 1}
    out[last + 1,] <- paste(input$calc_ref_points, "# Calculate reference points (0=no)", sep = " "); last <- last + 1
    if(is.null(input$use_pin)){input$use_pin <- 0}
    out[last + 1,] <- paste(input$use_pin, "# use pin file (0=no, 1=yes)", sep = " "); last <- last + 1
    if(is.null(input$verbose)){input$verbose <- 1}
    out[last + 1,] <- paste(input$verbose, "# VERBOSE FLAG (0 = off, 1 = on, 2 = objective func; 3 diagnostics)", sep = " "); last <- last + 1

    ## eof
    out[last + 1,] <- "eof"
    out[last + 1,] <- "9999"


  }
  if(input$version %in% c("2.20.33", "2.20.31", "2.20.21", "2.20.20", "2.20.19", "2.20.17", "2.20.16", "2.20.14")){
    # setup ----

    # create output matrix
    out <- matrix(nrow = 1e6)
    last <- 0 # location tracker

    # version ----
    out[last + 1,] <- "##==============================================================="; last <- last + 1
    out[last + 1,] <- paste("# GMACS", input$version, "Setup File"); last <- last + 1
    if(!is.null(input$model_name)){out[last + 1,] <- paste("# Model", input$model_name); last <- last + 1}
    out[last + 1,] <- "##==============================================================="; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # files ----
    out[last + 1,] <- "# datafile"; last <- last + 1
    out[last + 1,] <- input$dat_file; last <- last + 1
    out[last + 1,] <- "# controlfile"; last <- last + 1
    out[last + 1,] <- input$ctl_file; last <- last + 1
    out[last + 1,] <- "# projectfile"; last <- last + 1
    out[last + 1,] <- input$prj_file; last <- last + 1

    # units ----
    out[last + 1,] <- "# weightunit"; last <- last + 1
    out[last + 1,] <- input$wt_unit; last <- last + 1
    out[last + 1,] <- "# numbersunit"; last <- last + 1
    out[last + 1,] <- input$n_unit; last <- last + 1

    # stock ----
    out[last + 1,] <- "# StockName"; last <- last + 1
    out[last + 1,] <- input$stock; last <- last + 1

    # jittering ----
    out[last + 1,] <- "# IsJittered"; last <- last + 1
    out[last + 1,] <- input$jitter; last <- last + 1
    out[last + 1,] <- "# sdJitter"; last <- last + 1
    out[last + 1,] <- input$jitter_sd; last <- last + 1

    # out options ----
    out[last + 1,] <- "# OutRefPars"; last <- last + 1
    out[last + 1,] <- input$out_ref_pars; last <- last + 1
    out[last + 1,] <- "# OutRecruit"; last <- last + 1
    out[last + 1,] <- input$out_recruit; last <- last + 1
    out[last + 1,] <- "# OutSSB"; last <- last + 1
    out[last + 1,] <- input$out_ssb; last <- last + 1
    out[last + 1,] <- "# Outfbar"; last <- last + 1
    out[last + 1,] <- input$out_fbar; last <- last + 1
    out[last + 1,] <- "# OutDynB0"; last <- last + 1
    out[last + 1,] <- input$out_dynb0; last <- last + 1


    # retro peels ----
    out[last + 1,] <- "# nyrRetro"; last <- last + 1
    out[last + 1,] <- input$nyr_retro; last <- last + 1

    # run options ----
    out[last + 1,] <- paste(input$max_phase, "# Maximum phase (stop the estimation after this phase)", sep = " "); last <- last + 1
    if(is.null(input$max_function_calls)){input$max_function_calls <- -1}
    out[last + 1,] <- paste(input$max_function_calls, "# Maximum number of function calls", sep = " "); last <- last + 1
    if(is.null(input$calc_ref_points)){input$calc_ref_points <- 1}
    out[last + 1,] <- paste(input$calc_ref_points, "# Calculate reference points (0=no)", sep = " "); last <- last + 1
    if(is.null(input$use_pin)){input$use_pin <- 0}
    out[last + 1,] <- paste(input$use_pin, "# use pin file (0=no, 1=yes)", sep = " "); last <- last + 1
    if(is.null(input$verbose)){input$verbose <- 1}
    out[last + 1,] <- paste(input$verbose, "# VERBOSE FLAG (0 = off, 1 = on, 2 = objective func; 3 diagnostics)", sep = " "); last <- last + 1

    ## eof
    out[last + 1,] <- "eof"
    out[last + 1,] <- "9999"


  }

  # write
  writeLines(out[!is.na(out[,1]),], file)

}
