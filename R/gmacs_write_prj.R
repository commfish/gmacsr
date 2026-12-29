#' Write .prj file
#'
#' Write GMACS .prj (projection) file in R
#' @param input Named list of projection file contents needed to write file, look at output of gmacs_read_prj()
#' @param file NULL. File path to write .prj file
#' @param dat_file NULL. Path to the model's .dat file. Only used to look up fleet names for the
#'   Ffixed annotation ("#--<fleetname>") and to size the MEY-calculation vectors (Price is
#'   n_size_bins long; DaysPerF/CostPerDay are n_fleets long). If omitted, generic labels
#'   ("fleet_1", "fleet_2", ...) are used instead and n_fleets/n_size_bins are inferred from
#'   input$f_fixed / input$days_per_f where possible.
#' @param gmacs.dat NULL. Path to gmacs.dat file. Only used with dat_file for version 3.00.01 and later. If NULL, looks for "gmacs.dat" in the same folder as dat_file.
#' @param version NULL. Character string denoting GMACS version. Default: "3.00.01".
#'   Supported: "2.20.44", "3.00.01", "3.00.02", "3.00.03".
#'   For "3.00.03", \code{input$ref_season_option} (0 or 1) is written after spr_sel_nyr and,
#'   if it is 1, \code{input$ref_fhit_input} (an n_fleets x n_seasons matrix of 0/1 flags,
#'   rows = fleets, columns = seasons) is written after it, one row per fleet. If
#'   \code{input$ref_season_option} is missing (e.g. a list read from an older version), 0 is
#'   written with a warning.

#' @return File saved in specified location, annotated exactly the way GMACS's own WRITEPRJ/
#'   WRITEPRJSTR macros annotate "gmacs_in.prj" when it reads a projection file: each scalar or
#'   vector input is preceded by a "# <TPL variable name>" comment line, and the (few) fields
#'   with a fuller written legend (e.g. Stock_rec_prj's stock-recruitment options) get that
#'   legend reproduced verbatim.
#' @examples gmacs_write_prj(input, file = "./AIGKC/models/2024/may/EAG/23.1b/EAG_23_1b.prj")
#'
#' @author Claude AI
#'
#' @export
#'
gmacs_write_prj <- function(input, file = NULL, dat_file = NULL, version = NULL, gmacs.dat = NULL){

  out <- matrix(nrow = 1e5)
  last <- 0

  if(is.null(version)){version = "3.00.03"}
  if(version %in% c("3.00.03")){

    dat <- NULL
    dat_version <-  version
    if(!is.null(dat_file)){ dat <- gmacs_read_dat(dat_file, version = dat_version, gmacs.dat = gmacs.dat) }
    n_fleets <- if(!is.null(dat)) dat$n_fleets else length(input$f_fixed)
    n_size_bins <- if(!is.null(dat)) dat$n_size_bins else length(input$price)
    fleet_names <- if(!is.null(dat)) dat$fleet_names else paste0("fleet_", 1:n_fleets)

    # ---- helper: write a "# <name>" comment line then the value(s) on the next line ---------
    # Mirrors the WRITEPRJ() macro in gmacsbase.TPL exactly: WRITEPRJ(object) expands to
    # ECHO(object); gmacs_prj << "# " << #object << "\n" << object << endl; -- i.e. a comment
    # line naming the TPL variable, then the value(s) on their own line.
    write_prj_var <- function(out, last, name, value){
      out[last + 1,] <- paste0("# ", name); last <- last + 1
      out[last + 1,] <- paste(value, collapse = " "); last <- last + 1
      list(out = out, last = last)
    }

    # header ----
    out[last + 1,] <- paste0("## GMACS Version ", ifelse(!is.null(input$version), input$version, version), "; Projection File"); last <- last + 1

    # references ----
    r <- write_prj_var(out, last, "Calc_MSY", input$calc_msy); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Calc_MEY", input$calc_mey); out <- r$out; last <- r$last
    # Ffixed: no "# Ffixed" header is written by GMACS -- each fleet gets its own annotated line
    for(k in 1:n_fleets){
      out[last + 1,] <- paste(input$f_fixed[k], "#--", fleet_names[k]); last <- last + 1
    }
    r <- write_prj_var(out, last, "spr_syr", input$spr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_nyr", input$spr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_SexR_syr", input$spr_sexr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_SexR_nyr", input$spr_sexr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_aveF_syr", input$spr_avef_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_aveF_nyr", input$spr_avef_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_M_syr", input$spr_m_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_M_nyr", input$spr_m_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_Prop_syr", input$spr_prop_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_Prop_nyr", input$spr_prop_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_grow_yr", input$spr_grow_yr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_sel_syr", input$spr_sel_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_sel_nyr", input$spr_sel_nyr); out <- r$out; last <- r$last

    # fishing seasons for reference points, OFL and projections (3.00.03+) ----
    # Mirrors gmacsbase.TPL: WRITEPRJ(ref_season_option), then (if 1) a comment line and one
    # row of 0/1 flags per fleet annotated " #--<fleetname>".
      ref_opt <- input$ref_season_option
      if(is.null(ref_opt)){
        warning("gmacs_write_prj: input$ref_season_option is missing; writing 0 (GMACS default fishing seasons).")
        ref_opt <- 0
      }
      if(!(ref_opt %in% c(0, 1))) stop(paste0("gmacs_write_prj: ref_season_option must be 0 or 1 (got ", ref_opt, ")"))
      r <- write_prj_var(out, last, "ref_season_option", ref_opt); out <- r$out; last <- r$last
      if(ref_opt == 1){
        fh <- input$ref_fhit_input
        if(is.null(fh)) stop("gmacs_write_prj: ref_season_option = 1 but input$ref_fhit_input is missing (n_fleets x n_seasons matrix of 0/1).")
        fh <- as.matrix(fh)
        if(nrow(fh) != n_fleets) stop(paste0("gmacs_write_prj: ref_fhit_input has ", nrow(fh), " rows; expected one per fleet (", n_fleets, ")."))
        if(!is.null(dat)){
          for(nm in c("n_seasons", "n_season", "nseason", "n_seas")){
            if(!is.null(dat[[nm]]) && ncol(fh) != dat[[nm]]) stop(paste0("gmacs_write_prj: ref_fhit_input has ", ncol(fh), " columns; expected one per season (", dat[[nm]], ")."))
          }
        }
        if(any(!(fh %in% c(0, 1)))) stop("gmacs_write_prj: ref_fhit_input flags must be 0 or 1.")
        out[last + 1,] <- "# ref_fhit_input (rows = fleets, columns = seasons; 1 = fished)"; last <- last + 1
        for(k in 1:n_fleets){
          out[last + 1,] <- paste0(paste(fh[k, ], collapse = " "), " #--", fleet_names[k]); last <- last + 1
        }
      }


    # OFL specifications ----
    r <- write_prj_var(out, last, "spr_target", input$spr_target); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLTier", input$ofl_tier); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLalpha", input$ofl_alpha); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLbeta", input$ofl_beta); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLgamma", input$ofl_gamma); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "ABCBuffer", input$abc_buffer); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Compute_yield_prj", input$compute_yield_prj); out <- r$out; last <- r$last

    # projection material ----
    ## number of projection years is now in gmacs.dat, see gmacs_write_files_dat()
    r <- write_prj_var(out, last, "Project_type", input$project_type); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_Nstrat", input$n_strategies); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Proj_Levels", input$proj_levels); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_bycatch_on", input$bycatch_on); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_replicates", input$mcmc_replicates); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Fixed_prj_Bmsy", input$fixed_bmsy); out <- r$out; last <- r$last

    r <- write_prj_var(out, last, "proj_syr", input$proj_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_nyr", input$proj_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_SexR_syr", input$proj_sexr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_SexR_nyr", input$proj_sexr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_aveF_syr", input$proj_avef_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_aveF_nyr", input$proj_avef_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_M_syr", input$proj_m_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_M_nyr", input$proj_m_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_Prop_syr", input$proj_prop_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_Prop_nyr", input$proj_prop_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_grow_yr", input$proj_grow_yr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_sel_syr", input$proj_sel_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_sel_nyr", input$proj_sel_nyr); out <- r$out; last <- r$last

    # recruitment ----
    # Stock_rec_prj gets a full legend instead of a "# Stock_rec_prj" name line -- no header,
    # legend, then the bare value (matches gmacsbase.TPL exactly).
    out[last + 1,] <- "# Options for the stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    1: Sample recruitments from those for a pre-specified range of years"; last <- last + 1
    out[last + 1,] <- "#    2: Ricker stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    3: Beverton-Holt stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    4: Pre-specified (constant) future recruitment "; last <- last + 1
    out[last + 1,] <- input$stock_rec_prj; last <- last + 1

    r <- write_prj_var(out, last, "Age_at_rec_prj", input$time_to_recruitment); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_futRec_syr", input$fut_rec_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_futRec_nyr", input$fut_rec_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "mean_rec_prj", input$mean_recruitment); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "SigmaR_prj", input$sigma_r); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Prow_prj", input$prow); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Initial_eps", input$initial_eps); out <- r$out; last <- r$last

    # state strategy ----
    r <- write_prj_var(out, last, "Apply_HCR_prj", input$apply_hcr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Apply_StateHCR_prj", input$apply_state_hcr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "NHCRpars", input$n_hcr_pars); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "HCRpars", input$hcr_pars); out <- r$out; last <- r$last

    # MEY inputs ----
    # GMACS always writes these 4 lines, but when Calc_MEY == 0 the whole line (values
    # included) is prefixed with "#", making it a pure comment that contributes zero tokens on
    # re-read -- exactly matching the reader's "only consume these tokens if calc_mey == 1"
    # behavior. Replicate that prefixing exactly, or a round-trip will misalign.
    out[last + 1,] <- "# Inputs for MEY calculation"; last <- last + 1
    is_mey <- isTRUE(input$calc_mey == 1)
    price <- if(is_mey) input$price else rep(0, n_size_bins)
    days_per_f <- if(is_mey) input$days_per_f else rep(0, n_fleets)
    cost_per_day <- if(is_mey) input$cost_per_day else rep(0, n_fleets)
    stock_rec_ref <- if(is_mey) input$stock_rec_ref else 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(price, collapse = " "), "  #--Price (nclass values)"); last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(days_per_f, collapse = " "), "  #--Days per F (nfleet values)"); last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(cost_per_day, collapse = " "), "  #--Cost per day (nfleet values)"); last <- last + 1
    out[last + 1,] <- "# Options for the stock-recruitment relationship for MEY reference points"; last <- last + 1
    out[last + 1,] <- "#    1: Set to mean pre-specified range of years"; last <- last + 1
    out[last + 1,] <- "#    2: Ricker stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    3: Beverton-Holt stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    4: Pre-specified (constant) future recruitment "; last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), stock_rec_ref); last <- last + 1

    # misc ----
    r <- write_prj_var(out, last, "max_prj", input$max_mc_draws); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "full_prj_diag", input$full_prj_diagnostics); out <- r$out; last <- r$last

    # eof ----
    r <- write_prj_var(out, last, "eof_prj", 9999); out <- r$out; last <- r$last

    # write
    writeLines(out[!is.na(out[,1]),], file)

  }
  if(version %in% c("3.00.01", "3.00.02")){

    dat <- NULL
    dat_version <-  version
    if(!is.null(dat_file)){ dat <- gmacs_read_dat(dat_file, version = dat_version, gmacs.dat = gmacs.dat) }
    n_fleets <- if(!is.null(dat)) dat$n_fleets else length(input$f_fixed)
    n_size_bins <- if(!is.null(dat)) dat$n_size_bins else length(input$price)
    fleet_names <- if(!is.null(dat)) dat$fleet_names else paste0("fleet_", 1:n_fleets)

    # ---- helper: write a "# <name>" comment line then the value(s) on the next line ---------
    # Mirrors the WRITEPRJ() macro in gmacsbase.TPL exactly: WRITEPRJ(object) expands to
    # ECHO(object); gmacs_prj << "# " << #object << "\n" << object << endl; -- i.e. a comment
    # line naming the TPL variable, then the value(s) on their own line.
    write_prj_var <- function(out, last, name, value){
      out[last + 1,] <- paste0("# ", name); last <- last + 1
      out[last + 1,] <- paste(value, collapse = " "); last <- last + 1
      list(out = out, last = last)
    }

    # header ----
    out[last + 1,] <- paste0("## GMACS Version ", ifelse(!is.null(input$version), input$version, version), "; Projection File"); last <- last + 1

    # references ----
    r <- write_prj_var(out, last, "Calc_MSY", input$calc_msy); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Calc_MEY", input$calc_mey); out <- r$out; last <- r$last
    # Ffixed: no "# Ffixed" header is written by GMACS -- each fleet gets its own annotated line
    for(k in 1:n_fleets){
      out[last + 1,] <- paste(input$f_fixed[k], "#--", fleet_names[k]); last <- last + 1
    }
    r <- write_prj_var(out, last, "spr_syr", input$spr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_nyr", input$spr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_SexR_syr", input$spr_sexr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_SexR_nyr", input$spr_sexr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_aveF_syr", input$spr_avef_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_aveF_nyr", input$spr_avef_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_M_syr", input$spr_m_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_M_nyr", input$spr_m_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_Prop_syr", input$spr_prop_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_Prop_nyr", input$spr_prop_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_grow_yr", input$spr_grow_yr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_sel_syr", input$spr_sel_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_sel_nyr", input$spr_sel_nyr); out <- r$out; last <- r$last

    # fishing seasons for reference points, OFL and projections (3.00.03+) ----
    # Mirrors gmacsbase.TPL: WRITEPRJ(ref_season_option), then (if 1) a comment line and one
    # row of 0/1 flags per fleet annotated " #--<fleetname>".
    if(version %in% c("3.00.03")){
      ref_opt <- input$ref_season_option
      if(is.null(ref_opt)){
        warning("gmacs_write_prj: input$ref_season_option is missing; writing 0 (GMACS default fishing seasons).")
        ref_opt <- 0
      }
      if(!(ref_opt %in% c(0, 1))) stop(paste0("gmacs_write_prj: ref_season_option must be 0 or 1 (got ", ref_opt, ")"))
      r <- write_prj_var(out, last, "ref_season_option", ref_opt); out <- r$out; last <- r$last
      if(ref_opt == 1){
        fh <- input$ref_fhit_input
        if(is.null(fh)) stop("gmacs_write_prj: ref_season_option = 1 but input$ref_fhit_input is missing (n_fleets x n_seasons matrix of 0/1).")
        fh <- as.matrix(fh)
        if(nrow(fh) != n_fleets) stop(paste0("gmacs_write_prj: ref_fhit_input has ", nrow(fh), " rows; expected one per fleet (", n_fleets, ")."))
        if(!is.null(dat)){
          for(nm in c("n_seasons", "n_season", "nseason", "n_seas")){
            if(!is.null(dat[[nm]]) && ncol(fh) != dat[[nm]]) stop(paste0("gmacs_write_prj: ref_fhit_input has ", ncol(fh), " columns; expected one per season (", dat[[nm]], ")."))
          }
        }
        if(any(!(fh %in% c(0, 1)))) stop("gmacs_write_prj: ref_fhit_input flags must be 0 or 1.")
        out[last + 1,] <- "# ref_fhit_input (rows = fleets, columns = seasons; 1 = fished)"; last <- last + 1
        for(k in 1:n_fleets){
          out[last + 1,] <- paste0(paste(fh[k, ], collapse = " "), " #--", fleet_names[k]); last <- last + 1
        }
      }
    }

    # OFL specifications ----
    r <- write_prj_var(out, last, "spr_target", input$spr_target); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLTier", input$ofl_tier); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLalpha", input$ofl_alpha); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLbeta", input$ofl_beta); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLgamma", input$ofl_gamma); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "ABCBuffer", input$abc_buffer); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Compute_yield_prj", input$compute_yield_prj); out <- r$out; last <- r$last

    # projection material ----
    ## number of projection years is now in gmacs.dat, see gmacs_write_files_dat()
    r <- write_prj_var(out, last, "Project_type", input$project_type); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_Nstrat", input$n_strategies); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Proj_Levels", input$proj_levels); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_bycatch_on", input$bycatch_on); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_replicates", input$mcmc_replicates); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Fixed_prj_Bmsy", input$fixed_bmsy); out <- r$out; last <- r$last

    r <- write_prj_var(out, last, "proj_syr", input$proj_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_nyr", input$proj_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_SexR_syr", input$proj_sexr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_SexR_nyr", input$proj_sexr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_aveF_syr", input$proj_avef_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_aveF_nyr", input$proj_avef_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_M_syr", input$proj_m_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_M_nyr", input$proj_m_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_Prop_syr", input$proj_prop_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_Prop_nyr", input$proj_prop_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_grow_yr", input$proj_grow_yr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_sel_syr", input$proj_sel_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_sel_nyr", input$proj_sel_nyr); out <- r$out; last <- r$last

    # recruitment ----
    # Stock_rec_prj gets a full legend instead of a "# Stock_rec_prj" name line -- no header,
    # legend, then the bare value (matches gmacsbase.TPL exactly).
    out[last + 1,] <- "# Options for the stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    1: Sample recruitments from those for a pre-specified range of years"; last <- last + 1
    out[last + 1,] <- "#    2: Ricker stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    3: Beverton-Holt stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    4: Pre-specified (constant) future recruitment "; last <- last + 1
    out[last + 1,] <- input$stock_rec_prj; last <- last + 1

    r <- write_prj_var(out, last, "Age_at_rec_prj", input$time_to_recruitment); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_futRec_syr", input$fut_rec_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_futRec_nyr", input$fut_rec_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "mean_rec_prj", input$mean_recruitment); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "SigmaR_prj", input$sigma_r); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Prow_prj", input$prow); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Initial_eps", input$initial_eps); out <- r$out; last <- r$last

    # state strategy ----
    r <- write_prj_var(out, last, "Apply_HCR_prj", input$apply_hcr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Apply_StateHCR_prj", input$apply_state_hcr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "NHCRpars", input$n_hcr_pars); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "HCRpars", input$hcr_pars); out <- r$out; last <- r$last

    # MEY inputs ----
    # GMACS always writes these 4 lines, but when Calc_MEY == 0 the whole line (values
    # included) is prefixed with "#", making it a pure comment that contributes zero tokens on
    # re-read -- exactly matching the reader's "only consume these tokens if calc_mey == 1"
    # behavior. Replicate that prefixing exactly, or a round-trip will misalign.
    out[last + 1,] <- "# Inputs for MEY calculation"; last <- last + 1
    is_mey <- isTRUE(input$calc_mey == 1)
    price <- if(is_mey) input$price else rep(0, n_size_bins)
    days_per_f <- if(is_mey) input$days_per_f else rep(0, n_fleets)
    cost_per_day <- if(is_mey) input$cost_per_day else rep(0, n_fleets)
    stock_rec_ref <- if(is_mey) input$stock_rec_ref else 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(price, collapse = " "), "  #--Price (nclass values)"); last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(days_per_f, collapse = " "), "  #--Days per F (nfleet values)"); last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(cost_per_day, collapse = " "), "  #--Cost per day (nfleet values)"); last <- last + 1
    out[last + 1,] <- "# Options for the stock-recruitment relationship for MEY reference points"; last <- last + 1
    out[last + 1,] <- "#    1: Set to mean pre-specified range of years"; last <- last + 1
    out[last + 1,] <- "#    2: Ricker stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    3: Beverton-Holt stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    4: Pre-specified (constant) future recruitment "; last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), stock_rec_ref); last <- last + 1

    # misc ----
    r <- write_prj_var(out, last, "max_prj", input$max_mc_draws); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "full_prj_diag", input$full_prj_diagnostics); out <- r$out; last <- r$last

    # eof ----
    r <- write_prj_var(out, last, "eof_prj", 9999); out <- r$out; last <- r$last

    # write
    writeLines(out[!is.na(out[,1]),], file)

  }
  if(version %in% c("2.20.44")){

    dat <- NULL
    if(!is.null(dat_file)){ dat <- gmacs_read_dat(dat_file, version = version) }
    n_fleets <- if(!is.null(dat)) dat$n_fleets else length(input$f_fixed)
    n_size_bins <- if(!is.null(dat)) dat$n_size_bins else length(input$price)
    fleet_names <- if(!is.null(dat)) dat$fleet_names else paste0("fleet_", 1:n_fleets)

    # ---- helper: write a "# <name>" comment line then the value(s) on the next line ---------
    # Mirrors the WRITEPRJ() macro in gmacsbase.TPL exactly: WRITEPRJ(object) expands to
    # ECHO(object); gmacs_prj << "# " << #object << "\n" << object << endl; -- i.e. a comment
    # line naming the TPL variable, then the value(s) on their own line.
    write_prj_var <- function(out, last, name, value){
      out[last + 1,] <- paste0("# ", name); last <- last + 1
      out[last + 1,] <- paste(value, collapse = " "); last <- last + 1
      list(out = out, last = last)
    }

    # header ----
    out[last + 1,] <- paste0("## GMACS Version ", ifelse(!is.null(input$version), input$version, version), "; Projection File"); last <- last + 1

    # references ----
    r <- write_prj_var(out, last, "Calc_MSY", input$calc_msy); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Calc_MEY", input$calc_mey); out <- r$out; last <- r$last
    # Ffixed: no "# Ffixed" header is written by GMACS -- each fleet gets its own annotated line
    for(k in 1:n_fleets){
      out[last + 1,] <- paste(input$f_fixed[k], "#--", fleet_names[k]); last <- last + 1
    }
    r <- write_prj_var(out, last, "spr_syr", input$spr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_nyr", input$spr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_SexR_syr", input$spr_sexr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_SexR_nyr", input$spr_sexr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_aveF_syr", input$spr_avef_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_aveF_nyr", input$spr_avef_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_M_syr", input$spr_m_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_M_nyr", input$spr_m_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_Prop_syr", input$spr_prop_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_Prop_nyr", input$spr_prop_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_grow_yr", input$spr_grow_yr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_sel_syr", input$spr_sel_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "spr_sel_nyr", input$spr_sel_nyr); out <- r$out; last <- r$last

    # OFL specifications ----
    r <- write_prj_var(out, last, "spr_target", input$spr_target); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLTier", input$ofl_tier); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLalpha", input$ofl_alpha); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLbeta", input$ofl_beta); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "OFLgamma", input$ofl_gamma); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "ABCBuffer", input$abc_buffer); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Compute_yield_prj", input$compute_yield_prj); out <- r$out; last <- r$last

    # projection material ----
    r <- write_prj_var(out, last, "pyr", input$pyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Project_type", input$project_type); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_Nstrat", input$n_strategies); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Proj_Levels", input$proj_levels); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_bycatch_on", input$bycatch_on); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_replicates", input$mcmc_replicates); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Fixed_prj_Bmsy", input$fixed_bmsy); out <- r$out; last <- r$last

    r <- write_prj_var(out, last, "proj_syr", input$proj_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_nyr", input$proj_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_SexR_syr", input$proj_sexr_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_SexR_nyr", input$proj_sexr_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_aveF_syr", input$proj_avef_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_aveF_nyr", input$proj_avef_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_M_syr", input$proj_m_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_M_nyr", input$proj_m_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_Prop_syr", input$proj_prop_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_Prop_nyr", input$proj_prop_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_grow_yr", input$proj_grow_yr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_sel_syr", input$proj_sel_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "proj_sel_nyr", input$proj_sel_nyr); out <- r$out; last <- r$last

    # recruitment ----
    # Stock_rec_prj gets a full legend instead of a "# Stock_rec_prj" name line -- no header,
    # legend, then the bare value (matches gmacsbase.TPL exactly).
    out[last + 1,] <- "# Options for the stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    1: Sample recruitments from those for a pre-specified range of years"; last <- last + 1
    out[last + 1,] <- "#    2: Ricker stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    3: Beverton-Holt stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    4: Pre-specified (constant) future recruitment "; last <- last + 1
    out[last + 1,] <- input$stock_rec_prj; last <- last + 1

    r <- write_prj_var(out, last, "Age_at_rec_prj", input$time_to_recruitment); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_futRec_syr", input$fut_rec_syr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "prj_futRec_nyr", input$fut_rec_nyr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "mean_rec_prj", input$mean_recruitment); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "SigmaR_prj", input$sigma_r); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Prow_prj", input$prow); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Initial_eps", input$initial_eps); out <- r$out; last <- r$last

    # state strategy ----
    r <- write_prj_var(out, last, "Apply_HCR_prj", input$apply_hcr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "Apply_StateHCR_prj", input$apply_state_hcr); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "NHCRpars", input$n_hcr_pars); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "HCRpars", input$hcr_pars); out <- r$out; last <- r$last

    # MEY inputs ----
    # GMACS always writes these 4 lines, but when Calc_MEY == 0 the whole line (values
    # included) is prefixed with "#", making it a pure comment that contributes zero tokens on
    # re-read -- exactly matching the reader's "only consume these tokens if calc_mey == 1"
    # behavior. Replicate that prefixing exactly, or a round-trip will misalign.
    out[last + 1,] <- "# Inputs for MEY calculation"; last <- last + 1
    is_mey <- isTRUE(input$calc_mey == 1)
    price <- if(is_mey) input$price else rep(0, n_size_bins)
    days_per_f <- if(is_mey) input$days_per_f else rep(0, n_fleets)
    cost_per_day <- if(is_mey) input$cost_per_day else rep(0, n_fleets)
    stock_rec_ref <- if(is_mey) input$stock_rec_ref else 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(price, collapse = " "), "  #--Price (nclass values)"); last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(days_per_f, collapse = " "), "  #--Days per F (nfleet values)"); last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), paste(cost_per_day, collapse = " "), "  #--Cost per day (nfleet values)"); last <- last + 1
    out[last + 1,] <- "# Options for the stock-recruitment relationship for MEY reference points"; last <- last + 1
    out[last + 1,] <- "#    1: Set to mean pre-specified range of years"; last <- last + 1
    out[last + 1,] <- "#    2: Ricker stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    3: Beverton-Holt stock-recruitment relationship"; last <- last + 1
    out[last + 1,] <- "#    4: Pre-specified (constant) future recruitment "; last <- last + 1
    out[last + 1,] <- paste0(ifelse(is_mey, "", "# "), stock_rec_ref); last <- last + 1

    # misc ----
    r <- write_prj_var(out, last, "max_prj", input$max_mc_draws); out <- r$out; last <- r$last
    r <- write_prj_var(out, last, "full_prj_diag", input$full_prj_diagnostics); out <- r$out; last <- r$last

    # eof ----
    r <- write_prj_var(out, last, "eof_prj", 9999); out <- r$out; last <- r$last

    # write
    writeLines(out[!is.na(out[,1]),], file)

  }

}
