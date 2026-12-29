#' Read .prj file
#'
#' Load GMACS .prj (projection) file in R
#' @param prj_file NULL. Path to .prj file.
#' @param dat_file NULL. Path to .dat file. Needed to resolve dimensions (number of fleets,
#'   number of size classes) referenced by the .prj file, and to compute the number of
#'   projection years (nproj = pyr - terminal_year).
#' @param version NULL. Character string denoting GMACS version. Default: "2.20.44".
#' @param gmacs.dat NULL. Path to gmacs.dat file. Only used for version 3.00.01 and later, where model dimensions moved from the .dat file to gmacs.dat. If NULL, looks for "gmacs.dat" in the same folder as dat_file.

#' @return List of .prj file contents. Several fields follow a "0 means last model year"
#'   convention in the raw file (e.g. spr_nyr, proj_M_syr) -- this reader stores the raw value
#'   as written (matching what a round-trip write would need), and does not resolve 0 to the
#'   model's terminal year for you. Reads via a whitespace token stream rather than a
#'   line-by-line reader -- unlike most of the .dat file, .prj files mix values packed several
#'   to a line (e.g. Ffixed, one row of nfleet values) with values spread one-per-line (e.g.
#'   HCRpars), so a reader that assumes "one record per line" mis-reads it.
#' @examples gmacs_read_prj(prj_file = "./AIGKC/models/2024/may/EAG/23.1b/EAG_23_1b.prj", dat_file = "./AIGKC/models/2024/may/EAG/23.1b/EAG_23_1b.dat")
#'
#' @author Claude AI
#'
#' @export
#'
gmacs_read_prj <- function(prj_file, dat_file, version = NULL, gmacs.dat = NULL){

  if(is.null(version)){version = "3.00.03"}
  if(version %in% c("3.00.03")){

    options(warn = -1)

    dat <- gmacs_read_dat(dat_file, version = version, gmacs.dat = gmacs.dat)

    # ---- tokenizer -------------------------------------------------------------------------
    # See gmacs_read_ctl() for the rationale: GMACS/ADMB reads .prj files as a whitespace-
    # delimited token stream, not by line, so we tokenize up front and read positionally.
    raw_lines <- readLines(prj_file, warn = FALSE)
    raw_lines <- sub("#.*$", "", raw_lines)                 # strip comments
    toks <- strsplit(paste(raw_lines, collapse = " "), "[[:space:]]+")[[1]]
    toks <- toks[nzchar(toks)]
    pos <- 0
    nx <- function(k = 1){
      if(pos + k > length(toks)) stop("gmacs_read_prj: ran out of tokens while reading the projection file -- check dimensions/version.")
      v <- suppressWarnings(as.numeric(toks[(pos + 1):(pos + k)]))
      pos <<- pos + k
      v
    }

    out <- list()
    out$version <- version

    # references ----

    out$calc_msy <- nx(1)
    out$calc_mey <- nx(1)
    out$f_fixed <- nx(dat$n_fleets)
    v <- nx(2); out$spr_syr <- v[1]; out$spr_nyr <- v[2]
    v <- nx(2); out$spr_sexr_syr <- v[1]; out$spr_sexr_nyr <- v[2]
    v <- nx(2); out$spr_avef_syr <- v[1]; out$spr_avef_nyr <- v[2]
    v <- nx(2); out$spr_m_syr <- v[1]; out$spr_m_nyr <- v[2]
    v <- nx(2); out$spr_prop_syr <- v[1]; out$spr_prop_nyr <- v[2]
    out$spr_grow_yr <- nx(1)
    v <- nx(2); out$spr_sel_syr <- v[1]; out$spr_sel_nyr <- v[2]

    out$ref_season_option <- nx(1)          ## 0 = GMACS default; 1 = user-specified matrix follows
    if(!(out$ref_season_option %in% c(0, 1))) stop(paste0("gmacs_read_prj: ref_season_option must be 0 or 1 (got ", out$ref_season_option, ")"))
    if(out$ref_season_option == 1){
      n_seasons <- .gmacs_n_seasons(dat)
      out$ref_fhit_input <- matrix(nx(dat$n_fleets * n_seasons), nrow = dat$n_fleets, ncol = n_seasons, byrow = TRUE,
                                   dimnames = list(.gmacs_fleet_names(dat), paste0("season_", 1:n_seasons)))
      if(any(!(out$ref_fhit_input %in% c(0, 1)))) stop("gmacs_read_prj: ref_fhit_input flags must be 0 or 1")
    } else {
      out$ref_fhit_input <- NULL
    }

    # OFL specifications ----

    out$spr_target <- nx(1)
    out$ofl_tier <- nx(1)
    out$ofl_alpha <- nx(1)
    out$ofl_beta <- nx(1)
    out$ofl_gamma <- nx(1)
    out$abc_buffer <- nx(1)
    out$compute_yield_prj <- nx(1)

    # projection material ----

    out$nproj <- dat$n_proj                                   ## number of projection years, now in gmacs.dat
    out$pyr <- dat$terminal_year + out$nproj                  ## terminal projection year, no longer in the .prj file
    out$project_type <- nx(1)                                 ## 1 = Fixed F; 2 = proportion of current F; 3 = proportion of directed Fmsy
    out$n_strategies <- nx(1)
    out$proj_levels <- if(out$n_strategies > 0) nx(out$n_strategies) else numeric(0)
    out$bycatch_on <- nx(1)
    out$mcmc_replicates <- nx(1)
    out$fixed_bmsy <- nx(1)

    v <- nx(2); out$proj_syr <- v[1]; out$proj_nyr <- v[2]
    v <- nx(2); out$proj_sexr_syr <- v[1]; out$proj_sexr_nyr <- v[2]
    v <- nx(2); out$proj_avef_syr <- v[1]; out$proj_avef_nyr <- v[2]
    v <- nx(2); out$proj_m_syr <- v[1]; out$proj_m_nyr <- v[2]
    v <- nx(2); out$proj_prop_syr <- v[1]; out$proj_prop_nyr <- v[2]
    out$proj_grow_yr <- nx(1)
    v <- nx(2); out$proj_sel_syr <- v[1]; out$proj_sel_nyr <- v[2]

    # recruitment ----

    out$stock_rec_prj <- nx(1)          ## 1=Mean Rec; 2=Ricker; 3=Beverton-Holt; 4=Pre-specified (constant) future recruitment
    out$time_to_recruitment <- nx(1)
    v <- nx(2); out$fut_rec_syr <- v[1]; out$fut_rec_nyr <- v[2]
    out$mean_recruitment <- nx(1)
    out$sigma_r <- nx(1)
    out$prow <- nx(1)
    out$initial_eps <- nx(1)

    # state strategy ----

    out$apply_hcr <- nx(1)
    out$apply_state_hcr <- nx(1)
    out$n_hcr_pars <- nx(1)
    out$hcr_pars <- if(out$n_hcr_pars > 0) nx(out$n_hcr_pars) else numeric(0)

    # MEY inputs -- only present in the file when calc_mey == 1 ----

    if(out$calc_mey == 1){
      out$price <- nx(dat$n_size_bins)
      out$days_per_f <- nx(dat$n_fleets)
      out$cost_per_day <- nx(dat$n_fleets)
      out$stock_rec_ref <- nx(1)
    } else {
      out$price <- NULL; out$days_per_f <- NULL; out$cost_per_day <- NULL; out$stock_rec_ref <- NULL
    }

    # misc ----

    out$max_mc_draws <- nx(1)
    out$full_prj_diagnostics <- nx(1)

    # eof ----

    eof <- nx(1)
    if(eof == 9999){return(out)} else{stop(paste0("end of file not correct (expected 9999, got ", eof, ") -- ",
                                                  length(toks) - pos, " tokens remaining unread, debug"))}

  }
  if(version %in% c("3.00.01", "3.00.02")){

    options(warn = -1)

    dat <- gmacs_read_dat(dat_file, version = version, gmacs.dat = gmacs.dat)

    # ---- tokenizer -------------------------------------------------------------------------
    # See gmacs_read_ctl() for the rationale: GMACS/ADMB reads .prj files as a whitespace-
    # delimited token stream, not by line, so we tokenize up front and read positionally.
    raw_lines <- readLines(prj_file, warn = FALSE)
    raw_lines <- sub("#.*$", "", raw_lines)                 # strip comments
    toks <- strsplit(paste(raw_lines, collapse = " "), "[[:space:]]+")[[1]]
    toks <- toks[nzchar(toks)]
    pos <- 0
    nx <- function(k = 1){
      if(pos + k > length(toks)) stop("gmacs_read_prj: ran out of tokens while reading the projection file -- check dimensions/version.")
      v <- suppressWarnings(as.numeric(toks[(pos + 1):(pos + k)]))
      pos <<- pos + k
      v
    }

    out <- list()
    out$version <- version

    # references ----

    out$calc_msy <- nx(1)
    out$calc_mey <- nx(1)
    out$f_fixed <- nx(dat$n_fleets)
    v <- nx(2); out$spr_syr <- v[1]; out$spr_nyr <- v[2]
    v <- nx(2); out$spr_sexr_syr <- v[1]; out$spr_sexr_nyr <- v[2]
    v <- nx(2); out$spr_avef_syr <- v[1]; out$spr_avef_nyr <- v[2]
    v <- nx(2); out$spr_m_syr <- v[1]; out$spr_m_nyr <- v[2]
    v <- nx(2); out$spr_prop_syr <- v[1]; out$spr_prop_nyr <- v[2]
    out$spr_grow_yr <- nx(1)
    v <- nx(2); out$spr_sel_syr <- v[1]; out$spr_sel_nyr <- v[2]

    # OFL specifications ----

    out$spr_target <- nx(1)
    out$ofl_tier <- nx(1)
    out$ofl_alpha <- nx(1)
    out$ofl_beta <- nx(1)
    out$ofl_gamma <- nx(1)
    out$abc_buffer <- nx(1)
    out$compute_yield_prj <- nx(1)

    # projection material ----

    out$nproj <- dat$n_proj                                   ## number of projection years, now in gmacs.dat
    out$pyr <- dat$terminal_year + out$nproj                  ## terminal projection year, no longer in the .prj file
    out$project_type <- nx(1)                                 ## 1 = Fixed F; 2 = proportion of current F; 3 = proportion of directed Fmsy
    out$n_strategies <- nx(1)
    out$proj_levels <- if(out$n_strategies > 0) nx(out$n_strategies) else numeric(0)
    out$bycatch_on <- nx(1)
    out$mcmc_replicates <- nx(1)
    out$fixed_bmsy <- nx(1)

    v <- nx(2); out$proj_syr <- v[1]; out$proj_nyr <- v[2]
    v <- nx(2); out$proj_sexr_syr <- v[1]; out$proj_sexr_nyr <- v[2]
    v <- nx(2); out$proj_avef_syr <- v[1]; out$proj_avef_nyr <- v[2]
    v <- nx(2); out$proj_m_syr <- v[1]; out$proj_m_nyr <- v[2]
    v <- nx(2); out$proj_prop_syr <- v[1]; out$proj_prop_nyr <- v[2]
    out$proj_grow_yr <- nx(1)
    v <- nx(2); out$proj_sel_syr <- v[1]; out$proj_sel_nyr <- v[2]

    # recruitment ----

    out$stock_rec_prj <- nx(1)          ## 1=Mean Rec; 2=Ricker; 3=Beverton-Holt; 4=Pre-specified (constant) future recruitment
    out$time_to_recruitment <- nx(1)
    v <- nx(2); out$fut_rec_syr <- v[1]; out$fut_rec_nyr <- v[2]
    out$mean_recruitment <- nx(1)
    out$sigma_r <- nx(1)
    out$prow <- nx(1)
    out$initial_eps <- nx(1)

    # state strategy ----

    out$apply_hcr <- nx(1)
    out$apply_state_hcr <- nx(1)
    out$n_hcr_pars <- nx(1)
    out$hcr_pars <- if(out$n_hcr_pars > 0) nx(out$n_hcr_pars) else numeric(0)

    # MEY inputs -- only present in the file when calc_mey == 1 ----

    if(out$calc_mey == 1){
      out$price <- nx(dat$n_size_bins)
      out$days_per_f <- nx(dat$n_fleets)
      out$cost_per_day <- nx(dat$n_fleets)
      out$stock_rec_ref <- nx(1)
    } else {
      out$price <- NULL; out$days_per_f <- NULL; out$cost_per_day <- NULL; out$stock_rec_ref <- NULL
    }

    # misc ----

    out$max_mc_draws <- nx(1)
    out$full_prj_diagnostics <- nx(1)

    # eof ----

    eof <- nx(1)
    if(eof == 9999){return(out)} else{stop(paste0("end of file not correct (expected 9999, got ", eof, ") -- ",
                                                    length(toks) - pos, " tokens remaining unread, debug"))}

  }
  if(version %in% c("2.20.44")){

    options(warn = -1)

    dat <- gmacs_read_dat(dat_file, version = version)

    # ---- tokenizer -------------------------------------------------------------------------
    # See gmacs_read_ctl() for the rationale: GMACS/ADMB reads .prj files as a whitespace-
    # delimited token stream, not by line, so we tokenize up front and read positionally.
    raw_lines <- readLines(prj_file, warn = FALSE)
    raw_lines <- sub("#.*$", "", raw_lines)                 # strip comments
    toks <- strsplit(paste(raw_lines, collapse = " "), "[[:space:]]+")[[1]]
    toks <- toks[nzchar(toks)]
    pos <- 0
    nx <- function(k = 1){
      if(pos + k > length(toks)) stop("gmacs_read_prj: ran out of tokens while reading the projection file -- check dimensions/version.")
      v <- suppressWarnings(as.numeric(toks[(pos + 1):(pos + k)]))
      pos <<- pos + k
      v
    }

    out <- list()
    out$version <- version

    # references ----

    out$calc_msy <- nx(1)
    out$calc_mey <- nx(1)
    out$f_fixed <- nx(dat$n_fleets)
    v <- nx(2); out$spr_syr <- v[1]; out$spr_nyr <- v[2]
    v <- nx(2); out$spr_sexr_syr <- v[1]; out$spr_sexr_nyr <- v[2]
    v <- nx(2); out$spr_avef_syr <- v[1]; out$spr_avef_nyr <- v[2]
    v <- nx(2); out$spr_m_syr <- v[1]; out$spr_m_nyr <- v[2]
    v <- nx(2); out$spr_prop_syr <- v[1]; out$spr_prop_nyr <- v[2]
    out$spr_grow_yr <- nx(1)
    v <- nx(2); out$spr_sel_syr <- v[1]; out$spr_sel_nyr <- v[2]

    # OFL specifications ----

    out$spr_target <- nx(1)
    out$ofl_tier <- nx(1)
    out$ofl_alpha <- nx(1)
    out$ofl_beta <- nx(1)
    out$ofl_gamma <- nx(1)
    out$abc_buffer <- nx(1)
    out$compute_yield_prj <- nx(1)

    # projection material ----

    out$pyr <- nx(1)                                          ## terminal projection year
    out$nproj <- out$pyr - dat$terminal_year                  ## number of projection years -- see gmacs_read_ctl(n_proj_yrs)
    out$project_type <- nx(1)                                 ## 1 = Fixed F; 2 = proportion of current F
    out$n_strategies <- nx(1)
    out$proj_levels <- if(out$n_strategies > 0) nx(out$n_strategies) else numeric(0)
    out$bycatch_on <- nx(1)
    out$mcmc_replicates <- nx(1)
    out$fixed_bmsy <- nx(1)

    v <- nx(2); out$proj_syr <- v[1]; out$proj_nyr <- v[2]
    v <- nx(2); out$proj_sexr_syr <- v[1]; out$proj_sexr_nyr <- v[2]
    v <- nx(2); out$proj_avef_syr <- v[1]; out$proj_avef_nyr <- v[2]
    v <- nx(2); out$proj_m_syr <- v[1]; out$proj_m_nyr <- v[2]
    v <- nx(2); out$proj_prop_syr <- v[1]; out$proj_prop_nyr <- v[2]
    out$proj_grow_yr <- nx(1)
    v <- nx(2); out$proj_sel_syr <- v[1]; out$proj_sel_nyr <- v[2]

    # recruitment ----

    out$stock_rec_prj <- nx(1)          ## 1=Mean Rec; 2=Ricker; 3=Beverton-Holt; 4=Pre-specified (constant) future recruitment
    out$time_to_recruitment <- nx(1)
    v <- nx(2); out$fut_rec_syr <- v[1]; out$fut_rec_nyr <- v[2]
    out$mean_recruitment <- nx(1)
    out$sigma_r <- nx(1)
    out$prow <- nx(1)
    out$initial_eps <- nx(1)

    # state strategy ----

    out$apply_hcr <- nx(1)
    out$apply_state_hcr <- nx(1)
    out$n_hcr_pars <- nx(1)
    out$hcr_pars <- if(out$n_hcr_pars > 0) nx(out$n_hcr_pars) else numeric(0)

    # MEY inputs -- only present in the file when calc_mey == 1 ----

    if(out$calc_mey == 1){
      out$price <- nx(dat$n_size_bins)
      out$days_per_f <- nx(dat$n_fleets)
      out$cost_per_day <- nx(dat$n_fleets)
      out$stock_rec_ref <- nx(1)
    } else {
      out$price <- NULL; out$days_per_f <- NULL; out$cost_per_day <- NULL; out$stock_rec_ref <- NULL
    }

    # misc ----

    out$max_mc_draws <- nx(1)
    out$full_prj_diagnostics <- nx(1)

    # eof ----

    eof <- nx(1)
    if(eof == 9999){return(out)} else{stop(paste0("end of file not correct (expected 9999, got ", eof, ") -- ",
                                                    length(toks) - pos, " tokens remaining unread, debug"))}

  } else {
    stop(paste0("gmacs_read_prj: version ", version, " is not supported. Currently only \"2.20.44\", \"3.00.01\", and \"3.00.02\" are implemented."))
  }

}
