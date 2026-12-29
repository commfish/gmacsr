#' Read .ctl file
#'
#' Load GMACS .ctl file in R
#' @param ctl_file NULL. Path to .ctl file.
#' @param dat_file NULL. Path to .dat file. Needed to resolve dimensions (sex, shell, maturity,
#'   size bins, fleets) referenced by the .ctl file.
#' @param version NULL. Character string denoting GMACS version. Default: "2.20.44". The reader
#'   auto-detects and upgrades two common legacy control-file layouts that predate the 2.20.44
#'   format: (1) files with no "environmental treatments" section and a 17-value general-controls
#'   block, and (2) theta (leading parameter) lines with only 7 columns (no block/env-link/RW
#'   columns). Detected legacy inputs are read correctly and backfilled with 2.20.44-equivalent
#'   defaults so gmacs_write_ctl() can always write current-format output.
#' @param n_proj_yrs 0. Number of projection years used by the model's GMACS projection (.prj)
#'   file. GMACS sizes some year-indexed control-file inputs (currently: the weight-at-length
#'   matrix when lw_type == 3) using (nyrRetro + nproj + 1 - syr + 1), where nproj is the number
#'   of projection years -- a quantity that lives in the .prj file, not the .dat file, so
#'   gmacs_read_dat() has no way to supply it. Ignored if prj_file is supplied (nproj is then
#'   read directly from the .prj file); set this manually only if you don't have a .prj file.
#' @param prj_file NULL. Path to the model's .prj (projection) file, if available. When
#'   supplied, gmacs_read_prj() is used to read it and nproj (= pyr - terminal_year) is used
#'   in place of n_proj_yrs automatically -- this is the preferred way to handle lw_type == 3
#'   weight-at-length matrices rather than guessing n_proj_yrs by hand.
#' @param gmacs.dat NULL. Path to gmacs.dat file. Only used for version 3.00.01 and later, where model dimensions moved from the .dat file to gmacs.dat. If NULL, looks for "gmacs.dat" in the same folder as dat_file.

#' @return List of .ctl file contents. Parameter blocks (theta/growth/natural mortality/
#'   selectivity/retention/catchability/additional cv) are split into `main` (the base
#'   parameter line(s) as they appear for each parameter) and `extra` (the additional lines
#'   read when a parameter uses a block group or an environmental link) tibbles, matching the
#'   order the ADMB TPL code (gmacsbase.TPL) reads them in. LIKELY STILL CONTAINS BUGS -- some
#'   rarely-used options (e.g. spline natural mortality, pre-specified growth-transition
#'   matrices) are not fully supported and will stop with an informative message rather than
#'   silently mis-parse the file.
#' @examples gmacs_read_ctl(ctl_file = "./AIGKC/models/2024/may/EAG/23.1b/EAG_23_1b.ctl", dat_file = "./AIGKC/models/2024/may/EAG/23.1b/EAG_23_1b.dat")
#'
#' @author Claude AI
#'
#'
#' @export
#'
gmacs_read_ctl <- function(ctl_file, dat_file, version = NULL, n_proj_yrs = 0, prj_file = NULL, gmacs.dat = NULL){

  if(is.null(version)){version = "3.00.03"}
  if(version %in% c("3.00.03")){

    options(warn = -1)

    dat <- gmacs_read_dat(dat_file, version = version, gmacs.dat = gmacs.dat)

    # number of projection years and retro peels are in gmacs.dat (n_proj_yrs and prj_file are not needed)
    n_proj_yrs <- dat$n_proj
    last_yr <- dat$terminal_year - dat$nyr_retro

    # ---- tokenizer -------------------------------------------------------------------------
    # GMACS/ADMB reads .ctl files as a whitespace-delimited stream of tokens -- it does NOT
    # care about line breaks. Some real control files pack several records on one line (e.g.
    # a block-group's start/end year pairs) or spread one record across many lines (e.g. a
    # pre-specified probability-at-size matrix, one row of the matrix per line). A row/column
    # reader breaks on files like that, so we tokenize the whole file up front and read
    # positionally instead.
    raw_lines <- readLines(ctl_file, warn = FALSE)
    raw_lines <- sub("#.*$", "", raw_lines)                 # strip comments
    toks <- strsplit(paste(raw_lines, collapse = " "), "[[:space:]]+")[[1]]
    toks <- toks[nzchar(toks)]
    pos <- 0
    nx <- function(k = 1){
      if(pos + k > length(toks)) stop("gmacs_read_ctl: ran out of tokens while reading the control file -- check dimensions/version.")
      v <- suppressWarnings(as.numeric(toks[(pos + 1):(pos + k)]))
      pos <<- pos + k
      v
    }

    # ---- helper: safely resolve how many parameters an environmental link needs -----------
    # A parameter's Env_L/Env_vr columns can be nonzero even in files that predate (or don't
    # use) the global "environmental treatments" section this reader relies on to know how
    # many parameters each treatment needs. Rather than let that produce a cryptic
    # "non-numeric matrix extent" error deep in matrix(), fail with a clear explanation.
    # ---- helper: safely resolve how many blocks a block group contains --------------------
    # Same rationale as env_par_count() above: main$block[i] (or the equivalent control-matrix
    # column) should index into blocks_per_group, but if it doesn't -- e.g. a genuinely
    # unsupported block configuration, or upstream token misalignment from a section this
    # reader doesn't yet handle correctly -- blocks_per_group[idx] silently returns NA, and
    # 1:NA fails deep inside with an uninformative "NA/NaN argument" error. Fail clearly instead.
    block_count <- function(idx, context){
      if(is.na(idx) || idx < 1 || idx > length(blocks_per_group)){
        stop(paste0("gmacs_read_ctl: ", context, " references block group ", idx, ", which doesn't exist ",
                    "(the file defines ", length(blocks_per_group), " block group(s)). This usually means either ",
                    "the file uses a block configuration this reader doesn't support, or an earlier section was ",
                    "misread and the token stream has drifted out of alignment -- check the section just before this one."))
      }
      blocks_per_group[idx]
    }

    env_par_count <- function(idx, context){
      if(is.null(n_env_par) || idx < 1 || idx > length(n_env_par)){
        stop(paste0("gmacs_read_ctl: ", context, " uses an environmental link (Env_L/Env_vr) that doesn't ",
                    "correspond to a treatment in the file's environmental-treatments section (or the file ",
                    "has none, e.g. a pre-2.20.32 file using an older, unsupported environmental-link scheme). ",
                    "Cannot determine how many extra parameter lines to read."))
      }
      n_env_par[idx]
    }

    out <- list()
    out$version <- version

    # ---- helper: read a "main pars" + "extra pars" parameter group --------------------------
    # Mirrors the ADMB pattern used throughout gmacsbase.TPL: read n_par "main" lines of 14
    # columns (initial, lower_bound, upper_bound, prior_type, prior_1, prior_2, phase, block,
    # blk_fn, env_l, env_vr, rw, rw_blk, rw_sigma), then -- in parameter order -- read any
    # "extra" 8-column lines (initial, lower_bound, upper_bound, prior_type, prior_1, prior_2,
    # phase, relative) triggered by block (one extra line per block in the block group) or by
    # an environmental link (one extra line per environmental parameter for that treatment).
    read_main_extra <- function(par_names, blocks_per_group, n_env_par){
      n_par <- length(par_names)
      main <- matrix(nrow = n_par, ncol = 14)
      for(i in 1:n_par){ main[i,] <- nx(14) }
      main <- as_tibble(main) %>%
        rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                      "phase", "block", "blk_fn", "env_l", "env_vr", "rw", "rw_blk", "rw_sigma")) %>%
        mutate(par = par_names)

      extra <- tibble(initial = numeric(0), lower_bound = numeric(0), upper_bound = numeric(0),
                      prior_type = numeric(0), prior_1 = numeric(0), prior_2 = numeric(0),
                      phase = numeric(0), relative = numeric(0), par = character(0))
      for(i in 1:n_par){
        if(main$block[i] > 0){
          nb <- block_count(main$block[i], paste0("parameter '", main$par[i], "'"))
          tmp <- matrix(nrow = nb, ncol = 8)
          for(j in 1:nb){ tmp[j,] <- nx(8) }
          as_tibble(tmp) %>%
            rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                          "phase", "relative")) %>%
            mutate(par = paste0(main$par[i], "_block_group_", main$block[i], "_block_", 1:nb)) %>%
            bind_rows(extra, .) -> extra
        }
        if(main$env_l[i] > 0){
          ne <- env_par_count(main$env_vr[i], paste0("parameter '", main$par[i], "'"))
          tmp <- matrix(nrow = ne, ncol = 8)
          for(j in 1:ne){ tmp[j,] <- nx(8) }
          as_tibble(tmp) %>%
            rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                          "phase", "relative")) %>%
            mutate(par = paste0("env_link_", main$par[i], "_par_", 1:ne)) %>%
            bind_rows(extra, .) -> extra
        }
      }
      list(main = main, extra = extra)
    }

    # block structure ----

    n_block_groups <- nx(1)
    blocks_per_group <- if(n_block_groups > 0) nx(n_block_groups) else numeric(0)
    n_blocks_total <- sum(blocks_per_group)
    blocks <- matrix(nrow = n_blocks_total, ncol = 2)
    for(i in seq_len(n_blocks_total)){ blocks[i,] <- nx(2) }
    if(n_block_groups > 0){
      out$block_structure <- tibble(block_group = rep(1:n_block_groups, blocks_per_group),
                                    l_blk = blocks[,1], u_blk = blocks[,2])
    } else {
      out$block_structure <- tibble(block_group = numeric(0), l_blk = numeric(0), u_blk = numeric(0))
    }

    # environmental setup ----

    out$n_env_treatments <- nx(1)
    n_env_link <- if(out$n_env_treatments > 0) nx(out$n_env_treatments) else numeric(0)
    out$env_link_nums <- if(length(n_env_link) > 0) n_env_link else NULL
    env_specs <- tibble(treatment = numeric(0), link = numeric(0), env_index = numeric(0),
                        power = numeric(0), zscore_start = numeric(0), zscore_end = numeric(0))
    if(out$n_env_treatments > 0){
      for(ii in 1:out$n_env_treatments){
        for(jj in 1:n_env_link[ii]){
          vals <- nx(4)
          env_specs <- bind_rows(env_specs, tibble(treatment = ii, link = jj, env_index = vals[1],
                                                   power = vals[2], zscore_start = vals[3], zscore_end = vals[4]))
        }
      }
    }
    out$env_specs <- env_specs
    # number of parameters per treatment is the sum of the powers across links
    n_env_par <- sapply(seq_len(out$n_env_treatments), function(ii) sum(env_specs$power[env_specs$treatment == ii]))

    # general controls ----

    ## terminal molt moved from 3rd to 18th
    model_controls <- nx(19)
    out$first_yr_rec <- model_controls[1]
    out$last_yr_rec <- model_controls[2]
    out$rec_phase <- model_controls[3]
    out$rec_sex_ratio_phase <- model_controls[4]
    out$init_conditions_type <- model_controls[5]
    out$ref_size_class <- model_controls[6]
    out$spr_lambda <- model_controls[7]
    out$stock_recruit_relationship <- model_controls[8]
    out$use_yr_avg_sex_ratio <- model_controls[9]
    out$years_to_compute_equilibria <- model_controls[10]
    out$dev_phase <- model_controls[11]
    out$first_bias_correction <- model_controls[12]
    out$first_full_bias_correction <- model_controls[13]
    out$last_full_bias_correction <- model_controls[14]
    out$last_bias_correction <- model_controls[15]
    out$recruitment_size_distribution_option <- model_controls[16]
    out$terminal_molt <- model_controls[17]
    out$copy_growth_males_to_females <- model_controls[18]

    # thetas ----

    ntheta <- 3 + 2 * dat$n_sex + 5
    nthetatest <- 0
    if(out$init_conditions_type == 1){nthetatest <- dat$n_fleets}
    if(out$init_conditions_type == 2){nthetatest <- dat$n_size_bins * dat$n_sex * dat$n_maturity * dat$n_shell}
    if(out$init_conditions_type == 3){nthetatest <- (dat$n_size_bins * dat$n_sex * dat$n_maturity * dat$n_shell - 1)}
    if(out$init_conditions_type == 5){nthetatest <- 0}
    ntheta <- ntheta + nthetatest

    theta_names <- c("log_R0", "log_Rini", "log_Rbar",
                     expand_grid(sex = 1:dat$n_sex, prefix = c("rec_a_sex_", "rec_b_sex_")) %>%
                       mutate(par = paste0(prefix, sex)) %>% pull(par),
                     "log_sigmaR", "steepness", "rho", "logit_mean_sex_ratio", "log_sigma_sex_ratio")
    if(nthetatest > 0){
      if(out$init_conditions_type == 1){
        theta_names <- c(theta_names, paste0("log_finit_fleet_", 1:dat$n_fleets))
      }
      if(out$init_conditions_type %in% c(2,3)){
        extra_names <- expand_grid(prefix = "initial_logN",
                                   sex = paste0("_sex_", 1:dat$n_sex),
                                   maturity = paste0("_maturity_", 1:dat$n_maturity),
                                   shell = paste0("_shell_", 1:dat$n_shell),
                                   class = paste0("_class_", 1:dat$n_size_bins)) %>%
          mutate(par = paste0(prefix, sex, maturity, shell, class)) %>% pull(par)
        if(out$init_conditions_type == 3) extra_names <- extra_names[-out$ref_size_class]
        theta_names <- c(theta_names, extra_names)
      }
    }

    tmp <- read_main_extra(theta_names, blocks_per_group, n_env_par)
    out$thetas <- list(main = tmp$main, extra = tmp$extra)

    # allometry ----

    out$lw_type <- nx(1)
    if(out$lw_type == 1){
      n_lw <- dat$n_sex * dat$n_maturity
      tmp <- matrix(nrow = n_lw, ncol = 2)
      for(i in 1:n_lw){ tmp[i,] <- nx(2) }
      out$allometry_pars <- as_tibble(tmp) %>% rename_all(~c("alpha","beta")) %>%
        bind_cols(expand_grid(sex = 1:dat$n_sex, maturity = 1:dat$n_maturity), .)
      out$allometry <- NULL
    }
    if(out$lw_type %in% c(2,3)){
      lw_dim <- dat$n_sex * dat$n_maturity
      if(out$lw_type == 3){lw_dim <- lw_dim * (length(dat$start_year:last_yr) + n_proj_yrs + 1)}
      tmp <- matrix(nrow = lw_dim, ncol = dat$n_size_bins)
      for(i in 1:lw_dim){ tmp[i,] <- nx(dat$n_size_bins) }
      tmp <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)]))
      if(out$lw_type == 2){
        out$allometry <- tmp %>%
          bind_cols(expand_grid(sex = 1:dat$n_sex, maturity = 1:dat$n_maturity), .) %>%
          pivot_longer(3:ncol(.), names_to = "size", values_to = "wt") %>% mutate(size = as.numeric(size))
      }
      if(out$lw_type == 3){
        out$allometry <- tmp %>%
          bind_cols(expand_grid(sex = 1:dat$n_sex, maturity = 1:dat$n_maturity, year = dat$start_year:(last_yr + n_proj_yrs + 1)), .) %>%
          pivot_longer(4:ncol(.), names_to = "size", values_to = "wt") %>% mutate(size = as.numeric(size))
      }
      out$allometry_pars <- NULL
    }

    # maturity, legal ----

    tmp <- matrix(nrow = dat$n_sex, ncol = dat$n_size_bins)
    for(i in 1:dat$n_sex){ tmp[i,] <- nx(dat$n_size_bins) }
    out$maturity <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
      mutate(sex = 1:dat$n_sex) %>% pivot_longer(1:(ncol(.)-1), names_to = "size", values_to = "maturity") %>%
      mutate(size = as.numeric(size))

    tmp <- matrix(nrow = dat$n_sex, ncol = dat$n_size_bins)
    for(i in 1:dat$n_sex){ tmp[i,] <- nx(dat$n_size_bins) }
    out$legal <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
      mutate(sex = 1:dat$n_sex) %>% pivot_longer(1:(ncol(.)-1), names_to = "size", values_to = "legal") %>%
      mutate(size = as.numeric(size))

    # growth parameter controls ----

    out$n_size_class_rec <- nx(dat$n_sex)
    out$use_func_maturity <- nx(1)

    growth_controls <- matrix(0, nrow = 3 * dat$n_sex, ncol = 3)
    for(i in 1:dat$n_sex){growth_controls[i,] <- nx(3)}
    for(i in 1:dat$n_sex){v <- nx(2); growth_controls[dat$n_sex + i, c(1,3)] <- v}
    if(dat$n_maturity == 2){
      for(i in 1:dat$n_sex){v <- nx(2); growth_controls[2*dat$n_sex + i, c(1,3)] <- v}
    }
    n_growth_rows <- if(dat$n_maturity == 2) 3 * dat$n_sex else 2 * dat$n_sex
    growth_controls <- growth_controls[1:n_growth_rows, , drop = FALSE]
    out$growth_controls <- as_tibble(growth_controls) %>%
      rename_all(~c("type_1", "type_2", "block")) %>%
      mutate(component = rep(c("growth_transition", "molt_probability", "mature_probability"), each = dat$n_sex)[1:n_growth_rows],
             sex = rep(1:dat$n_sex, 3)[1:n_growth_rows]) %>%
      dplyr::select(component, sex, type_1, type_2, block)

    n_growth_groups <- if(dat$n_maturity == 2) 3*dat$n_sex else 2*dat$n_sex

    n_par_growth <- rep(0, n_growth_groups)
    for(ig in 1:n_growth_groups){
      if(ig <= dat$n_sex){
        t1 <- growth_controls[ig,1]; t2 <- growth_controls[ig,2]
        if(t1 %in% c(5,6)) {n_par_growth[ig] <- 3}
        else if(t1 == 7) {n_par_growth[ig] <- 4}
        else if(t1 %in% c(1,2)) {n_par_growth[ig] <- 0} # pre-specified matrix, handled separately below
        else if(t2 == 1) {n_par_growth[ig] <- 3}
        else if(t2 == 4) {n_par_growth[ig] <- 3}
        else if(t2 == 5) {n_par_growth[ig] <- 5}
        else if(t2 %in% c(2,3)) {n_par_growth[ig] <- dat$n_size_bins + 1}
        else {n_par_growth[ig] <- 0}
      }
      if(ig > dat$n_sex & ig <= 2*dat$n_sex){
        t1 <- growth_controls[ig,1]
        if(t1 == 2) {n_par_growth[ig] <- 2}
        else if(t1 == 3) {n_par_growth[ig] <- dat$n_size_bins}
        else {n_par_growth[ig] <- 0} # includes t1 %in% c(0,1): pre-specified / constant -- no estimated pars
      }
      if(ig > 2*dat$n_sex & ig <= 3*dat$n_sex){
        t1 <- growth_controls[ig,1]
        if(t1 == 2) {n_par_growth[ig] <- 2}
        else if(t1 == 3) {n_par_growth[ig] <- dat$n_size_bins}
        else {n_par_growth[ig] <- 0}
      }
    }

    growth_pars <- list()
    for(ig in 1:n_growth_groups){
      if(n_par_growth[ig] > 0){
        comp <- if(ig <= dat$n_sex) "growth_transition" else if (ig <= 2*dat$n_sex) "molt_probability" else "mature_probability"
        h <- ((ig - 1) %% dat$n_sex) + 1
        nm <- paste0(comp, "_sex_", h, "_par_", 1:n_par_growth[ig])
        tmp <- read_main_extra(nm, blocks_per_group, n_env_par)
        growth_pars[[paste0(comp, "_sex_", h)]] <- list(main = tmp$main, extra = tmp$extra)
      }
    }
    out$growth_pars <- growth_pars

    # custom (pre-specified) growth-transition / molt / mature probability matrices ----
    # One matrix (growth) or row (molt, mature probability) is read for the base period plus each
    # block of the block group in growth_controls. `year` is the first year each one applies to.
    first_years <- function(block_group){
      yrs <- dat$start_year:(last_yr + n_proj_yrs + 1)
      pointer <- rep(1, length(yrs))
      if(block_group > 0){
        blks <- out$block_structure[out$block_structure$block_group == block_group,]
        for(i in seq_len(nrow(blks))){
          u_blk <- ifelse(blks$u_blk[i] == 0, last_yr + n_proj_yrs, blks$u_blk[i])
          pointer[yrs >= blks$l_blk[i] & yrs <= u_blk] <- i + 1
        }
      }
      yrs[!duplicated(pointer)]
    }
    size_names <- dat$size_bins[-length(dat$size_bins)]
    custom_matrices <- list()
    for(h in 1:dat$n_sex){
      if(growth_controls[h, 1] %in% c(1,2)){ # pre-specified growth-transition or size-transition matrix
        n_bin <- dat$max_size_bin[h]
        yrs <- first_years(growth_controls[h, 3])
        for(y in 1:length(yrs)){
          tmp <- matrix(nrow = n_bin, ncol = n_bin)
          for(i in 1:n_bin){ tmp[i,] <- nx(n_bin) }
          nm <- paste0("growth_transition_sex_", h)
          if(length(yrs) > 1){nm <- paste0(nm, "_year_", yrs[y])}
          custom_matrices[[nm]] <- as_tibble(tmp) %>%
            rename_all(~as.character(size_names[1:n_bin])) %>%
            mutate(premolt_size = size_names[1:n_bin]) %>% dplyr::select(premolt_size, everything())
        }
      }
    }
    for(ig in (dat$n_sex + 1):n_growth_groups){
      if(growth_controls[ig, 1] == 0){ # pre-specified molt or mature probability
        h <- ((ig - 1) %% dat$n_sex) + 1
        n_bin <- dat$max_size_bin[h]
        yrs <- first_years(growth_controls[ig, 3])
        tmp <- matrix(nrow = length(yrs), ncol = n_bin)
        for(i in 1:nrow(tmp)){ tmp[i,] <- nx(n_bin) }
        comp <- if(ig <= 2*dat$n_sex) "molt_probability" else "mature_probability"
        custom_matrices[[paste0(comp, "_sex_", h)]] <- as_tibble(tmp) %>%
          rename_all(~as.character(size_names[1:n_bin])) %>%
          mutate(year = yrs) %>% dplyr::select(year, everything())
      }
    }
    out$growth_custom_matrices <- if(length(custom_matrices) > 0) custom_matrices else NULL

    # natural mortality controls ----

    n_m_groups <- dat$n_maturity * dat$n_sex
    m_controls <- matrix(nrow = n_m_groups, ncol = 13)
    for(i in 1:n_m_groups){ m_controls[i,] <- nx(13) }
    out$natural_mortality_controls <- as_tibble(m_controls) %>%
      rename_all(~c("relative", "type", "extra", "brkpts", "mirror", "block", "block_fn",
                    "env_l", "env_vr", "rw", "rw_blk", "sigma_rw", "mirror_rw")) %>%
      mutate(sex = rep(1:dat$n_sex, each = dat$n_maturity), maturity = rep(1:dat$n_maturity, dat$n_sex)) %>%
      dplyr::select(sex, maturity, everything())

    max_m_breaks <- max(m_controls[,4])
    m_breaks <- NULL
    if(max_m_breaks > 0){
      m_breaks <- list()
      for(ig in 1:n_m_groups){
        if(m_controls[ig,4] > 0){ m_breaks[[ig]] <- nx(m_controls[ig,4]) }
      }
    }
    out$m_breaks <- m_breaks

    if(any(m_controls[,2] == 1)) stop("gmacs_read_ctl: spline-based natural mortality (M type = 1) is not yet supported.")

    m_par_names <- NULL
    for(h in 1:dat$n_sex){
      for(m in 1:dat$n_maturity){
        ig <- (h - 1) * dat$n_maturity + m
        if(m_controls[ig, 5] == 0){
          m_par_names <- c(m_par_names, paste0("M_base_sex_", h, "_maturity_", m))
          if(m_controls[ig, 4] > 0){
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_breakpoint_", 1:m_controls[ig,4]))
          }
          if(m_controls[ig, 6] > 0){
            nb <- block_count(m_controls[ig, 6], paste0("natural mortality (sex ", h, ", maturity ", m, ")"))
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_block_group_", m_controls[ig,6], "_block_", 1:nb))
          }
          if(m_controls[ig, 8] != 0){
            ne <- env_par_count(m_controls[ig, 9], paste0("natural mortality (sex ", h, ", maturity ", m, ")"))
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_env_link_par_", 1:ne))
          }
        }
      }
    }
    n_Mpar <- length(m_par_names)
    tmp <- matrix(nrow = n_Mpar, ncol = 7)
    for(i in 1:n_Mpar){ tmp[i,] <- nx(7) }
    out$natural_mortality_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = m_par_names)

    # natural mortality taus ----

    ## natural mortality per season input, moved here from the .dat file (1 = vector by season, 2 = matrix by year and season)
    out$nat_m_input_type <- nx(1)
    yrs <- dat$start_year:dat$terminal_year
    tmp <- matrix(nrow = length(yrs), ncol = dat$n_season)
    if(out$nat_m_input_type == 1){ v <- nx(dat$n_season); for(i in 1:nrow(tmp)){ tmp[i,] <- v } }
    if(out$nat_m_input_type == 2){ for(i in 1:nrow(tmp)){ tmp[i,] <- nx(dat$n_season) } }
    as_tibble(tmp) %>%
      rename_all(~paste("season", 1:dat$n_season, sep = "_")) %>%
      mutate(year = yrs) %>% dplyr::select(year, everything()) -> out$tau

    # selectivity / retention parameter controls ----

    slx_bsex <- matrix(nrow = 2, ncol = dat$n_fleets)
    slx_type <- matrix(nrow = 2*dat$n_sex, ncol = dat$n_fleets)
    slx_extra <- matrix(nrow = 2*dat$n_sex, ncol = dat$n_fleets)
    slx_max_at_1 <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    slx_1_at_size <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    slx_nret <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    ret_max <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)

    slx_bsex[1,] <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_type[h,] <- nx(dat$n_fleets)}
    slx_include <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_extra[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_max_at_1[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_1_at_size[h,] <- nx(dat$n_fleets)}

    slx_bsex[2,] <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_type[dat$n_sex+h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_nret[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_extra[dat$n_sex+h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){ret_max[h,] <- nx(dat$n_fleets)}

    out$selectivity_options <- list(sex_specific_selectivity = slx_bsex[1,], sex_specific_retention = slx_bsex[2,],
                                    selectivity_type = slx_type[1:dat$n_sex,,drop=FALSE],
                                    retention_type = slx_type[(dat$n_sex+1):(2*dat$n_sex),,drop=FALSE],
                                    selectivity_within_another_fleet = slx_include,
                                    selectivity_extra_pars = slx_extra[1:dat$n_sex,,drop=FALSE],
                                    retention_extra_pars = slx_extra[(dat$n_sex+1):(2*dat$n_sex),,drop=FALSE],
                                    max_selectivity_at_1 = slx_max_at_1, size_class_selectivity_1 = slx_1_at_size,
                                    retention_flag = slx_nret, estimate_max_retention = ret_max)

    n_par_selex <- function(type_code, extra_val, nclass){
      if(type_code < 0) return(0)
      if(type_code == 0) return(nclass)
      if(type_code == 1) return(extra_val)
      if(type_code == 2) return(2)
      if(type_code == 3) return(2)
      if(type_code == 4) return(3)
      if(type_code == 5) return(0) # flat = 0 -- fixed internally, not read from file
      if(type_code == 6) return(0) # flat = 1 -- fixed internally, not read from file
      if(type_code == 7) return(4)
      if(type_code == 8) return(2 + extra_val)
      if(type_code == 9) return(2 * extra_val)
      if(type_code == 10) return(1)
      if(type_code == 11) return(0)
      if(type_code == 12) return(2 * extra_val)
      if(type_code == 13) return(5)
      if(type_code == 14) return(2)
      if(type_code == 15) return(5)
      return(0)
    }

    sel_pars <- list(); ret_pars <- list()
    for(it in 1:2){
      for(h in 1:dat$n_sex){
        for(k in 1:dat$n_fleets){
          ipnt <- (it - 1) * dat$n_sex + h
          np <- n_par_selex(slx_type[ipnt, k], slx_extra[h, k], dat$n_size_bins)
          if(it == 2){np <- np + ret_max[h, k]} # extra parameter when max retention is estimated
          bsex <- slx_bsex[it, k]
          if(np > 0 & (bsex == 1 | h == 1)){
            base <- if(it == 1) paste0("sel_fleet_", k, "_sex_", h) else paste0("ret_fleet_", k, "_sex_", h)
            nm <- paste0(base, "_par_", 1:np)
            tmp <- read_main_extra(nm, blocks_per_group, n_env_par)
            if(it == 1){ sel_pars[[base]] <- list(main = tmp$main, extra = tmp$extra) }
            else { ret_pars[[base]] <- list(main = tmp$main, extra = tmp$extra) }
          }
        }
      }
    }
    out$selectivity_pars <- sel_pars
    out$retention_pars <- ret_pars

    # pre-specified selectivity / retention, one row per year (start_year to terminal_year + 1)
    custom_slx <- list()
    for(it in 1:2){
      for(h in 1:dat$n_sex){
        for(k in 1:dat$n_fleets){
          if(slx_type[(it - 1) * dat$n_sex + h, k] == 11){
            yrs <- dat$start_year:(dat$terminal_year + 1)
            tmp <- matrix(nrow = length(yrs), ncol = dat$n_size_bins)
            for(i in 1:nrow(tmp)){ tmp[i,] <- nx(dat$n_size_bins) }
            custom_slx[[paste0(c("sel", "ret")[it], "_fleet_", k, "_sex_", h)]] <- as_tibble(tmp) %>%
              rename_all(~as.character(size_names)) %>%
              mutate(year = yrs) %>% dplyr::select(year, everything())
          }
        }
      }
    }
    out$selectivity_custom <- if(length(custom_slx) > 0) custom_slx else NULL

    if(any(slx_type == 9) | any(slx_type == 12)) {
      warning("gmacs_read_ctl: cubic-spline selectivity (types 9/12) detected -- knot vs. value parameters are not distinguished in the output, only their combined count.")
    }

    # catchability controls ----

    n_surveys <- dat$n_index_series
    q_controls <- matrix(nrow = n_surveys, ncol = 10)
    for(i in 1:n_surveys){ q_controls[i,] <- nx(10) }
    out$catchability_options <- as_tibble(q_controls) %>%
      rename_all(~c("analytic", "lambda", "emphasis", "mirror", "block", "env_l", "env_vr", "rw", "rw_blk", "sigma_rw")) %>%
      bind_cols(tibble(index_series = 1:n_surveys), .)

    q_par_names <- NULL
    for(ii in 1:n_surveys){
      if(q_controls[ii,4] == 0){
        q_par_names <- c(q_par_names, paste0("survey_q_", ii))
        if(q_controls[ii,5] > 0){
          nb <- block_count(q_controls[ii,5], paste0("catchability (survey ", ii, ")"))
          q_par_names <- c(q_par_names, paste0("survey_q_", ii, "_block_group_", q_controls[ii,5], "_block_", 1:nb))
        }
        if(q_controls[ii,6] != 0){
          ne <- env_par_count(q_controls[ii,7], paste0("catchability (survey ", ii, ")"))
          q_par_names <- c(q_par_names, paste0("survey_q_", ii, "_env_link_par_", 1:ne))
        }
      }
    }
    n_qpar <- length(q_par_names)
    tmp <- matrix(nrow = n_qpar, ncol = 7)
    for(i in 1:n_qpar){ tmp[i,] <- nx(7) }
    out$catchability_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = q_par_names)

    # additional cv controls ----

    add_cv_controls <- matrix(nrow = n_surveys, ncol = 7)
    for(i in 1:n_surveys){ add_cv_controls[i,] <- nx(7) }
    out$additional_cv_options <- as_tibble(add_cv_controls) %>%
      rename_all(~c("mirror", "block", "env_l", "env_vr", "rw", "rw_blk", "sigma_rw")) %>%
      bind_cols(tibble(index_series = 1:n_surveys), .)

    add_cv_par_names <- NULL
    for(ii in 1:n_surveys){
      if(add_cv_controls[ii,1] == 0){
        add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii))
        if(add_cv_controls[ii,2] > 0){
          nb <- block_count(add_cv_controls[ii,2], paste0("additional CV (survey ", ii, ")"))
          add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii, "_block_group_", add_cv_controls[ii,2], "_block_", 1:nb))
        }
        if(add_cv_controls[ii,3] != 0){
          ne <- env_par_count(add_cv_controls[ii,4], paste0("additional CV (survey ", ii, ")"))
          add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii, "_env_link_par_", 1:ne))
        }
      }
    }
    n_addcv_par <- length(add_cv_par_names)
    tmp <- matrix(nrow = n_addcv_par, ncol = 7)
    for(i in 1:n_addcv_par){ tmp[i,] <- nx(7) }
    out$additional_cv_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = add_cv_par_names)

    # fishing mortality controls ----

    fm <- matrix(nrow = dat$n_fleets, ncol = 12)
    for(i in 1:dat$n_fleets){ fm[i,] <- nx(12) }
    out$fishing_mortality_options <- as_tibble(fm) %>%
      rename_all(~c("init_male_f", "init_female_f", "pen_sd_early", "pen_sd_later",
                    "phz_mean_f_male", "phz_mean_f_female", "lower_mean_f", "upper_mean_f",
                    "lower_ann_male_f", "upper_ann_male_f", "lower_ann_female_f", "upper_ann_female_f")) %>%
      bind_cols(tibble(fleet = dat$fleet_names), .)

    # size composition controls ----

    n_size_comps_in <- dat$n_size_series
    size_type_in <- nx(n_size_comps_in)
    tail_comp_in <- nx(n_size_comps_in)
    tail_pmin_in <- nx(n_size_comps_in)
    aggregator_in <- nx(n_size_comps_in)
    lf_catch_in <- nx(n_size_comps_in)
    lf_lambda_in <- nx(n_size_comps_in)
    lf_emphasis_in <- nx(n_size_comps_in)
    survey_for_q_in <- nx(n_size_comps_in)

    tibble(org_series = 1:n_size_comps_in, lik_type = size_type_in, tail_compression = tail_comp_in,
           pmin = tail_pmin_in, aggregator_code = aggregator_in, prediction_type = lf_catch_in,
           lambda_sample_size = lf_lambda_in, lambda = lf_emphasis_in, survey_q = survey_for_q_in) %>%
      left_join(dat$size_comp %>% distinct(org_series, fleet, sex, shell, maturity, type), by = "org_series") %>%
      dplyr::select(fleet, sex, shell, maturity, type, everything(), -org_series) -> out$size_composition_options

    n_size_comps <- max(aggregator_in)
    tmp <- matrix(nrow = n_size_comps, ncol = 7)
    for(i in 1:n_size_comps){ tmp[i,] <- nx(7) }
    out$size_composition_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = paste0("effective_sample_size_", 1:n_size_comps))

    # tagging, catch, and penalty emphasis ----

    out$emphasis_tagging <- nx(1)
    out$emphasis_catch <- nx(dat$n_catch_series)

    fm_pen <- matrix(nrow = dat$n_fleets, ncol = 4)
    for(i in 1:dat$n_fleets){ fm_pen[i,] <- nx(4) }
    out$fishing_mortality_pen <- as_tibble(fm_pen) %>%
      rename_all(~c("mean_male_fdevs", "mean_female_fdevs", "ann_male_fdevs", "ann_female_fdevs")) %>%
      bind_cols(tibble(fleet = dat$fleet_names), .)

    emphasis_factors <- nx(13)
    out$emphasis_factors <- tibble(penalty = c("log_fdev_sum_to_zero", "mean_f_regularization", "not_used", "not_used", "not_used",
                                               "rec_dev_smoothness", "mean_sex_ratio", "molt_prob_smoothness", "selex_smoothness",
                                               "init_n_smoothness", "ann_fdevs_male", "ann_fdevs_female", "dev_pars"),
                                   emphasis = emphasis_factors)

    # eof ----

    eof <- nx(1)
    if(eof == 9999){return(out)} else{stop(paste0("end of file not correct (expected 9999, got ", eof, ") -- ",
                                                  length(toks) - pos, " tokens remaining unread, debug"))}

  }
  if(version %in% c("3.00.01", "3.00.02")){

    options(warn = -1)

    dat <- gmacs_read_dat(dat_file, version = version, gmacs.dat = gmacs.dat)

    # number of projection years and retro peels are in gmacs.dat (n_proj_yrs and prj_file are not needed)
    n_proj_yrs <- dat$n_proj
    last_yr <- dat$terminal_year - dat$nyr_retro

    # ---- tokenizer -------------------------------------------------------------------------
    # GMACS/ADMB reads .ctl files as a whitespace-delimited stream of tokens -- it does NOT
    # care about line breaks. Some real control files pack several records on one line (e.g.
    # a block-group's start/end year pairs) or spread one record across many lines (e.g. a
    # pre-specified probability-at-size matrix, one row of the matrix per line). A row/column
    # reader breaks on files like that, so we tokenize the whole file up front and read
    # positionally instead.
    raw_lines <- readLines(ctl_file, warn = FALSE)
    raw_lines <- sub("#.*$", "", raw_lines)                 # strip comments
    toks <- strsplit(paste(raw_lines, collapse = " "), "[[:space:]]+")[[1]]
    toks <- toks[nzchar(toks)]
    pos <- 0
    nx <- function(k = 1){
      if(pos + k > length(toks)) stop("gmacs_read_ctl: ran out of tokens while reading the control file -- check dimensions/version.")
      v <- suppressWarnings(as.numeric(toks[(pos + 1):(pos + k)]))
      pos <<- pos + k
      v
    }

    # ---- helper: safely resolve how many parameters an environmental link needs -----------
    # A parameter's Env_L/Env_vr columns can be nonzero even in files that predate (or don't
    # use) the global "environmental treatments" section this reader relies on to know how
    # many parameters each treatment needs. Rather than let that produce a cryptic
    # "non-numeric matrix extent" error deep in matrix(), fail with a clear explanation.
    # ---- helper: safely resolve how many blocks a block group contains --------------------
    # Same rationale as env_par_count() above: main$block[i] (or the equivalent control-matrix
    # column) should index into blocks_per_group, but if it doesn't -- e.g. a genuinely
    # unsupported block configuration, or upstream token misalignment from a section this
    # reader doesn't yet handle correctly -- blocks_per_group[idx] silently returns NA, and
    # 1:NA fails deep inside with an uninformative "NA/NaN argument" error. Fail clearly instead.
    block_count <- function(idx, context){
      if(is.na(idx) || idx < 1 || idx > length(blocks_per_group)){
        stop(paste0("gmacs_read_ctl: ", context, " references block group ", idx, ", which doesn't exist ",
                    "(the file defines ", length(blocks_per_group), " block group(s)). This usually means either ",
                    "the file uses a block configuration this reader doesn't support, or an earlier section was ",
                    "misread and the token stream has drifted out of alignment -- check the section just before this one."))
      }
      blocks_per_group[idx]
    }

    env_par_count <- function(idx, context){
      if(is.null(n_env_par) || idx < 1 || idx > length(n_env_par)){
        stop(paste0("gmacs_read_ctl: ", context, " uses an environmental link (Env_L/Env_vr) that doesn't ",
                    "correspond to a treatment in the file's environmental-treatments section (or the file ",
                    "has none, e.g. a pre-2.20.32 file using an older, unsupported environmental-link scheme). ",
                    "Cannot determine how many extra parameter lines to read."))
      }
      n_env_par[idx]
    }

    out <- list()
    out$version <- version

    # ---- helper: read a "main pars" + "extra pars" parameter group --------------------------
    # Mirrors the ADMB pattern used throughout gmacsbase.TPL: read n_par "main" lines of 14
    # columns (initial, lower_bound, upper_bound, prior_type, prior_1, prior_2, phase, block,
    # blk_fn, env_l, env_vr, rw, rw_blk, rw_sigma), then -- in parameter order -- read any
    # "extra" 8-column lines (initial, lower_bound, upper_bound, prior_type, prior_1, prior_2,
    # phase, relative) triggered by block (one extra line per block in the block group) or by
    # an environmental link (one extra line per environmental parameter for that treatment).
    read_main_extra <- function(par_names, blocks_per_group, n_env_par){
      n_par <- length(par_names)
      main <- matrix(nrow = n_par, ncol = 14)
      for(i in 1:n_par){ main[i,] <- nx(14) }
      main <- as_tibble(main) %>%
        rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                      "phase", "block", "blk_fn", "env_l", "env_vr", "rw", "rw_blk", "rw_sigma")) %>%
        mutate(par = par_names)

      extra <- tibble(initial = numeric(0), lower_bound = numeric(0), upper_bound = numeric(0),
                       prior_type = numeric(0), prior_1 = numeric(0), prior_2 = numeric(0),
                       phase = numeric(0), relative = numeric(0), par = character(0))
      for(i in 1:n_par){
        if(main$block[i] > 0){
          nb <- block_count(main$block[i], paste0("parameter '", main$par[i], "'"))
          tmp <- matrix(nrow = nb, ncol = 8)
          for(j in 1:nb){ tmp[j,] <- nx(8) }
          as_tibble(tmp) %>%
            rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                          "phase", "relative")) %>%
            mutate(par = paste0(main$par[i], "_block_group_", main$block[i], "_block_", 1:nb)) %>%
            bind_rows(extra, .) -> extra
        }
        if(main$env_l[i] > 0){
          ne <- env_par_count(main$env_vr[i], paste0("parameter '", main$par[i], "'"))
          tmp <- matrix(nrow = ne, ncol = 8)
          for(j in 1:ne){ tmp[j,] <- nx(8) }
          as_tibble(tmp) %>%
            rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                          "phase", "relative")) %>%
            mutate(par = paste0("env_link_", main$par[i], "_par_", 1:ne)) %>%
            bind_rows(extra, .) -> extra
        }
      }
      list(main = main, extra = extra)
    }

    # block structure ----

    n_block_groups <- nx(1)
    blocks_per_group <- if(n_block_groups > 0) nx(n_block_groups) else numeric(0)
    n_blocks_total <- sum(blocks_per_group)
    blocks <- matrix(nrow = n_blocks_total, ncol = 2)
    for(i in seq_len(n_blocks_total)){ blocks[i,] <- nx(2) }
    if(n_block_groups > 0){
      out$block_structure <- tibble(block_group = rep(1:n_block_groups, blocks_per_group),
                                     l_blk = blocks[,1], u_blk = blocks[,2])
    } else {
      out$block_structure <- tibble(block_group = numeric(0), l_blk = numeric(0), u_blk = numeric(0))
    }

    # environmental setup ----

    out$n_env_treatments <- nx(1)
    n_env_link <- if(out$n_env_treatments > 0) nx(out$n_env_treatments) else numeric(0)
    out$env_link_nums <- if(length(n_env_link) > 0) n_env_link else NULL
    env_specs <- tibble(treatment = numeric(0), link = numeric(0), env_index = numeric(0),
                         power = numeric(0), zscore_start = numeric(0), zscore_end = numeric(0))
    if(out$n_env_treatments > 0){
      for(ii in 1:out$n_env_treatments){
        for(jj in 1:n_env_link[ii]){
          vals <- nx(4)
          env_specs <- bind_rows(env_specs, tibble(treatment = ii, link = jj, env_index = vals[1],
                                                     power = vals[2], zscore_start = vals[3], zscore_end = vals[4]))
        }
      }
    }
    out$env_specs <- env_specs
    # number of parameters per treatment is the sum of the powers across links
    n_env_par <- sapply(seq_len(out$n_env_treatments), function(ii) sum(env_specs$power[env_specs$treatment == ii]))

    # general controls ----

    ## terminal molt moved from 3rd to 18th
    model_controls <- nx(19)
    out$first_yr_rec <- model_controls[1]
    out$last_yr_rec <- model_controls[2]
    out$rec_phase <- model_controls[3]
    out$rec_sex_ratio_phase <- model_controls[4]
    out$init_sex_ratio <- model_controls[5]
    out$init_conditions_type <- model_controls[6]
    out$ref_size_class <- model_controls[7]
    out$spr_lambda <- model_controls[8]
    out$stock_recruit_relationship <- model_controls[9]
    out$use_yr_avg_sex_ratio <- model_controls[10]
    out$years_to_compute_equilibria <- model_controls[11]
    out$dev_phase <- model_controls[12]
    out$first_bias_correction <- model_controls[13]
    out$first_full_bias_correction <- model_controls[14]
    out$last_full_bias_correction <- model_controls[15]
    out$last_bias_correction <- model_controls[16]
    out$recruitment_size_distribution_option <- model_controls[17]
    out$terminal_molt <- model_controls[18]
    out$copy_growth_males_to_females <- model_controls[19]

    # thetas ----

    ntheta <- 3 + 2 * dat$n_sex + 3
    nthetatest <- 0
    if(out$init_conditions_type == 1){nthetatest <- dat$n_fleets}
    if(out$init_conditions_type == 2){nthetatest <- dat$n_size_bins * dat$n_sex * dat$n_maturity * dat$n_shell}
    if(out$init_conditions_type == 3){nthetatest <- (dat$n_size_bins * dat$n_sex * dat$n_maturity * dat$n_shell - 1)}
    if(out$init_conditions_type == 5){nthetatest <- 0}
    ntheta <- ntheta + nthetatest

    theta_names <- c("log_R0", "log_Rini", "log_Rbar",
                     expand_grid(sex = 1:dat$n_sex, prefix = c("rec_a_sex_", "rec_b_sex_")) %>%
                       mutate(par = paste0(prefix, sex)) %>% pull(par),
                     "log_sigmaR", "steepness", "rho")
    if(nthetatest > 0){
      if(out$init_conditions_type == 1){
        theta_names <- c(theta_names, paste0("log_finit_fleet_", 1:dat$n_fleets))
      }
      if(out$init_conditions_type %in% c(2,3)){
        extra_names <- expand_grid(prefix = "initial_logN",
                                    sex = paste0("_sex_", 1:dat$n_sex),
                                    maturity = paste0("_maturity_", 1:dat$n_maturity),
                                    shell = paste0("_shell_", 1:dat$n_shell),
                                    class = paste0("_class_", 1:dat$n_size_bins)) %>%
          mutate(par = paste0(prefix, sex, maturity, shell, class)) %>% pull(par)
        if(out$init_conditions_type == 3) extra_names <- extra_names[-out$ref_size_class]
        theta_names <- c(theta_names, extra_names)
      }
    }

    tmp <- read_main_extra(theta_names, blocks_per_group, n_env_par)
    out$thetas <- list(main = tmp$main, extra = tmp$extra)

    # allometry ----

    out$lw_type <- nx(1)
    if(out$lw_type == 1){
      n_lw <- dat$n_sex * dat$n_maturity
      tmp <- matrix(nrow = n_lw, ncol = 2)
      for(i in 1:n_lw){ tmp[i,] <- nx(2) }
      out$allometry_pars <- as_tibble(tmp) %>% rename_all(~c("alpha","beta")) %>%
        bind_cols(expand_grid(sex = 1:dat$n_sex, maturity = 1:dat$n_maturity), .)
      out$allometry <- NULL
    }
    if(out$lw_type %in% c(2,3)){
      lw_dim <- dat$n_sex * dat$n_maturity
      if(out$lw_type == 3){lw_dim <- lw_dim * (length(dat$start_year:last_yr) + n_proj_yrs + 1)}
      tmp <- matrix(nrow = lw_dim, ncol = dat$n_size_bins)
      for(i in 1:lw_dim){ tmp[i,] <- nx(dat$n_size_bins) }
      tmp <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)]))
      if(out$lw_type == 2){
        out$allometry <- tmp %>%
          bind_cols(expand_grid(sex = 1:dat$n_sex, maturity = 1:dat$n_maturity), .) %>%
          pivot_longer(3:ncol(.), names_to = "size", values_to = "wt") %>% mutate(size = as.numeric(size))
      }
      if(out$lw_type == 3){
        out$allometry <- tmp %>%
          bind_cols(expand_grid(sex = 1:dat$n_sex, maturity = 1:dat$n_maturity, year = dat$start_year:(last_yr + n_proj_yrs + 1)), .) %>%
          pivot_longer(4:ncol(.), names_to = "size", values_to = "wt") %>% mutate(size = as.numeric(size))
      }
      out$allometry_pars <- NULL
    }

    # maturity, legal ----

    tmp <- matrix(nrow = dat$n_sex, ncol = dat$n_size_bins)
    for(i in 1:dat$n_sex){ tmp[i,] <- nx(dat$n_size_bins) }
    out$maturity <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
      mutate(sex = 1:dat$n_sex) %>% pivot_longer(1:(ncol(.)-1), names_to = "size", values_to = "maturity") %>%
      mutate(size = as.numeric(size))

    tmp <- matrix(nrow = dat$n_sex, ncol = dat$n_size_bins)
    for(i in 1:dat$n_sex){ tmp[i,] <- nx(dat$n_size_bins) }
    out$legal <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
      mutate(sex = 1:dat$n_sex) %>% pivot_longer(1:(ncol(.)-1), names_to = "size", values_to = "legal") %>%
      mutate(size = as.numeric(size))

    # growth parameter controls ----

    out$n_size_class_rec <- nx(dat$n_sex)
    out$use_func_maturity <- nx(1)

    growth_controls <- matrix(0, nrow = 3 * dat$n_sex, ncol = 3)
    for(i in 1:dat$n_sex){growth_controls[i,] <- nx(3)}
    for(i in 1:dat$n_sex){v <- nx(2); growth_controls[dat$n_sex + i, c(1,3)] <- v}
    if(dat$n_maturity == 2){
      for(i in 1:dat$n_sex){v <- nx(2); growth_controls[2*dat$n_sex + i, c(1,3)] <- v}
    }
    n_growth_rows <- if(dat$n_maturity == 2) 3 * dat$n_sex else 2 * dat$n_sex
    growth_controls <- growth_controls[1:n_growth_rows, , drop = FALSE]
    out$growth_controls <- as_tibble(growth_controls) %>%
      rename_all(~c("type_1", "type_2", "block")) %>%
      mutate(component = rep(c("growth_transition", "molt_probability", "mature_probability"), each = dat$n_sex)[1:n_growth_rows],
             sex = rep(1:dat$n_sex, 3)[1:n_growth_rows]) %>%
      dplyr::select(component, sex, type_1, type_2, block)

    n_growth_groups <- if(dat$n_maturity == 2) 3*dat$n_sex else 2*dat$n_sex

    n_par_growth <- rep(0, n_growth_groups)
    for(ig in 1:n_growth_groups){
      if(ig <= dat$n_sex){
        t1 <- growth_controls[ig,1]; t2 <- growth_controls[ig,2]
        if(t1 %in% c(5,6)) {n_par_growth[ig] <- 3}
        else if(t1 == 7) {n_par_growth[ig] <- 4}
        else if(t1 %in% c(1,2)) {n_par_growth[ig] <- 0} # pre-specified matrix, handled separately below
        else if(t2 == 1) {n_par_growth[ig] <- 3}
        else if(t2 == 4) {n_par_growth[ig] <- 3}
        else if(t2 == 5) {n_par_growth[ig] <- 5}
        else if(t2 %in% c(2,3)) {n_par_growth[ig] <- dat$n_size_bins + 1}
        else {n_par_growth[ig] <- 0}
      }
      if(ig > dat$n_sex & ig <= 2*dat$n_sex){
        t1 <- growth_controls[ig,1]
        if(t1 == 2) {n_par_growth[ig] <- 2}
        else if(t1 == 3) {n_par_growth[ig] <- dat$n_size_bins}
        else {n_par_growth[ig] <- 0} # includes t1 %in% c(0,1): pre-specified / constant -- no estimated pars
      }
      if(ig > 2*dat$n_sex & ig <= 3*dat$n_sex){
        t1 <- growth_controls[ig,1]
        if(t1 == 2) {n_par_growth[ig] <- 2}
        else if(t1 == 3) {n_par_growth[ig] <- dat$n_size_bins}
        else {n_par_growth[ig] <- 0}
      }
    }

    growth_pars <- list()
    for(ig in 1:n_growth_groups){
      if(n_par_growth[ig] > 0){
        comp <- if(ig <= dat$n_sex) "growth_transition" else if (ig <= 2*dat$n_sex) "molt_probability" else "mature_probability"
        h <- ((ig - 1) %% dat$n_sex) + 1
        nm <- paste0(comp, "_sex_", h, "_par_", 1:n_par_growth[ig])
        tmp <- read_main_extra(nm, blocks_per_group, n_env_par)
        growth_pars[[paste0(comp, "_sex_", h)]] <- list(main = tmp$main, extra = tmp$extra)
      }
    }
    out$growth_pars <- growth_pars

    # custom (pre-specified) growth-transition / molt / mature probability matrices ----
    # One matrix (growth) or row (molt, mature probability) is read for the base period plus each
    # block of the block group in growth_controls. `year` is the first year each one applies to.
    first_years <- function(block_group){
      yrs <- dat$start_year:(last_yr + n_proj_yrs + 1)
      pointer <- rep(1, length(yrs))
      if(block_group > 0){
        blks <- out$block_structure[out$block_structure$block_group == block_group,]
        for(i in seq_len(nrow(blks))){
          u_blk <- ifelse(blks$u_blk[i] == 0, last_yr + n_proj_yrs, blks$u_blk[i])
          pointer[yrs >= blks$l_blk[i] & yrs <= u_blk] <- i + 1
        }
      }
      yrs[!duplicated(pointer)]
    }
    size_names <- dat$size_bins[-length(dat$size_bins)]
    custom_matrices <- list()
    for(h in 1:dat$n_sex){
      if(growth_controls[h, 1] %in% c(1,2)){ # pre-specified growth-transition or size-transition matrix
        n_bin <- dat$max_size_bin[h]
        yrs <- first_years(growth_controls[h, 3])
        for(y in 1:length(yrs)){
          tmp <- matrix(nrow = n_bin, ncol = n_bin)
          for(i in 1:n_bin){ tmp[i,] <- nx(n_bin) }
          nm <- paste0("growth_transition_sex_", h)
          if(length(yrs) > 1){nm <- paste0(nm, "_year_", yrs[y])}
          custom_matrices[[nm]] <- as_tibble(tmp) %>%
            rename_all(~as.character(size_names[1:n_bin])) %>%
            mutate(premolt_size = size_names[1:n_bin]) %>% dplyr::select(premolt_size, everything())
        }
      }
    }
    for(ig in (dat$n_sex + 1):n_growth_groups){
      if(growth_controls[ig, 1] == 0){ # pre-specified molt or mature probability
        h <- ((ig - 1) %% dat$n_sex) + 1
        n_bin <- dat$max_size_bin[h]
        yrs <- first_years(growth_controls[ig, 3])
        tmp <- matrix(nrow = length(yrs), ncol = n_bin)
        for(i in 1:nrow(tmp)){ tmp[i,] <- nx(n_bin) }
        comp <- if(ig <= 2*dat$n_sex) "molt_probability" else "mature_probability"
        custom_matrices[[paste0(comp, "_sex_", h)]] <- as_tibble(tmp) %>%
          rename_all(~as.character(size_names[1:n_bin])) %>%
          mutate(year = yrs) %>% dplyr::select(year, everything())
      }
    }
    out$growth_custom_matrices <- if(length(custom_matrices) > 0) custom_matrices else NULL

    # natural mortality controls ----

    n_m_groups <- dat$n_maturity * dat$n_sex
    m_controls <- matrix(nrow = n_m_groups, ncol = 13)
    for(i in 1:n_m_groups){ m_controls[i,] <- nx(13) }
    out$natural_mortality_controls <- as_tibble(m_controls) %>%
      rename_all(~c("relative", "type", "extra", "brkpts", "mirror", "block", "block_fn",
                    "env_l", "env_vr", "rw", "rw_blk", "sigma_rw", "mirror_rw")) %>%
      mutate(sex = rep(1:dat$n_sex, each = dat$n_maturity), maturity = rep(1:dat$n_maturity, dat$n_sex)) %>%
      dplyr::select(sex, maturity, everything())

    max_m_breaks <- max(m_controls[,4])
    m_breaks <- NULL
    if(max_m_breaks > 0){
      m_breaks <- list()
      for(ig in 1:n_m_groups){
        if(m_controls[ig,4] > 0){ m_breaks[[ig]] <- nx(m_controls[ig,4]) }
      }
    }
    out$m_breaks <- m_breaks

    if(any(m_controls[,2] == 1)) stop("gmacs_read_ctl: spline-based natural mortality (M type = 1) is not yet supported.")

    m_par_names <- NULL
    for(h in 1:dat$n_sex){
      for(m in 1:dat$n_maturity){
        ig <- (h - 1) * dat$n_maturity + m
        if(m_controls[ig, 5] == 0){
          m_par_names <- c(m_par_names, paste0("M_base_sex_", h, "_maturity_", m))
          if(m_controls[ig, 4] > 0){
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_breakpoint_", 1:m_controls[ig,4]))
          }
          if(m_controls[ig, 6] > 0){
            nb <- block_count(m_controls[ig, 6], paste0("natural mortality (sex ", h, ", maturity ", m, ")"))
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_block_group_", m_controls[ig,6], "_block_", 1:nb))
          }
          if(m_controls[ig, 8] != 0){
            ne <- env_par_count(m_controls[ig, 9], paste0("natural mortality (sex ", h, ", maturity ", m, ")"))
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_env_link_par_", 1:ne))
          }
        }
      }
    }
    n_Mpar <- length(m_par_names)
    tmp <- matrix(nrow = n_Mpar, ncol = 7)
    for(i in 1:n_Mpar){ tmp[i,] <- nx(7) }
    out$natural_mortality_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = m_par_names)

    # natural mortality taus ----

    ## natural mortality per season input, moved here from the .dat file (1 = vector by season, 2 = matrix by year and season)
    out$nat_m_input_type <- nx(1)
    yrs <- dat$start_year:dat$terminal_year
    tmp <- matrix(nrow = length(yrs), ncol = dat$n_season)
    if(out$nat_m_input_type == 1){ v <- nx(dat$n_season); for(i in 1:nrow(tmp)){ tmp[i,] <- v } }
    if(out$nat_m_input_type == 2){ for(i in 1:nrow(tmp)){ tmp[i,] <- nx(dat$n_season) } }
    as_tibble(tmp) %>%
      rename_all(~paste("season", 1:dat$n_season, sep = "_")) %>%
      mutate(year = yrs) %>% dplyr::select(year, everything()) -> out$tau

    # selectivity / retention parameter controls ----

    slx_bsex <- matrix(nrow = 2, ncol = dat$n_fleets)
    slx_type <- matrix(nrow = 2*dat$n_sex, ncol = dat$n_fleets)
    slx_extra <- matrix(nrow = 2*dat$n_sex, ncol = dat$n_fleets)
    slx_max_at_1 <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    slx_1_at_size <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    slx_nret <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    ret_max <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)

    slx_bsex[1,] <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_type[h,] <- nx(dat$n_fleets)}
    slx_include <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_extra[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_max_at_1[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_1_at_size[h,] <- nx(dat$n_fleets)}

    slx_bsex[2,] <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_type[dat$n_sex+h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_nret[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_extra[dat$n_sex+h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){ret_max[h,] <- nx(dat$n_fleets)}

    out$selectivity_options <- list(sex_specific_selectivity = slx_bsex[1,], sex_specific_retention = slx_bsex[2,],
                                     selectivity_type = slx_type[1:dat$n_sex,,drop=FALSE],
                                     retention_type = slx_type[(dat$n_sex+1):(2*dat$n_sex),,drop=FALSE],
                                     selectivity_within_another_fleet = slx_include,
                                     selectivity_extra_pars = slx_extra[1:dat$n_sex,,drop=FALSE],
                                     retention_extra_pars = slx_extra[(dat$n_sex+1):(2*dat$n_sex),,drop=FALSE],
                                     max_selectivity_at_1 = slx_max_at_1, size_class_selectivity_1 = slx_1_at_size,
                                     retention_flag = slx_nret, estimate_max_retention = ret_max)

    n_par_selex <- function(type_code, extra_val, nclass){
      if(type_code < 0) return(0)
      if(type_code == 0) return(nclass)
      if(type_code == 1) return(extra_val)
      if(type_code == 2) return(2)
      if(type_code == 3) return(2)
      if(type_code == 4) return(3)
      if(type_code == 5) return(0) # flat = 0 -- fixed internally, not read from file
      if(type_code == 6) return(0) # flat = 1 -- fixed internally, not read from file
      if(type_code == 7) return(4)
      if(type_code == 8) return(2 + extra_val)
      if(type_code == 9) return(2 * extra_val)
      if(type_code == 10) return(1)
      if(type_code == 11) return(0)
      if(type_code == 12) return(2 * extra_val)
      if(type_code == 13) return(5)
      if(type_code == 14) return(2)
      if(type_code == 15) return(5)
      return(0)
    }

    sel_pars <- list(); ret_pars <- list()
    for(it in 1:2){
      for(h in 1:dat$n_sex){
        for(k in 1:dat$n_fleets){
          ipnt <- (it - 1) * dat$n_sex + h
          np <- n_par_selex(slx_type[ipnt, k], slx_extra[h, k], dat$n_size_bins)
          if(it == 2){np <- np + ret_max[h, k]} # extra parameter when max retention is estimated
          bsex <- slx_bsex[it, k]
          if(np > 0 & (bsex == 1 | h == 1)){
            base <- if(it == 1) paste0("sel_fleet_", k, "_sex_", h) else paste0("ret_fleet_", k, "_sex_", h)
            nm <- paste0(base, "_par_", 1:np)
            tmp <- read_main_extra(nm, blocks_per_group, n_env_par)
            if(it == 1){ sel_pars[[base]] <- list(main = tmp$main, extra = tmp$extra) }
            else { ret_pars[[base]] <- list(main = tmp$main, extra = tmp$extra) }
          }
        }
      }
    }
    out$selectivity_pars <- sel_pars
    out$retention_pars <- ret_pars

    # pre-specified selectivity / retention, one row per year (start_year to terminal_year + 1)
    custom_slx <- list()
    for(it in 1:2){
      for(h in 1:dat$n_sex){
        for(k in 1:dat$n_fleets){
          if(slx_type[(it - 1) * dat$n_sex + h, k] == 11){
            yrs <- dat$start_year:(dat$terminal_year + 1)
            tmp <- matrix(nrow = length(yrs), ncol = dat$n_size_bins)
            for(i in 1:nrow(tmp)){ tmp[i,] <- nx(dat$n_size_bins) }
            custom_slx[[paste0(c("sel", "ret")[it], "_fleet_", k, "_sex_", h)]] <- as_tibble(tmp) %>%
              rename_all(~as.character(size_names)) %>%
              mutate(year = yrs) %>% dplyr::select(year, everything())
          }
        }
      }
    }
    out$selectivity_custom <- if(length(custom_slx) > 0) custom_slx else NULL

    if(any(slx_type == 9) | any(slx_type == 12)) {
      warning("gmacs_read_ctl: cubic-spline selectivity (types 9/12) detected -- knot vs. value parameters are not distinguished in the output, only their combined count.")
    }

    # catchability controls ----

    n_surveys <- dat$n_index_series
    q_controls <- matrix(nrow = n_surveys, ncol = 10)
    for(i in 1:n_surveys){ q_controls[i,] <- nx(10) }
    out$catchability_options <- as_tibble(q_controls) %>%
      rename_all(~c("analytic", "lambda", "emphasis", "mirror", "block", "env_l", "env_vr", "rw", "rw_blk", "sigma_rw")) %>%
      bind_cols(tibble(index_series = 1:n_surveys), .)

    q_par_names <- NULL
    for(ii in 1:n_surveys){
      if(q_controls[ii,4] == 0){
        q_par_names <- c(q_par_names, paste0("survey_q_", ii))
        if(q_controls[ii,5] > 0){
          nb <- block_count(q_controls[ii,5], paste0("catchability (survey ", ii, ")"))
          q_par_names <- c(q_par_names, paste0("survey_q_", ii, "_block_group_", q_controls[ii,5], "_block_", 1:nb))
        }
        if(q_controls[ii,6] != 0){
          ne <- env_par_count(q_controls[ii,7], paste0("catchability (survey ", ii, ")"))
          q_par_names <- c(q_par_names, paste0("survey_q_", ii, "_env_link_par_", 1:ne))
        }
      }
    }
    n_qpar <- length(q_par_names)
    tmp <- matrix(nrow = n_qpar, ncol = 7)
    for(i in 1:n_qpar){ tmp[i,] <- nx(7) }
    out$catchability_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = q_par_names)

    # additional cv controls ----

    add_cv_controls <- matrix(nrow = n_surveys, ncol = 7)
    for(i in 1:n_surveys){ add_cv_controls[i,] <- nx(7) }
    out$additional_cv_options <- as_tibble(add_cv_controls) %>%
      rename_all(~c("mirror", "block", "env_l", "env_vr", "rw", "rw_blk", "sigma_rw")) %>%
      bind_cols(tibble(index_series = 1:n_surveys), .)

    add_cv_par_names <- NULL
    for(ii in 1:n_surveys){
      if(add_cv_controls[ii,1] == 0){
        add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii))
        if(add_cv_controls[ii,2] > 0){
          nb <- block_count(add_cv_controls[ii,2], paste0("additional CV (survey ", ii, ")"))
          add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii, "_block_group_", add_cv_controls[ii,2], "_block_", 1:nb))
        }
        if(add_cv_controls[ii,3] != 0){
          ne <- env_par_count(add_cv_controls[ii,4], paste0("additional CV (survey ", ii, ")"))
          add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii, "_env_link_par_", 1:ne))
        }
      }
    }
    n_addcv_par <- length(add_cv_par_names)
    tmp <- matrix(nrow = n_addcv_par, ncol = 7)
    for(i in 1:n_addcv_par){ tmp[i,] <- nx(7) }
    out$additional_cv_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = add_cv_par_names)

    # fishing mortality controls ----

    fm <- matrix(nrow = dat$n_fleets, ncol = 12)
    for(i in 1:dat$n_fleets){ fm[i,] <- nx(12) }
    out$fishing_mortality_options <- as_tibble(fm) %>%
      rename_all(~c("init_male_f", "init_female_f", "pen_sd_early", "pen_sd_later",
                    "phz_mean_f_male", "phz_mean_f_female", "lower_mean_f", "upper_mean_f",
                    "lower_ann_male_f", "upper_ann_male_f", "lower_ann_female_f", "upper_ann_female_f")) %>%
      bind_cols(tibble(fleet = dat$fleet_names), .)

    # size composition controls ----

    n_size_comps_in <- dat$n_size_series
    size_type_in <- nx(n_size_comps_in)
    tail_comp_in <- nx(n_size_comps_in)
    tail_pmin_in <- nx(n_size_comps_in)
    aggregator_in <- nx(n_size_comps_in)
    lf_catch_in <- nx(n_size_comps_in)
    lf_lambda_in <- nx(n_size_comps_in)
    lf_emphasis_in <- nx(n_size_comps_in)
    survey_for_q_in <- nx(n_size_comps_in)

    tibble(org_series = 1:n_size_comps_in, lik_type = size_type_in, tail_compression = tail_comp_in,
           pmin = tail_pmin_in, aggregator_code = aggregator_in, prediction_type = lf_catch_in,
           lambda_sample_size = lf_lambda_in, lambda = lf_emphasis_in, survey_q = survey_for_q_in) %>%
      left_join(dat$size_comp %>% distinct(org_series, fleet, sex, shell, maturity, type), by = "org_series") %>%
      dplyr::select(fleet, sex, shell, maturity, type, everything(), -org_series) -> out$size_composition_options

    n_size_comps <- max(aggregator_in)
    tmp <- matrix(nrow = n_size_comps, ncol = 7)
    for(i in 1:n_size_comps){ tmp[i,] <- nx(7) }
    out$size_composition_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = paste0("effective_sample_size_", 1:n_size_comps))

    # tagging, catch, and penalty emphasis ----

    out$emphasis_tagging <- nx(1)
    out$emphasis_catch <- nx(dat$n_catch_series)

    fm_pen <- matrix(nrow = dat$n_fleets, ncol = 4)
    for(i in 1:dat$n_fleets){ fm_pen[i,] <- nx(4) }
    out$fishing_mortality_pen <- as_tibble(fm_pen) %>%
      rename_all(~c("mean_male_fdevs", "mean_female_fdevs", "ann_male_fdevs", "ann_female_fdevs")) %>%
      bind_cols(tibble(fleet = dat$fleet_names), .)

    emphasis_factors <- nx(13)
    out$emphasis_factors <- tibble(penalty = c("log_fdev_sum_to_zero", "mean_f_regularization", "not_used", "not_used", "not_used",
                                               "rec_dev_smoothness", "mean_sex_ratio", "molt_prob_smoothness", "selex_smoothness",
                                               "init_n_smoothness", "ann_fdevs_male", "ann_fdevs_female", "dev_pars"),
                                    emphasis = emphasis_factors)

    # eof ----

    eof <- nx(1)
    if(eof == 9999){return(out)} else{stop(paste0("end of file not correct (expected 9999, got ", eof, ") -- ",
                                                    length(toks) - pos, " tokens remaining unread, debug"))}

  }
  if(version %in% c("2.20.44")){

    options(warn = -1)

    dat <- gmacs_read_dat(dat_file, version = version)

    # if a .prj file is supplied, prefer its nproj (= pyr - terminal_year) over a hand-supplied
    # n_proj_yrs -- see gmacs_read_prj() for how the projection file is parsed.
    if(!is.null(prj_file)){
      prj <- gmacs_read_prj(prj_file = prj_file, dat_file = dat_file, version = version)
      n_proj_yrs <- prj$nproj
    }

    # ---- tokenizer -------------------------------------------------------------------------
    # GMACS/ADMB reads .ctl files as a whitespace-delimited stream of tokens -- it does NOT
    # care about line breaks. Some real control files pack several records on one line (e.g.
    # a block-group's start/end year pairs) or spread one record across many lines (e.g. a
    # pre-specified probability-at-size matrix, one row of the matrix per line). A row/column
    # reader breaks on files like that, so we tokenize the whole file up front and read
    # positionally instead.
    raw_lines <- readLines(ctl_file, warn = FALSE)
    has_env_section <- any(grepl("environmental treatment", raw_lines, ignore.case = TRUE))
    legacy_format <- !has_env_section

    raw_lines <- sub("#.*$", "", raw_lines)                 # strip comments (after the legacy-format check above)
    toks <- strsplit(paste(raw_lines, collapse = " "), "[[:space:]]+")[[1]]
    toks <- toks[nzchar(toks)]
    pos <- 0
    nx <- function(k = 1){
      if(pos + k > length(toks)) stop("gmacs_read_ctl: ran out of tokens while reading the control file -- check dimensions/version.")
      v <- suppressWarnings(as.numeric(toks[(pos + 1):(pos + k)]))
      pos <<- pos + k
      v
    }

    # ---- legacy-format detection ------------------------------------------------------------
    # Presence of the (2.20.32+) "environmental treatments" section is used as the signal for
    # which era of file this is: earlier files have neither that section nor the 2 extra
    # general-control values (recZ_flag, copy-growth-to-females) added alongside/after it, and
    # use a 7-column (no block/env/RW) format for theta parameter lines. This must be checked
    # on the file BEFORE comments are stripped, since the marker text is itself a comment.

    # ---- helper: safely resolve how many parameters an environmental link needs -----------
    # A parameter's Env_L/Env_vr columns can be nonzero even in files that predate (or don't
    # use) the global "environmental treatments" section this reader relies on to know how
    # many parameters each treatment needs. Rather than let that produce a cryptic
    # "non-numeric matrix extent" error deep in matrix(), fail with a clear explanation.
    # ---- helper: safely resolve how many blocks a block group contains --------------------
    # Same rationale as env_par_count() above: main$block[i] (or the equivalent control-matrix
    # column) should index into blocks_per_group, but if it doesn't -- e.g. a genuinely
    # unsupported block configuration, or upstream token misalignment from a section this
    # reader doesn't yet handle correctly -- blocks_per_group[idx] silently returns NA, and
    # 1:NA fails deep inside with an uninformative "NA/NaN argument" error. Fail clearly instead.
    block_count <- function(idx, context){
      if(is.na(idx) || idx < 1 || idx > length(blocks_per_group)){
        stop(paste0("gmacs_read_ctl: ", context, " references block group ", idx, ", which doesn't exist ",
                    "(the file defines ", length(blocks_per_group), " block group(s)). This usually means either ",
                    "the file uses a block configuration this reader doesn't support, or an earlier section was ",
                    "misread and the token stream has drifted out of alignment -- check the section just before this one."))
      }
      blocks_per_group[idx]
    }

    env_par_count <- function(idx, context){
      if(is.null(n_env_par) || idx < 1 || idx > length(n_env_par)){
        stop(paste0("gmacs_read_ctl: ", context, " uses an environmental link (Env_L/Env_vr) that doesn't ",
                    "correspond to a treatment in the file's environmental-treatments section (or the file ",
                    "has none, e.g. a pre-2.20.32 file using an older, unsupported environmental-link scheme). ",
                    "Cannot determine how many extra parameter lines to read."))
      }
      n_env_par[idx]
    }

    out <- list()
    out$version <- version
    out$legacy_format_detected <- legacy_format

    # ---- helper: read a "main pars" + "extra pars" parameter group --------------------------
    # Mirrors the ADMB pattern used throughout gmacsbase.TPL: read n_par "main" lines of 14
    # columns (initial, lower_bound, upper_bound, prior_type, prior_1, prior_2, phase, block,
    # blk_fn, env_l, env_vr, rw, rw_blk, rw_sigma), then -- in parameter order -- read any
    # "extra" 8-column lines (initial, lower_bound, upper_bound, prior_type, prior_1, prior_2,
    # phase, relative) triggered by block (one extra line per block in the block group) or by
    # an environmental link (one extra line per environmental parameter for that treatment).
    read_main_extra <- function(par_names, blocks_per_group, n_env_par, legacy_cols = FALSE){
      n_par <- length(par_names)
      if(!legacy_cols){
        main <- matrix(nrow = n_par, ncol = 14)
        for(i in 1:n_par){ main[i,] <- nx(14) }
        main <- as_tibble(main) %>%
          rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                        "phase", "block", "blk_fn", "env_l", "env_vr", "rw", "rw_blk", "rw_sigma")) %>%
          mutate(par = par_names)
      } else {
        # legacy 7-column theta format: initial, lower, upper, PHASE, prior_type, prior_1, prior_2
        # (note phase/prior order is swapped relative to the modern 14-column format)
        main <- matrix(nrow = n_par, ncol = 7)
        for(i in 1:n_par){ main[i,] <- nx(7) }
        main <- as_tibble(main) %>%
          rename_all(~c("initial", "lower_bound", "upper_bound", "phase", "prior_type", "prior_1", "prior_2")) %>%
          mutate(block = 0, blk_fn = 0, env_l = 0, env_vr = 0, rw = 0, rw_blk = 0, rw_sigma = 0, par = par_names) %>%
          dplyr::select(initial, lower_bound, upper_bound, prior_type, prior_1, prior_2, phase,
                        block, blk_fn, env_l, env_vr, rw, rw_blk, rw_sigma, par)
      }

      extra <- tibble(initial = numeric(0), lower_bound = numeric(0), upper_bound = numeric(0),
                       prior_type = numeric(0), prior_1 = numeric(0), prior_2 = numeric(0),
                       phase = numeric(0), relative = numeric(0), par = character(0))
      for(i in 1:n_par){
        if(main$block[i] > 0){
          nb <- block_count(main$block[i], paste0("parameter '", main$par[i], "'"))
          tmp <- matrix(nrow = nb, ncol = 8)
          for(j in 1:nb){ tmp[j,] <- nx(8) }
          as_tibble(tmp) %>%
            rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                          "phase", "relative")) %>%
            mutate(par = paste0(main$par[i], "_block_group_", main$block[i], "_block_", 1:nb)) %>%
            bind_rows(extra, .) -> extra
        }
        if(main$env_l[i] > 0){
          ne <- env_par_count(main$env_vr[i], paste0("parameter '", main$par[i], "'"))
          tmp <- matrix(nrow = ne, ncol = 8)
          for(j in 1:ne){ tmp[j,] <- nx(8) }
          as_tibble(tmp) %>%
            rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2",
                          "phase", "relative")) %>%
            mutate(par = paste0("env_link_", main$par[i], "_par_", 1:ne)) %>%
            bind_rows(extra, .) -> extra
        }
      }
      list(main = main, extra = extra)
    }

    # block structure ----

    n_block_groups <- nx(1)
    blocks_per_group <- if(n_block_groups > 0) nx(n_block_groups) else numeric(0)
    n_blocks_total <- sum(blocks_per_group)
    blocks <- matrix(nrow = n_blocks_total, ncol = 2)
    for(i in 1:n_blocks_total){ blocks[i,] <- nx(2) }
    if(n_block_groups > 0){
      out$block_structure <- tibble(block_group = rep(1:n_block_groups, blocks_per_group),
                                     l_blk = blocks[,1], u_blk = blocks[,2])
    } else {
      out$block_structure <- tibble(block_group = numeric(0), l_blk = numeric(0), u_blk = numeric(0))
    }

    # environmental setup ----

    n_env_par <- NULL
    if(!legacy_format){
      out$n_env_treatments <- nx(1)
      if(out$n_env_treatments > 0){ n_env_par <- nx(out$n_env_treatments) } else { n_env_par <- numeric(0) }
      out$env_link_nums <- if(length(n_env_par) > 0) n_env_par else NULL
      env_specs <- tibble(treatment = numeric(0), link = numeric(0), env_index = numeric(0),
                           power = numeric(0), zscore_start = numeric(0), zscore_end = numeric(0))
      if(out$n_env_treatments > 0){
        for(ii in 1:out$n_env_treatments){
          for(jj in 1:n_env_par[ii]){
            vals <- nx(4)
            env_specs <- bind_rows(env_specs, tibble(treatment = ii, link = jj, env_index = vals[1],
                                                       power = vals[2], zscore_start = vals[3], zscore_end = vals[4]))
          }
        }
      }
      out$env_specs <- env_specs
    } else {
      out$n_env_treatments <- 0
      out$env_link_nums <- NULL
      out$env_specs <- tibble(treatment = numeric(0), link = numeric(0), env_index = numeric(0),
                               power = numeric(0), zscore_start = numeric(0), zscore_end = numeric(0))
    }

    # general controls ----

    n_general <- if(legacy_format) 17 else 19
    model_controls <- nx(n_general)
    out$first_yr_rec <- model_controls[1]
    out$last_yr_rec <- model_controls[2]
    out$terminal_molt <- model_controls[3]
    out$rec_phase <- model_controls[4]
    out$rec_sex_ratio_phase <- model_controls[5]
    out$init_sex_ratio <- model_controls[6]
    out$init_conditions_type <- model_controls[7]
    out$ref_size_class <- model_controls[8]
    out$spr_lambda <- model_controls[9]
    out$stock_recruit_relationship <- model_controls[10]
    out$use_yr_avg_sex_ratio <- model_controls[11]
    out$years_to_compute_equilibria <- model_controls[12]
    out$dev_phase <- model_controls[13]
    out$first_bias_correction <- model_controls[14]
    out$first_full_bias_correction <- model_controls[15]
    out$last_full_bias_correction <- model_controls[16]
    out$last_bias_correction <- model_controls[17]
    out$recruitment_size_distribution_option <- if(n_general >= 18) model_controls[18] else 0
    out$copy_growth_males_to_females <- if(n_general >= 19) model_controls[19] else 0

    # thetas ----

    ntheta <- 3 + 2 * dat$n_sex + 3
    nthetatest <- 0
    if(out$init_conditions_type == 1){nthetatest <- dat$n_fleets}
    if(out$init_conditions_type == 2){nthetatest <- dat$n_size_bins * dat$n_sex * dat$n_maturity * dat$n_shell}
    if(out$init_conditions_type == 3){nthetatest <- (dat$n_size_bins * dat$n_sex * dat$n_maturity * dat$n_shell - 1)}
    if(out$init_conditions_type == 5){nthetatest <- 0}
    ntheta <- ntheta + nthetatest

    theta_names <- c("log_R0", "log_Rini", "log_Rbar",
                     expand_grid(sex = 1:dat$n_sex, prefix = c("rec_a_sex_", "rec_b_sex_")) %>%
                       mutate(par = paste0(prefix, sex)) %>% pull(par),
                     "log_sigmaR", "steepness", "rho")
    if(nthetatest > 0){
      if(out$init_conditions_type == 1){
        theta_names <- c(theta_names, paste0("log_finit_fleet_", 1:dat$n_fleets))
      }
      if(out$init_conditions_type %in% c(2,3)){
        extra_names <- expand_grid(prefix = "initial_logN",
                                    sex = paste0("_sex_", 1:dat$n_sex),
                                    maturity = paste0("_maturity_", 1:dat$n_maturity),
                                    shell = paste0("_shell_", 1:dat$n_shell),
                                    class = paste0("_class_", 1:dat$n_size_bins)) %>%
          mutate(par = paste0(prefix, sex, maturity, shell, class)) %>% pull(par)
        if(out$init_conditions_type == 3) extra_names <- extra_names[-out$ref_size_class]
        theta_names <- c(theta_names, extra_names)
      }
    }

    tmp <- read_main_extra(theta_names, blocks_per_group, n_env_par, legacy_cols = legacy_format)
    out$thetas <- list(main = tmp$main, extra = tmp$extra)

    # allometry ----

    out$lw_type <- nx(1)
    if(out$lw_type == 1){
      n_lw <- dat$n_sex * dat$n_maturity
      tmp <- matrix(nrow = n_lw, ncol = 2)
      for(i in 1:n_lw){ tmp[i,] <- nx(2) }
      out$allometry_pars <- as_tibble(tmp) %>% rename_all(~c("alpha","beta")) %>%
        bind_cols(expand_grid(maturity = 1:dat$n_maturity, sex = 1:dat$n_sex) %>% dplyr::select(sex, maturity), .)
      out$allometry <- NULL
    }
    if(out$lw_type %in% c(2,3)){
      lw_dim <- dat$n_sex * dat$n_maturity
      if(out$lw_type == 3){lw_dim <- lw_dim * (length(dat$start_year:dat$terminal_year) + n_proj_yrs + 1)}
      tmp <- matrix(nrow = lw_dim, ncol = dat$n_size_bins)
      for(i in 1:lw_dim){ tmp[i,] <- nx(dat$n_size_bins) }
      tmp <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)]))
      if(out$lw_type == 2){
        out$allometry <- tmp %>%
          bind_cols(expand_grid(maturity = 1:dat$n_maturity, sex = 1:dat$n_sex) %>% dplyr::select(sex, maturity), .) %>%
          pivot_longer(3:ncol(.), names_to = "size", values_to = "wt") %>% mutate(size = as.numeric(size))
      }
      if(out$lw_type == 3){
        out$allometry <- tmp %>%
          bind_cols(expand_grid(year = dat$start_year:(dat$terminal_year + n_proj_yrs + 1), maturity = 1:dat$n_maturity, sex = 1:dat$n_sex) %>%
                      dplyr::select(sex, maturity, year), .) %>%
          pivot_longer(4:ncol(.), names_to = "size", values_to = "wt") %>% mutate(size = as.numeric(size))
      }
      out$allometry_pars <- NULL
    }

    # maturity, legal ----

    tmp <- matrix(nrow = dat$n_sex, ncol = dat$n_size_bins)
    for(i in 1:dat$n_sex){ tmp[i,] <- nx(dat$n_size_bins) }
    out$maturity <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
      mutate(sex = 1:dat$n_sex) %>% pivot_longer(1:(ncol(.)-1), names_to = "size", values_to = "maturity") %>%
      mutate(size = as.numeric(size))

    tmp <- matrix(nrow = dat$n_sex, ncol = dat$n_size_bins)
    for(i in 1:dat$n_sex){ tmp[i,] <- nx(dat$n_size_bins) }
    out$legal <- as_tibble(tmp) %>% rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
      mutate(sex = 1:dat$n_sex) %>% pivot_longer(1:(ncol(.)-1), names_to = "size", values_to = "legal") %>%
      mutate(size = as.numeric(size))

    # growth parameter controls ----

    out$n_size_class_rec <- nx(dat$n_sex)
    out$use_func_maturity <- nx(1)

    growth_controls <- matrix(0, nrow = 3 * dat$n_sex, ncol = 3)
    for(i in 1:dat$n_sex){growth_controls[i,] <- nx(3)}
    for(i in 1:dat$n_sex){v <- nx(2); growth_controls[dat$n_sex + i, c(1,3)] <- v}
    if(dat$n_maturity == 2){
      for(i in 1:dat$n_sex){v <- nx(2); growth_controls[2*dat$n_sex + i, c(1,3)] <- v}
    }
    n_growth_rows <- if(dat$n_maturity == 2) 3 * dat$n_sex else 2 * dat$n_sex
    growth_controls <- growth_controls[1:n_growth_rows, , drop = FALSE]
    out$growth_controls <- as_tibble(growth_controls) %>%
      rename_all(~c("type_1", "type_2", "block")) %>%
      mutate(component = rep(c("growth_transition", "molt_probability", "mature_probability"), each = dat$n_sex)[1:n_growth_rows],
             sex = rep(1:dat$n_sex, 3)[1:n_growth_rows]) %>%
      dplyr::select(component, sex, type_1, type_2, block)

    n_years <- length(dat$start_year:dat$terminal_year)
    n_growth_groups <- if(dat$n_maturity == 2) 3*dat$n_sex else 2*dat$n_sex

    n_par_growth <- rep(0, n_growth_groups)
    for(ig in 1:n_growth_groups){
      if(ig <= dat$n_sex){
        t1 <- growth_controls[ig,1]; t2 <- growth_controls[ig,2]
        if(t1 %in% c(5,6)) {n_par_growth[ig] <- 3}
        else if(t1 == 7) {n_par_growth[ig] <- 4}
        else if(t1 %in% c(1,2)) {n_par_growth[ig] <- 0} # pre-specified matrix, handled separately below
        else if(t2 == 1) {n_par_growth[ig] <- 3}
        else if(t2 == 4) {n_par_growth[ig] <- 3}
        else if(t2 == 5) {n_par_growth[ig] <- 5}
        else if(t2 %in% c(2,3)) {n_par_growth[ig] <- dat$n_size_bins + 1}
        else {n_par_growth[ig] <- 0}
      }
      if(ig > dat$n_sex & ig <= 2*dat$n_sex){
        t1 <- growth_controls[ig,1]
        if(t1 == 2) {n_par_growth[ig] <- 2}
        else if(t1 == 3) {n_par_growth[ig] <- dat$n_size_bins}
        else {n_par_growth[ig] <- 0} # includes t1 %in% c(0,1): pre-specified / constant -- no estimated pars
      }
      if(ig > 2*dat$n_sex & ig <= 3*dat$n_sex){
        t1 <- growth_controls[ig,1]
        if(t1 == 2) {n_par_growth[ig] <- 2}
        else if(t1 == 3) {n_par_growth[ig] <- dat$n_size_bins}
        else {n_par_growth[ig] <- 0}
      }
    }

    growth_pars <- list()
    for(ig in 1:n_growth_groups){
      if(n_par_growth[ig] > 0){
        comp <- if(ig <= dat$n_sex) "growth_transition" else if (ig <= 2*dat$n_sex) "molt_probability" else "mature_probability"
        h <- ((ig - 1) %% dat$n_sex) + 1
        nm <- paste0(comp, "_sex_", h, "_par_", 1:n_par_growth[ig])
        tmp <- read_main_extra(nm, blocks_per_group, n_env_par, legacy_cols = FALSE)
        growth_pars[[paste0(comp, "_sex_", h)]] <- list(main = tmp$main, extra = tmp$extra)
      }
    }
    out$growth_pars <- growth_pars

    # custom (pre-specified) growth-transition / molt / mature probability matrices ----
    # Observed in real control files: pre-specified probability-at-size matrices are read as
    # one row per model year (start_year:terminal_year), n_size_bins columns, one such matrix
    # per sex, in ig (component, sex) order. NOTE: unlike the lw_type==3 weight matrix above,
    # this has only been verified against files with n_proj_yrs == 0 (the TPL's row count for
    # these matrices comes from a distinct "number of blocks with changing values" computation,
    # not simply nyr+nproj-syr+1) -- if you have a model with projection years AND a pre-specified
    # molt/mature probability matrix, this may need further adjustment; flag it if it fails here.
    custom_matrices <- list()
    for(h in 1:dat$n_sex){
      if(growth_controls[h, 1] %in% c(1,2)){ # pre-specified growth-transition or size-transition matrix
        tmp <- matrix(nrow = dat$n_size_bins, ncol = dat$n_size_bins)
        for(i in 1:dat$n_size_bins){ tmp[i,] <- nx(dat$n_size_bins) }
        custom_matrices[[paste0("growth_transition_sex_", h)]] <- as_tibble(tmp) %>%
          rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
          mutate(premolt_size = dat$size_bins[-length(dat$size_bins)]) %>% dplyr::select(premolt_size, everything())
      }
    }
    for(h in 1:dat$n_sex){
      ig <- dat$n_sex + h
      if(growth_controls[ig, 1] == 0){ # pre-specified molt probability
        tmp <- matrix(nrow = n_years, ncol = dat$n_size_bins)
        for(i in 1:n_years){ tmp[i,] <- nx(dat$n_size_bins) }
        custom_matrices[[paste0("molt_probability_sex_", h)]] <- as_tibble(tmp) %>%
          rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
          mutate(year = dat$start_year:dat$terminal_year) %>% dplyr::select(year, everything())
      }
    }
    if(dat$n_maturity == 2){
      for(h in 1:dat$n_sex){
        ig <- 2*dat$n_sex + h
        if(growth_controls[ig, 1] == 0){ # pre-specified mature probability
          tmp <- matrix(nrow = n_years, ncol = dat$n_size_bins)
          for(i in 1:n_years){ tmp[i,] <- nx(dat$n_size_bins) }
          custom_matrices[[paste0("mature_probability_sex_", h)]] <- as_tibble(tmp) %>%
            rename_all(~as.character(dat$size_bins[-length(dat$size_bins)])) %>%
            mutate(year = dat$start_year:dat$terminal_year) %>% dplyr::select(year, everything())
        }
      }
    }
    out$growth_custom_matrices <- if(length(custom_matrices) > 0) custom_matrices else NULL

    # natural mortality controls ----

    n_m_groups <- dat$n_maturity * dat$n_sex
    m_controls <- matrix(nrow = n_m_groups, ncol = 13)
    for(i in 1:n_m_groups){ m_controls[i,] <- nx(13) }
    out$natural_mortality_controls <- as_tibble(m_controls) %>%
      rename_all(~c("relative", "type", "extra", "brkpts", "mirror", "block", "block_fn",
                    "env_l", "env_vr", "rw", "rw_blk", "sigma_rw", "mirror_rw")) %>%
      mutate(sex = rep(1:dat$n_sex, each = dat$n_maturity), maturity = rep(1:dat$n_maturity, dat$n_sex)) %>%
      dplyr::select(sex, maturity, everything())

    max_m_breaks <- max(m_controls[,4])
    m_breaks <- NULL
    if(max_m_breaks > 0){
      m_breaks <- list()
      for(ig in 1:n_m_groups){
        if(m_controls[ig,4] > 0){ m_breaks[[ig]] <- nx(m_controls[ig,4]) }
      }
    }
    out$m_breaks <- m_breaks

    if(any(m_controls[,2] == 1)) stop("gmacs_read_ctl: spline-based natural mortality (M type = 1) is not yet supported.")

    m_par_names <- NULL
    for(h in 1:dat$n_sex){
      for(m in 1:dat$n_maturity){
        ig <- (h - 1) * dat$n_maturity + m
        if(m_controls[ig, 5] == 0){
          m_par_names <- c(m_par_names, paste0("M_base_sex_", h, "_maturity_", m))
          if(m_controls[ig, 4] > 0){
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_breakpoint_", 1:m_controls[ig,4]))
          }
          if(m_controls[ig, 6] > 0){
            nb <- block_count(m_controls[ig, 6], paste0("natural mortality (sex ", h, ", maturity ", m, ")"))
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_block_group_", m_controls[ig,6], "_block_", 1:nb))
          }
          if(m_controls[ig, 8] != 0){
            ne <- env_par_count(m_controls[ig, 9], paste0("natural mortality (sex ", h, ", maturity ", m, ")"))
            m_par_names <- c(m_par_names, paste0("M_sex_", h, "_maturity_", m, "_env_link_par_", 1:ne))
          }
        }
      }
    }
    n_Mpar <- length(m_par_names)
    tmp <- matrix(nrow = n_Mpar, ncol = 7)
    for(i in 1:n_Mpar){ tmp[i,] <- nx(7) }
    out$natural_mortality_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = m_par_names)

    # selectivity / retention parameter controls ----

    slx_bsex <- matrix(nrow = 2, ncol = dat$n_fleets)
    slx_type <- matrix(nrow = 2*dat$n_sex, ncol = dat$n_fleets)
    slx_extra <- matrix(nrow = 2*dat$n_sex, ncol = dat$n_fleets)
    slx_max_at_1 <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    slx_1_at_size <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    slx_nret <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)
    ret_max <- matrix(nrow = dat$n_sex, ncol = dat$n_fleets)

    slx_bsex[1,] <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_type[h,] <- nx(dat$n_fleets)}
    slx_include <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_extra[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_max_at_1[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_1_at_size[h,] <- nx(dat$n_fleets)}

    slx_bsex[2,] <- nx(dat$n_fleets)
    for(h in 1:dat$n_sex){slx_type[dat$n_sex+h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_nret[h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){slx_extra[dat$n_sex+h,] <- nx(dat$n_fleets)}
    for(h in 1:dat$n_sex){ret_max[h,] <- nx(dat$n_fleets)}

    out$selectivity_options <- list(sex_specific_selectivity = slx_bsex[1,], sex_specific_retention = slx_bsex[2,],
                                     selectivity_type = slx_type[1:dat$n_sex,,drop=FALSE],
                                     retention_type = slx_type[(dat$n_sex+1):(2*dat$n_sex),,drop=FALSE],
                                     selectivity_within_another_fleet = slx_include,
                                     selectivity_extra_pars = slx_extra[1:dat$n_sex,,drop=FALSE],
                                     retention_extra_pars = slx_extra[(dat$n_sex+1):(2*dat$n_sex),,drop=FALSE],
                                     max_selectivity_at_1 = slx_max_at_1, size_class_selectivity_1 = slx_1_at_size,
                                     retention_flag = slx_nret, estimate_max_retention = ret_max)

    n_par_selex <- function(type_code, extra_val, nclass){
      if(type_code < 0) return(0)
      if(type_code == 0) return(nclass)
      if(type_code == 1) return(extra_val)
      if(type_code == 2) return(2)
      if(type_code == 3) return(2)
      if(type_code == 4) return(3)
      if(type_code == 5) return(0) # flat = 0 -- fixed internally, not read from file
      if(type_code == 6) return(0) # flat = 1 -- fixed internally, not read from file
      if(type_code == 7) return(4)
      if(type_code == 8) return(2 + extra_val)
      if(type_code == 9) return(2 * extra_val)
      if(type_code == 10) return(2)
      if(type_code == 11) return(0)
      if(type_code == 12) return(2 * extra_val)
      if(type_code == 13) return(5)
      if(type_code == 14) return(2)
      if(type_code == 15) return(5)
      return(0)
    }

    sel_pars <- list(); ret_pars <- list()
    for(it in 1:2){
      for(h in 1:dat$n_sex){
        for(k in 1:dat$n_fleets){
          ipnt <- (it - 1) * dat$n_sex + h
          np <- n_par_selex(slx_type[ipnt, k], slx_extra[ipnt, k], dat$n_size_bins)
          bsex <- slx_bsex[it, k]
          if(np > 0 & (bsex == 1 | h == 1)){
            base <- if(it == 1) paste0("sel_fleet_", k, "_sex_", h) else paste0("ret_fleet_", k, "_sex_", h)
            nm <- paste0(base, "_par_", 1:np)
            tmp <- read_main_extra(nm, blocks_per_group, n_env_par, legacy_cols = FALSE)
            if(it == 1){ sel_pars[[base]] <- list(main = tmp$main, extra = tmp$extra) }
            else { ret_pars[[base]] <- list(main = tmp$main, extra = tmp$extra) }
          }
        }
      }
    }
    out$selectivity_pars <- sel_pars
    out$retention_pars <- ret_pars

    if(any(slx_type == 9) | any(slx_type == 12)) {
      warning("gmacs_read_ctl: cubic-spline selectivity (types 9/12) detected -- knot vs. value parameters are not distinguished in the output, only their combined count.")
    }

    # catchability controls ----

    n_surveys <- length(unique(dat$index$series))
    q_controls <- matrix(nrow = n_surveys, ncol = 10)
    for(i in 1:n_surveys){ q_controls[i,] <- nx(10) }
    out$catchability_options <- as_tibble(q_controls) %>%
      rename_all(~c("analytic", "lambda", "emphasis", "mirror", "block", "env_l", "env_vr", "rw", "rw_blk", "sigma_rw")) %>%
      bind_cols(tibble(index_series = unique(dat$index$series)), .)

    q_par_names <- NULL
    for(ii in 1:n_surveys){
      if(q_controls[ii,4] == 0){
        q_par_names <- c(q_par_names, paste0("survey_q_", ii))
        if(q_controls[ii,5] > 0){
          nb <- block_count(q_controls[ii,5], paste0("catchability (survey ", ii, ")"))
          q_par_names <- c(q_par_names, paste0("survey_q_", ii, "_block_group_", q_controls[ii,5], "_block_", 1:nb))
        }
        if(q_controls[ii,6] != 0){
          ne <- env_par_count(q_controls[ii,7], paste0("catchability (survey ", ii, ")"))
          q_par_names <- c(q_par_names, paste0("survey_q_", ii, "_env_link_par_", 1:ne))
        }
      }
    }
    n_qpar <- length(q_par_names)
    tmp <- matrix(nrow = n_qpar, ncol = 7)
    for(i in 1:n_qpar){ tmp[i,] <- nx(7) }
    out$catchability_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = q_par_names)

    # additional cv controls ----

    add_cv_controls <- matrix(nrow = n_surveys, ncol = 7)
    for(i in 1:n_surveys){ add_cv_controls[i,] <- nx(7) }
    out$additional_cv_options <- as_tibble(add_cv_controls) %>%
      rename_all(~c("mirror", "block", "env_l", "env_vr", "rw", "rw_blk", "sigma_rw")) %>%
      bind_cols(tibble(index_series = unique(dat$index$series)), .)

    add_cv_par_names <- NULL
    for(ii in 1:n_surveys){
      if(add_cv_controls[ii,1] == 0){
        add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii))
        if(add_cv_controls[ii,2] > 0){
          nb <- block_count(add_cv_controls[ii,2], paste0("additional CV (survey ", ii, ")"))
          add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii, "_block_group_", add_cv_controls[ii,2], "_block_", 1:nb))
        }
        if(add_cv_controls[ii,3] != 0){
          ne <- env_par_count(add_cv_controls[ii,4], paste0("additional CV (survey ", ii, ")"))
          add_cv_par_names <- c(add_cv_par_names, paste0("add_cv_", ii, "_env_link_par_", 1:ne))
        }
      }
    }
    n_addcv_par <- length(add_cv_par_names)
    tmp <- matrix(nrow = n_addcv_par, ncol = 7)
    for(i in 1:n_addcv_par){ tmp[i,] <- nx(7) }
    out$additional_cv_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = add_cv_par_names)

    # fishing mortality controls ----

    fm <- matrix(nrow = dat$n_fleets, ncol = 12)
    for(i in 1:dat$n_fleets){ fm[i,] <- nx(12) }
    out$fishing_mortality_options <- as_tibble(fm) %>%
      rename_all(~c("init_male_f", "init_female_f", "pen_sd_early", "pen_sd_later",
                    "phz_mean_f_male", "phz_mean_f_female", "lower_mean_f", "upper_mean_f",
                    "lower_ann_male_f", "upper_ann_male_f", "lower_ann_female_f", "upper_ann_female_f")) %>%
      bind_cols(tibble(fleet = dat$fleet_names), .)

    # size composition controls ----

    n_size_comps_in <- dat$n_size_series
    size_type_in <- nx(n_size_comps_in)
    tail_comp_in <- nx(n_size_comps_in)
    tail_pmin_in <- nx(n_size_comps_in)
    aggregator_in <- nx(n_size_comps_in)
    lf_catch_in <- nx(n_size_comps_in)
    lf_lambda_in <- nx(n_size_comps_in)
    lf_emphasis_in <- nx(n_size_comps_in)
    survey_for_q_in <- nx(n_size_comps_in)

    tibble(org_series = 1:n_size_comps_in, lik_type = size_type_in, tail_compression = tail_comp_in,
           pmin = tail_pmin_in, aggregator_code = aggregator_in, prediction_type = lf_catch_in,
           lambda_sample_size = lf_lambda_in, lambda = lf_emphasis_in, survey_q = survey_for_q_in) %>%
      left_join(dat$size_comp %>% distinct(org_series, fleet, sex, shell, maturity, type), by = "org_series") %>%
      dplyr::select(fleet, sex, shell, maturity, type, everything(), -org_series) -> out$size_composition_options

    n_size_comps <- max(aggregator_in)
    tmp <- matrix(nrow = n_size_comps, ncol = 7)
    for(i in 1:n_size_comps){ tmp[i,] <- nx(7) }
    out$size_composition_pars <- as_tibble(tmp) %>%
      rename_all(~c("initial", "lower_bound", "upper_bound", "prior_type", "prior_1", "prior_2", "phase")) %>%
      mutate(par = paste0("effective_sample_size_", 1:n_size_comps))

    # tagging, catch, and penalty emphasis ----

    out$emphasis_tagging <- nx(1)
    out$emphasis_catch <- nx(dat$n_catch_series)

    fm_pen <- matrix(nrow = dat$n_fleets, ncol = 4)
    for(i in 1:dat$n_fleets){ fm_pen[i,] <- nx(4) }
    out$fishing_mortality_pen <- as_tibble(fm_pen) %>%
      rename_all(~c("mean_male_fdevs", "mean_female_fdevs", "ann_male_fdevs", "ann_female_fdevs")) %>%
      bind_cols(tibble(fleet = dat$fleet_names), .)

    emphasis_factors <- nx(13)
    out$emphasis_factors <- tibble(penalty = c("log_fdev_sum_to_zero", "mean_f_regularization", "not_used", "not_used", "not_used",
                                               "rec_dev_smoothness", "mean_sex_ratio", "molt_prob_smoothness", "selex_smoothness",
                                               "init_n_smoothness", "ann_fdevs_male", "ann_fdevs_female", "dev_pars"),
                                    emphasis = emphasis_factors)

    # eof ----

    eof <- nx(1)
    if(eof == 9999){return(out)} else{stop(paste0("end of file not correct (expected 9999, got ", eof, ") -- ",
                                                    length(toks) - pos, " tokens remaining unread, debug"))}

  } else {
    stop(paste0("gmacs_read_ctl: version ", version, " is not supported. Currently only \"2.20.44\", \"3.00.01\", and \"3.00.02\" are implemented."))
  }

}
