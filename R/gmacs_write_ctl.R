#' Write .ctl file
#'
#' Write GMACS .ctl file in R
#' @param input Named list of control file contents needed to write file, look at output of gmacs_read_ctl()
#' @param file NULL. File path to write .ctl file
#' @param version NULL. Character string denoting GMACS version. Default: "2.20.44".

#' @return File saved in specified location, annotated the same way GMACS itself writes out
#'   "gmacs_in.ctl" when it reads a control file -- including the full option/type legends
#'   (growth transition/molt/mature-probability types, selectivity/retention types, natural
#'   mortality options, size-composition likelihood and tail-compression options) and the
#'   per-column explanatory comments (e.g. Block/Env_L/RW_blk/Sigma_RW), not just section
#'   headers and value lines.
#' @examples gmacs_write_ctl(input, file = "./AIGKC/models/2024/may/EAG/23.1b/EAG_23_1b.ctl")
#'
#' @export
#'
gmacs_write_ctl <- function(input, file = NULL, version = NULL){

  # create output matrix
  out <- matrix(nrow = 1e6)
  last <- 0 # location tracker

  if(is.null(version)){version = "3.00.03"}
  if(version %in% c("3.00.03")){

    # ---- helper: write a "main pars" + "extra pars" parameter group -----------------------
    # Mirrors read_main_extra() in gmacs_read_ctl(): writes n_par 14-column "main" lines, then
    # (in parameter order) any 8-column "extra" lines associated with a block or environmental
    # link, with the same header comments GMACS itself writes to gmacs_in.ctl.
    write_main_extra <- function(out, last, main, extra, header = NULL){
      if(!is.null(header)){out[last + 1,] <- header; last <- last + 1}
      out[last + 1,] <- "# MAIN PARS:  Initial  Lower_bound  Upper_bound Prior_type     Prior_1      Prior_2  Phase  Block Blk_fn  Env_L Env_vr     RW RW_Blk RW_Sigma"; last <- last + 1
      for(i in 1:nrow(main)){
        main %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
          paste(., "#", main$par[i]) -> out[last + i,]
      }
      last <- last + nrow(main)
      if(!is.null(extra) && nrow(extra) > 0){
        out[last + 1,] <- "# EXTRA PARS: Initial  Lower_bound  Upper_bound Prior_type      Prior_1     Prior_2  Phase    Reltve"; last <- last + 1
        for(i in 1:nrow(extra)){
          extra %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
            paste(., "#", extra$par[i]) -> out[last + i,]
        }
        last <- last + nrow(extra)
      } else {
        out[last + 1,] <- "# NO EXTRA PARS: Initial  Lower_bound  Upper_bound Prior_type      Prior_1     Prior_2  Phase    Reltve"; last <- last + 1
      }
      list(out = out, last = last)
    }

    # header ----
    out[last + 1,] <- paste0("## GMACS Version ", ifelse(!is.null(input$version), input$version, version), "; Control File"); last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # block structure ----
    out[last + 1,] <- "# Block structure"; last <- last + 1
    out[last + 1,] <- "# Number of block groups"; last <- last + 1
    n_block_groups <- if(!is.null(input$block_structure)) length(unique(input$block_structure$block_group)) else 0
    out[last + 1,] <- n_block_groups; last <- last + 1
    out[last + 1,] <- "# Block structure (number of blocks per block group)"; last <- last + 1
    blocks_per_group <- NULL
    if(n_block_groups > 0){
      for(i in 1:n_block_groups){
        nb <- input$block_structure %>% filter(block_group == i) %>% nrow()
        blocks_per_group[i] <- nb
        out[last + 1,] <- paste(nb, "# block group", i); last <- last + 1
      }
      out[last + 1,] <- "# The blocks"; last <- last + 1
      for(i in 1:n_block_groups){
        out[last + 1,] <- paste("#Block", i, ": "); last <- last + 1
        input$block_structure %>% filter(block_group == i) -> bg
        for(j in 1:nrow(bg)){
          out[last + 1,] <- paste(bg$l_blk[j], bg$u_blk[j], paste0("# block_group_", i, "_block_", j)); last <- last + 1
        }
      }
    }

    # environmental setup ----
    out[last + 1,] <- "# Number of environmental treatments"; last <- last + 1
    n_env_treat <- ifelse(!is.null(input$n_env_treatments), input$n_env_treatments, 0)
    out[last + 1,] <- n_env_treat; last <- last + 1
    n_env_par <- input$env_link_nums
    if(n_env_treat > 0){
      out[last + 1,] <- "# Number of links for each treatment"; last <- last + 1
      for(i in 1:n_env_treat){ out[last + 1,] <- n_env_par[i]; last <- last + 1 }
      for(ii in 1:n_env_treat){
        out[last + 1,] <- paste("# Treatment #", ii); last <- last + 1
        out[last + 1,] <- "# Var power Zscore"; last <- last + 1
        input$env_specs %>% filter(treatment == ii) -> tt
        for(jj in 1:nrow(tt)){
          out[last + 1,] <- paste(tt$env_index[jj], tt$power[jj], tt$zscore_start[jj], tt$zscore_end[jj]); last <- last + 1
        }
      }
    }

    # general controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "##  OTHER  CONTROLS"; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- paste(input$first_yr_rec, "# First year of recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$last_yr_rec, "# Last year of recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$rec_phase, "# Phase for recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$rec_sex_ratio_phase, "# Phase for recruitment sex-ratio estimation"); last <- last + 1
    out[last + 1,] <- paste(input$init_conditions_type, "# Initial conditions (0 = Unfished, 1 = Steady-state fished, 2 = Free parameters, 3 = Free parameters (revised)), 5 = zero population"); last <- last + 1
    out[last + 1,] <- paste(input$ref_size_class, "# Reference size-class for initial conditons = 3"); last <- last + 1
    out[last + 1,] <- paste(input$spr_lambda, "# Lambda (proportion of mature male biomass for SPR reference points)"); last <- last + 1
    out[last + 1,] <- paste(input$stock_recruit_relationship, "# Stock-Recruit-Relationship (0 = none, 1 = Beverton-Holt)"); last <- last + 1
    out[last + 1,] <- paste(input$use_yr_avg_sex_ratio, "# Use years specified to computed average sex ratio in the calculation of average recruitment for reference points (0 = off -i.e. Rec based on End year, 1 = on)"); last <- last + 1
    out[last + 1,] <- paste(input$years_to_compute_equilibria, "# Years to compute equilibria"); last <- last + 1
    out[last + 1,] <- paste(input$dev_phase, "# Phase for deviation parameters"); last <- last + 1
    out[last + 1,] <- paste(input$first_bias_correction, "# First year of bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$first_full_bias_correction, "# First full bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$last_full_bias_correction, "# Last full bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$last_bias_correction, "# Last year of bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$recruitment_size_distribution_option, "# recruitment size distribution option (0: standard way; 1: Tanner crab approach)"); last <- last + 1
    out[last + 1,] <- paste(input$terminal_molt, "# Molt to maturity is terminal (0=false; 1=true). If true, the calc_stock_recruitment_relationship() isn't called"); last <- last + 1
    out[last + 1,] <- paste(input$copy_growth_males_to_females, "# Set (0=false; 1=true) to copy growth from males to females"); last <- last + 1

    # thetas ----
    out[last + 1,] <- paste("# Expecting", nrow(input$thetas$main), "theta parameters"); last <- last + 1
    r <- write_main_extra(out, last, input$thetas$main, input$thetas$extra); out <- r$out; last <- r$last

    # allometry ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "## Allometry"; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "# weight-at-length input  method:"; last <- last + 1
    out[last + 1,] <- "## 1 = allometry  [w_l = a*l^b]"; last <- last + 1
    out[last + 1,] <- "## 2 = vector by sex"; last <- last + 1
    out[last + 1,] <- "## 3 = matrix by sex"; last <- last + 1
    out[last + 1,] <- paste(input$lw_type, " #--selected method"); last <- last + 1
    if(input$lw_type == 1){
      for(i in 1:nrow(input$allometry_pars)){
        out[last + 1,] <- paste(input$allometry_pars$alpha[i], input$allometry_pars$beta[i],
                                "#--sex", input$allometry_pars$sex[i], "; maturity", input$allometry_pars$maturity[i]); last <- last + 1
      }
    }
    if(input$lw_type %in% c(2,3)){
      group_cols <- if(input$lw_type == 2) c("sex","maturity") else c("sex","maturity","year")
      input$allometry %>% arrange(across(all_of(group_cols))) %>%
        pivot_wider(names_from = size, values_from = wt) -> tmp
      for(i in 1:nrow(tmp)){
        tmp %>% dplyr::select(-all_of(group_cols)) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
        last <- last + 1
      }
    }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # maturity, legal ----
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "## Proportion mature by sex and size"; last <- last + 1
    input$maturity %>% arrange(sex, size) %>% pivot_wider(names_from = size, values_from = maturity) -> tmp
    for(i in 1:nrow(tmp)){ tmp %>% dplyr::select(-sex) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]; last <- last + 1 }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "# Proportion legal by sex and size"; last <- last + 1
    input$legal %>% arrange(sex, size) %>% pivot_wider(names_from = size, values_from = legal) -> tmp
    for(i in 1:nrow(tmp)){ tmp %>% dplyr::select(-sex) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]; last <- last + 1 }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # growth parameter controls ----
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## GROWTH PARAMETER CONTROLS                                                            ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Maximum number of size-classes to which recruitment must occur"; last <- last + 1
    out[last + 1,] <- paste(input$n_size_class_rec, collapse = " "); last <- last + 1
    out[last + 1,] <- "# Use functional maturity for terminally molting animals (0=no; 1=Yes)?"; last <- last + 1
    out[last + 1,] <- input$use_func_maturity; last <- last + 1

    out[last + 1,] <- "# Growth transition"; last <- last + 1
    out[last + 1,] <- "##Type_1: Options for the growth matrix"; last <- last + 1
    out[last + 1,] <- "#  1: Pre-specified growth transition matrix (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  2: Pre-specified size transition matrix (molt probability is ignored)"; last <- last + 1
    out[last + 1,] <- "#  3: Growth increment is gamma distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  4: Post-molt size is gamma distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  5: Von Bert.: kappa varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  6: Von Bert.: Linf varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  7: Von Bert.: kappa and Linf varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  8: Growth increment is normally distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "## Type_2: Options for the growth increment model matrix"; last <- last + 1
    out[last + 1,] <- "#  1: Linear"; last <- last + 1
    out[last + 1,] <- "##     1. intercept "; last <- last + 1
    out[last + 1,] <- "##     2. slope"; last <- last + 1
    out[last + 1,] <- "##     3. gamma distribution scale parameter (on ln-scale)"; last <- last + 1
    out[last + 1,] <- "#  2: Individual"; last <- last + 1
    out[last + 1,] <- "#  3: Individual (Same as 2)"; last <- last + 1
    out[last + 1,] <- "#  4: Power law for mean post-molt size (3 parameters)"; last <- last + 1
    out[last + 1,] <- "##     1. ln-scale intercept "; last <- last + 1
    out[last + 1,] <- "##     2. ln-scale slope"; last <- last + 1
    out[last + 1,] <- "##     3. gamma distribution scale parameter (on ln-scale)"; last <- last + 1
    out[last + 1,] <- "#  5: Alternative power law for mean post-molt size (5 parameters)"; last <- last + 1
    out[last + 1,] <- "##     1. reference (small) pre-molt size (constant: must have phase < 0)"; last <- last + 1
    out[last + 1,] <- "##     2. mean post-molt size corresponding to 1."; last <- last + 1
    out[last + 1,] <- "##     3. reference (large) pre-molt size (constant: must have phase < 0)"; last <- last + 1
    out[last + 1,] <- "##     4. mean post-molt size corresponding to 3."; last <- last + 1
    out[last + 1,] <- "##     5. gamma distribution scale parameter (on arithmetic scale)"; last <- last + 1
    out[last + 1,] <- "#  Block: Block number for time-varying growth   "; last <- last + 1
    out[last + 1,] <- "## Type_1 Type_2  Block"; last <- last + 1
    n_sex <- length(unique(input$growth_controls$sex[input$growth_controls$component == "growth_transition"]))
    input$growth_controls %>% filter(component == "growth_transition") %>% arrange(sex) -> gc
    for(i in 1:nrow(gc)){ out[last + 1,] <- paste(gc$type_1[i], gc$type_2[i], gc$block[i]); last <- last + 1 }

    out[last + 1,] <- "# Molt probability"; last <- last + 1
    out[last + 1,] <- "# Type: Options for the molt probability function"; last <- last + 1
    out[last + 1,] <- "#  0: Pre-specified"; last <- last + 1
    out[last + 1,] <- "#  1: Constant at 1"; last <- last + 1
    out[last + 1,] <- "#  2: Logistic"; last <- last + 1
    out[last + 1,] <- "#  3: Individual"; last <- last + 1
    out[last + 1,] <- "#  Block: Block number for time-varying growth   "; last <- last + 1
    out[last + 1,] <- "## Type Block"; last <- last + 1
    input$growth_controls %>% filter(component == "molt_probability") %>% arrange(sex) -> mc
    for(i in 1:nrow(mc)){ out[last + 1,] <- paste(mc$type_1[i], mc$block[i]); last <- last + 1 }

    if(any(input$growth_controls$component == "mature_probability")){
      out[last + 1,] <- "# Mature probability"; last <- last + 1
      out[last + 1,] <- "# Type: Options for the mature probability function"; last <- last + 1
      out[last + 1,] <- "#  0: Pre-specified"; last <- last + 1
      out[last + 1,] <- "#  1: Constant at 1"; last <- last + 1
      out[last + 1,] <- "#  2: Logistic"; last <- last + 1
      out[last + 1,] <- "#  3: Individual"; last <- last + 1
      out[last + 1,] <- "# Block: Block number for time-varying growth   "; last <- last + 1
      out[last + 1,] <- "## Type Block"; last <- last + 1
      input$growth_controls %>% filter(component == "mature_probability") %>% arrange(sex) -> matc
      for(i in 1:nrow(matc)){ out[last + 1,] <- paste(matc$type_1[i], matc$block[i]); last <- last + 1 }
    }

    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## General parameter specificiations "; last <- last + 1
    out[last + 1,] <- "##  Initial: Initial value for the parameter (must lie between lower and upper)"; last <- last + 1
    out[last + 1,] <- "##  Lower & Upper: Range for the parameter"; last <- last + 1
    out[last + 1,] <- "##  Prior type:"; last <- last + 1
    out[last + 1,] <- "##   0: Uniform   - parameters are the range of the uniform prior"; last <- last + 1
    out[last + 1,] <- "##   1: Normal    - parameters are the mean and sd"; last <- last + 1
    out[last + 1,] <- "##   2: Lognormal - parameters are the mean and sd of the log"; last <- last + 1
    out[last + 1,] <- "##   3: Beta      - parameters are the two beta parameters [see dbeta]"; last <- last + 1
    out[last + 1,] <- "##   4: Gamma     - parameters are the two gamma parameters [see dgamma]"; last <- last + 1
    out[last + 1,] <- "##  Phase: Set equal to a negative number not to estimate"; last <- last + 1
    out[last + 1,] <- "##  Relative: 0: absolute; 1 relative "; last <- last + 1
    out[last + 1,] <- "##  Block: Block number for time-varying selectivity   "; last <- last + 1
    out[last + 1,] <- "##  Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "##  Env_L: Environmental link - options are 0:none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "##  EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "##  RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "##  RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "##  Sigma_RW: Sigma used for the random walk"; last <- last + 1
    for(nm in names(input$growth_pars)){
      out[last + 1,] <- paste("### Parameter inputs for", nm); last <- last + 1
      r <- write_main_extra(out, last, input$growth_pars[[nm]]$main, input$growth_pars[[nm]]$extra); out <- r$out; last <- r$last
    }

    # custom (pre-specified) growth-transition / molt / mature probability matrices ----
    # growth-transition matrices are nclass x nclass; molt/mature probability matrices are
    # one row for the base period plus one per block x nclass -- see gmacs_read_ctl().
    if(!is.null(input$growth_custom_matrices)){
      for(nm in names(input$growth_custom_matrices)){
        mat <- input$growth_custom_matrices[[nm]]
        out[last + 1,] <- paste("# Custom matrix:", nm); last <- last + 1
        id_col <- intersect(c("premolt_size", "year"), names(mat))
        mat %>% dplyr::select(-all_of(id_col)) -> mat_vals
        for(i in 1:nrow(mat_vals)){
          mat_vals %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
          last <- last + 1
        }
      }
    }

    # natural mortality controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## NATURAL MORTALITY PARAMETER CONTROLS                                                 ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Relative: 0 - absolute values; 1+ - based on another M-at-size vector (indexed by ig)"; last <- last + 1
    out[last + 1,] <- "# Type: 0 for standard; 1: Spline"; last <- last + 1
    out[last + 1,] <- "# Extra: control the number of knots for splines"; last <- last + 1
    out[last + 1,] <- "# Brkpts: number of changes in M by size"; last <- last + 1
    out[last + 1,] <- "# Mirror: Mirror M-at-size over to that for another partition (indexed by ig)"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying M-at-size"; last <- last + 1
    out[last + 1,] <- "# Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "# Mirror_RW: Should time-varying aspects be mirrored (Indexed by ig)"; last <- last + 1
    out[last + 1,] <- "## Relative?   Type   Extra  Brkpts  Mirror   Block  Blk_fn Env_L   EnvL_Vr      RW  RW_blk Sigma_RW Mirr_RW"; last <- last + 1
    input$natural_mortality_controls %>% arrange(sex, maturity) -> mctl
    for(i in 1:nrow(mctl)){
      mctl %>% dplyr::select(relative, type, extra, brkpts, mirror, block, block_fn, env_l, env_vr, rw, rw_blk, sigma_rw, mirror_rw) %>%
        .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
      last <- last + 1
    }
    if(!is.null(input$m_breaks)){
      out[last + 1,] <- "# MaxMbreaks"; last <- last + 1
      for(ig in 1:length(input$m_breaks)){
        if(!is.null(input$m_breaks[[ig]])){
          out[last + 1,] <- paste(paste(input$m_breaks[[ig]], collapse = " "), "# sex*maturity state", ig); last <- last + 1
        }
      }
    } else {
      out[last + 1,] <- "# No MaxMbreaks"; last <- last + 1
    }
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$natural_mortality_pars)){
      input$natural_mortality_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$natural_mortality_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # taus ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "# Natural mortality per season input type (1 = vector by season, 2 = matrix by season/year)"; last <- last + 1
    out[last + 1,] <- input$nat_m_input_type; last <- last + 1
    out[last + 1,] <- "# Proportion of the total natural mortality to be applied each season"; last <- last + 1
    n_tau <- ifelse(input$nat_m_input_type == 1, 1, nrow(input$tau))
    for(i in 1:n_tau){
      input$tau %>% dplyr::select(-year) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
      if(input$nat_m_input_type == 2){out[last + 1,] <- paste(out[last + 1,], "#", input$tau$year[i])}
      last <- last + 1
    }

    # selectivity / retention parameter controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## SELECTIVITY PARAMETERS CONTROLS                                                      ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## "; last <- last + 1
    out[last + 1,] <- "## Selectivity parameter controls"; last <- last + 1
    out[last + 1,] <- "## Selectivity (and retention) types"; last <- last + 1
    out[last + 1,] <- "##  <0: Mirror selectivity"; last <- last + 1
    out[last + 1,] <- "##   0: Nonparametric selectivity (one parameter per class)"; last <- last + 1
    out[last + 1,] <- "##   1: Nonparametric selectivity (one parameter per class, constant from last specified class)"; last <- last + 1
    out[last + 1,] <- "##   2: Logistic selectivity (inflection point and width (i.e. 1/slope))"; last <- last + 1
    out[last + 1,] <- "##   3: Logistic selectivity (50% and 95% selection)"; last <- last + 1
    out[last + 1,] <- "##   4: Double normal selectivity (3 parameters)"; last <- last + 1
    out[last + 1,] <- "##   5: Flat equal to zero (1 parameter; phase must be negative)"; last <- last + 1
    out[last + 1,] <- "##   6: Flat equal to one (1 parameter; phase must be negative)"; last <- last + 1
    out[last + 1,] <- "##   7: Flat-topped double normal selectivity (4 parameters)"; last <- last + 1
    out[last + 1,] <- "##   8: Declining logistic selectivity with initial values (50% and 95% selection plus extra)"; last <- last + 1
    out[last + 1,] <- "##   9: Cubic-spline (specified with knots and values at knots)"; last <- last + 1
    out[last + 1,] <- "##      Inputs: knots (in length units); values at knots (0-1) - at least one should have phase -1"; last <- last + 1
    out[last + 1,] <- "##  10: One parameter logistic selectivity (inflection point and slope)"; last <- last + 1
    out[last + 1,] <- "##  11: Pre-specified selectivity (matrix by year and class)"; last <- last + 1
    out[last + 1,] <- "##  12: Spline with 0 until one size-class and 1 after another"; last <- last + 1
    out[last + 1,] <- "##      Inputs: knots (in length units); values at knots (0-1) - at least one should have phase -1"; last <- last + 1
    out[last + 1,] <- "##  13: Stacked logistic"; last <- last + 1
    out[last + 1,] <- "##  14: Ascending normal (2 parameters: ascending width; size at mode)"; last <- last + 1
    out[last + 1,] <- "## Selectivity specifications --"; last <- last + 1
    out[last + 1,] <- "## Extra (type 1): number of selectivity parameters to estimated"; last <- last + 1
    if(!is.null(input$fishing_mortality_options)){
      out[last + 1,] <- paste("#", paste(input$fishing_mortality_options$fleet, collapse = " ")); last <- last + 1
    }
    so <- input$selectivity_options
    out[last + 1,] <- paste(paste(so$sex_specific_selectivity, collapse = " "), "# is selectivity sex-specific? (1=Yes; 0=No)"); last <- last + 1
    for(h in 1:nrow(so$selectivity_type)){ out[last + 1,] <- paste(paste(so$selectivity_type[h,], collapse = " "), "# sex", h, "selectivity type"); last <- last + 1 }
    out[last + 1,] <- paste(paste(so$selectivity_within_another_fleet, collapse = " "), "# selectivity within another gear"); last <- last + 1
    for(h in 1:nrow(so$selectivity_extra_pars)){ out[last + 1,] <- paste(paste(so$selectivity_extra_pars[h,], collapse = " "), "# sex", h, "extra parameters for each pattern"); last <- last + 1 }
    for(h in 1:nrow(so$max_selectivity_at_1)){ out[last + 1,] <- paste(paste(so$max_selectivity_at_1[h,], collapse = " "), "# sex", h, ": is maximum selectivity at size forced to equal 1 (1) or not (0)"); last <- last + 1 }
    for(h in 1:nrow(so$size_class_selectivity_1)){ out[last + 1,] <- paste(paste(so$size_class_selectivity_1[h,], collapse = " "), "# size-class at which selectivity is forced to equal 1 (ignored if the previous input is 1)"); last <- last + 1 }
    out[last + 1,] <- "## Retention specifications --"; last <- last + 1
    out[last + 1,] <- paste(paste(so$sex_specific_retention, collapse = " "), "# is retention sex-specific? (1=Yes; 0=No)"); last <- last + 1
    for(h in 1:nrow(so$retention_type)){ out[last + 1,] <- paste(paste(so$retention_type[h,], collapse = " "), "# sex", h, "retention type"); last <- last + 1 }
    for(h in 1:nrow(so$retention_flag)){ out[last + 1,] <- paste(paste(so$retention_flag[h,], collapse = " "), "# sex", h, "retention flag (0 = no, 1 = yes)"); last <- last + 1 }
    for(h in 1:nrow(so$retention_extra_pars)){ out[last + 1,] <- paste(paste(so$retention_extra_pars[h,], collapse = " "), "# sex", h, "extra parameters for each pattern"); last <- last + 1 }
    for(h in 1:nrow(so$estimate_max_retention)){ out[last + 1,] <- paste(paste(so$estimate_max_retention[h,], collapse = " "), "# sex", h, "- should maximum retention be estimated (1=Yes; 0=No)"); last <- last + 1 }
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## General parameter specificiations "; last <- last + 1
    out[last + 1,] <- "##  Initial: Initial value for the parameter (must lie between lower and upper)"; last <- last + 1
    out[last + 1,] <- "##  Lower & Upper: Range for the parameter"; last <- last + 1
    out[last + 1,] <- "##  Prior type:"; last <- last + 1
    out[last + 1,] <- "##   0: Uniform   - parameters are the range of the uniform prior"; last <- last + 1
    out[last + 1,] <- "##   1: Normal    - parameters are the mean and sd"; last <- last + 1
    out[last + 1,] <- "##   2: Lognormal - parameters are the mean and sd of the log"; last <- last + 1
    out[last + 1,] <- "##   3: Beta      - parameters are the two beta parameters [see dbeta]"; last <- last + 1
    out[last + 1,] <- "##   4: Gamma     - parameters are the two gamma parameters [see dgamma]"; last <- last + 1
    out[last + 1,] <- "##  Phase: Set equal to a negative number not to estimate"; last <- last + 1
    out[last + 1,] <- "##  Relative: 0: absolute; 1 relative "; last <- last + 1
    out[last + 1,] <- "##  Block: Block number for time-varying selectivity   "; last <- last + 1
    out[last + 1,] <- "##  Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "##  Env_L: Environmental link - options are 0:none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "##  EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "##  RW: 0: no random walk changes; 1: devs are exponentiated and multiplied; 2: devs are additive (sel params only)"; last <- last + 1
    out[last + 1,] <- "##  RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "##  Sigma_RW: Sigma used for the random walk"; last <- last + 1

    for(nm in names(input$selectivity_pars)){
      r <- write_main_extra(out, last, input$selectivity_pars[[nm]]$main, input$selectivity_pars[[nm]]$extra,
                            header = paste("# Inputs for", nm)); out <- r$out; last <- r$last
    }
    for(nm in names(input$retention_pars)){
      r <- write_main_extra(out, last, input$retention_pars[[nm]]$main, input$retention_pars[[nm]]$extra,
                            header = paste("# Inputs for", nm)); out <- r$out; last <- r$last
    }

    # pre-specified selectivity / retention, one row per year
    if(!is.null(input$selectivity_custom)){
      for(nm in names(input$selectivity_custom)){
        mat <- input$selectivity_custom[[nm]]
        out[last + 1,] <- paste("# Pre-specified values for", nm); last <- last + 1
        for(i in 1:nrow(mat)){
          mat %>% dplyr::select(-year) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
            paste(., "#", mat$year[i]) -> out[last + 1,]
          last <- last + 1
        }
      }
    }

    # catchability controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## CATCHABILITY PARAMETER CONTROLS                                                      ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Catchability (specifications)"; last <- last + 1
    out[last + 1,] <- "# Analytic: should q be estimated analytically (1) or not (0)"; last <- last + 1
    out[last + 1,] <- "# Lambda: the weight lambda"; last <- last + 1
    out[last + 1,] <- "# Emphasis: the weighting emphasis"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying q"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "## Analytic  Lambda Emphasis  Mirror   Block   Env_L EnvL_Vr      RW  RW_blk Sigma_RW"; last <- last + 1
    for(i in 1:nrow(input$catchability_options)){
      input$catchability_options %>% dplyr::select(-index_series) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#--Survey", input$catchability_options$index_series[i]) -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "# Catchability (parameters)"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$catchability_pars)){
      input$catchability_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$catchability_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # additional cv controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## ADDITIONAL CV PARAMETER CONTROLS                                                     ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Additiional CV controls (specifications)"; last <- last + 1
    out[last + 1,] <- "# Mirror: should additional variance be mirrored (value > 1) or not (0)?"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying additional variance"; last <- last + 1
    out[last + 1,] <- "# Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "##   Mirror   Block   Env_L EnvL_Vr     RW   RW_blk Sigma_RW"; last <- last + 1
    for(i in 1:nrow(input$additional_cv_options)){
      input$additional_cv_options %>% dplyr::select(-index_series) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "# Additional variance (parameters)"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$additional_cv_pars)){
      input$additional_cv_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$additional_cv_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # fishing mortality controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## CONTROLS ON F                                                                        ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Controls on F"; last <- last + 1
    out[last + 1,] <- "#--male init F's are arithmetic scale, female init F's are multiplicative offsets"; last <- last + 1
    out[last + 1,] <- "#  -Init Mean F-   -----Pen_SD-----     -Mean F Phase-   -Mean F Bounds- -Annual Male F-  -Mean Female F-"; last <- last + 1
    out[last + 1,] <- "#  male   female    (early)  (later)     males  females    lower  upper     lower upper      lower upper"; last <- last + 1
    for(i in 1:nrow(input$fishing_mortality_options)){
      input$fishing_mortality_options %>% dplyr::select(-fleet) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$fishing_mortality_options$fleet[i]) -> out[last + 1,]
      last <- last + 1
    }

    # size composition controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## SIZE COMPOSITIONS OPTIONS                                                            ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## One column for each data matrix in order of entry into dat file                      ##"; last <- last + 1
    out[last + 1,] <- "## LEGEND                                                                               ##"; last <- last + 1
    out[last + 1,] <- "##     Likelihood: 1 = Multinomial with estimated/fixed sample size                     ##"; last <- last + 1
    out[last + 1,] <- "##                 2 = Robust approximation to multinomial                              ##"; last <- last + 1
    out[last + 1,] <- "##                 3 = logistic normal (NIY)                                            ##"; last <- last + 1
    out[last + 1,] <- "##                 4 = multivariate-t (NIY)                                             ##"; last <- last + 1
    out[last + 1,] <- "##                 5 = Dirichlet-Multinomial                                            ##"; last <- last + 1
    out[last + 1,] <- "##                 6 = Dirichlet-Multinomial Alt (Thorson et al 206 rec'd)              ##"; last <- last + 1
    out[last + 1,] <- "##                 7 = Multinomial Alternative (exact fit has nll=0)                    ##"; last <- last + 1
    out[last + 1,] <- "## AUTO TAIL COMPRESSION                                                                ##"; last <- last + 1
    out[last + 1,] <- "##     pmin is the cumulative proportion used in tail compression                       ##"; last <- last + 1
    out[last + 1,] <- "## CALCULATION/EXTENSION OPTIONS                                                        ##"; last <- last + 1
    out[last + 1,] <- "##   1 - as fishery catch data, scale extended comps by sample sizes                    ##"; last <- last + 1
    out[last + 1,] <- "##   2 - as survey data                                                                 ##"; last <- last + 1
    out[last + 1,] <- "##  -1 - as fishery catch data, do not scale comps by sample sizes                      ##"; last <- last + 1
    out[last + 1,] <- "##  -2 - as surveyh data, do not scale comps by sample sizes                            ##"; last <- last + 1
    out[last + 1,] <- "## NOTE: when fitting 'extended' size comps                                             ##"; last <- last + 1
    out[last + 1,] <- "##   for fishery comps, 1 is appropriate for normalized input comps                     ##"; last <- last + 1
    out[last + 1,] <- "##                      3 ia appropriate for inputs comps scaled to catch abundance     ##"; last <- last + 1
    out[last + 1,] <- "##   otherwise the choice is irrelevant                                                 ##"; last <- last + 1
    out[last + 1,] <- "## ———————————————————————————————————————————————————————————————————————————————————— ##"; last <- last + 1
    sco <- input$size_composition_options
    out[last + 1,] <- paste("#", paste(sco$fleet, collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$sex == 1, " M  ", ifelse(sco$sex == 2, " F  ", "M+F ")), collapse = " ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$type == 1, "ret", ifelse(sco$type == 2, "dsc", "tot")), collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$shell == 1, " NS ", ifelse(sco$shell == 2, " OS ", "N+S ")), collapse = " ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$maturity == 1, "mat", ifelse(sco$maturity == 2, "imm", "I+M")), collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lik_type, collapse = " "), "# Type of likelihood"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$tail_compression, collapse = " "), "# Auto tail compression"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$pmin, collapse = " "), "# Auto tail compression (pmin)"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$aggregator_code, collapse = " "), "# Composition aggregator codes"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$prediction_type, collapse = " "), "# CALCULATION/EXTENSION options (see box above)"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lambda_sample_size, collapse = " "), "# Lambda for effective sample size"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lambda, collapse = " "), "# Lambda for overall likelihood"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$survey_q, collapse = " "), "# Survey to set Q for this comp"); last <- last + 1
    out[last + 1,] <- "#--the number of parameters listed here must match the MAXIMUM composition aggregator index"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$size_composition_pars)){
      input$size_composition_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$size_composition_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # tagging, catch, and penalty emphasis ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## EMPHASIS FACTORS                                                                     ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- paste(input$emphasis_tagging, "# Emphasis on tagging data"); last <- last + 1
    out[last + 1,] <- paste(paste(input$emphasis_catch, collapse = " "), "# Emphasis on Catch: (by catch dataframes)"); last <- last + 1
    out[last + 1,] <- "# Weights for penalties 1, 11, and 12"; last <- last + 1
    out[last + 1,] <- "#   Mean_M_fdevs | Mean_F_fdevs |  Ann_M_fdevs |  Ann_F_fdevs"; last <- last + 1
    for(i in 1:nrow(input$fishing_mortality_pen)){
      input$fishing_mortality_pen %>% dplyr::select(-fleet) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$fishing_mortality_pen$fleet[i]) -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "## Emphasis Factors (Priors/Penalties: 13 values) ##"; last <- last + 1
    pen_labels <- c("Penalty on log_fdev (male+combined; female) to ensure they sum to zero",
                    "Penalty on mean F by fleet to regularize the solution",
                    "Not used", "Not used", "Not used",
                    "Smoothness penalty on the recruitment devs",
                    "Penalty on the difference of the mean_sex_ratio from 0.5",
                    "Smoothness penalty on molting probability",
                    "Smoothness penalty on selectivity patterns with class-specific coefficients",
                    "Smoothness penalty on initial numbers at length",
                    "Penalty on annual F-devs for males by fleet",
                    "Penalty on annual F-devs for females by fleet",
                    "Penalty on deviation parameters")
    for(i in 1:13){
      out[last + 1,] <- paste(input$emphasis_factors$emphasis[i], "#--", pen_labels[i]); last <- last + 1
    }

    # eof ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "9999"; last <- last + 1

    # write
    writeLines(out[!is.na(out[,1]),], file)

  }
  if(version %in% c("3.00.01", "3.00.02")){

    # ---- helper: write a "main pars" + "extra pars" parameter group -----------------------
    # Mirrors read_main_extra() in gmacs_read_ctl(): writes n_par 14-column "main" lines, then
    # (in parameter order) any 8-column "extra" lines associated with a block or environmental
    # link, with the same header comments GMACS itself writes to gmacs_in.ctl.
    write_main_extra <- function(out, last, main, extra, header = NULL){
      if(!is.null(header)){out[last + 1,] <- header; last <- last + 1}
      out[last + 1,] <- "# MAIN PARS:  Initial  Lower_bound  Upper_bound Prior_type     Prior_1      Prior_2  Phase  Block Blk_fn  Env_L Env_vr     RW RW_Blk RW_Sigma"; last <- last + 1
      for(i in 1:nrow(main)){
        main %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
          paste(., "#", main$par[i]) -> out[last + i,]
      }
      last <- last + nrow(main)
      if(!is.null(extra) && nrow(extra) > 0){
        out[last + 1,] <- "# EXTRA PARS: Initial  Lower_bound  Upper_bound Prior_type      Prior_1     Prior_2  Phase    Reltve"; last <- last + 1
        for(i in 1:nrow(extra)){
          extra %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
            paste(., "#", extra$par[i]) -> out[last + i,]
        }
        last <- last + nrow(extra)
      } else {
        out[last + 1,] <- "# NO EXTRA PARS: Initial  Lower_bound  Upper_bound Prior_type      Prior_1     Prior_2  Phase    Reltve"; last <- last + 1
      }
      list(out = out, last = last)
    }

    # header ----
    out[last + 1,] <- paste0("## GMACS Version ", ifelse(!is.null(input$version), input$version, version), "; Control File"); last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # block structure ----
    out[last + 1,] <- "# Block structure"; last <- last + 1
    out[last + 1,] <- "# Number of block groups"; last <- last + 1
    n_block_groups <- if(!is.null(input$block_structure)) length(unique(input$block_structure$block_group)) else 0
    out[last + 1,] <- n_block_groups; last <- last + 1
    out[last + 1,] <- "# Block structure (number of blocks per block group)"; last <- last + 1
    blocks_per_group <- NULL
    if(n_block_groups > 0){
      for(i in 1:n_block_groups){
        nb <- input$block_structure %>% filter(block_group == i) %>% nrow()
        blocks_per_group[i] <- nb
        out[last + 1,] <- paste(nb, "# block group", i); last <- last + 1
      }
      out[last + 1,] <- "# The blocks"; last <- last + 1
      for(i in 1:n_block_groups){
        out[last + 1,] <- paste("#Block", i, ": "); last <- last + 1
        input$block_structure %>% filter(block_group == i) -> bg
        for(j in 1:nrow(bg)){
          out[last + 1,] <- paste(bg$l_blk[j], bg$u_blk[j], paste0("# block_group_", i, "_block_", j)); last <- last + 1
        }
      }
    }

    # environmental setup ----
    out[last + 1,] <- "# Number of environmental treatments"; last <- last + 1
    n_env_treat <- ifelse(!is.null(input$n_env_treatments), input$n_env_treatments, 0)
    out[last + 1,] <- n_env_treat; last <- last + 1
    n_env_par <- input$env_link_nums
    if(n_env_treat > 0){
      out[last + 1,] <- "# Number of links for each treatment"; last <- last + 1
      for(i in 1:n_env_treat){ out[last + 1,] <- n_env_par[i]; last <- last + 1 }
      for(ii in 1:n_env_treat){
        out[last + 1,] <- paste("# Treatment #", ii); last <- last + 1
        out[last + 1,] <- "# Var power Zscore"; last <- last + 1
        input$env_specs %>% filter(treatment == ii) -> tt
        for(jj in 1:nrow(tt)){
          out[last + 1,] <- paste(tt$env_index[jj], tt$power[jj], tt$zscore_start[jj], tt$zscore_end[jj]); last <- last + 1
        }
      }
    }

    # general controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "##  OTHER  CONTROLS"; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- paste(input$first_yr_rec, "# First year of recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$last_yr_rec, "# Last year of recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$rec_phase, "# Phase for recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$rec_sex_ratio_phase, "# Phase for recruitment sex-ratio estimation"); last <- last + 1
    out[last + 1,] <- paste(input$init_sex_ratio, "# Initial value for recruitment sex-ratio"); last <- last + 1
    out[last + 1,] <- paste(input$init_conditions_type, "# Initial conditions (0 = Unfished, 1 = Steady-state fished, 2 = Free parameters, 3 = Free parameters (revised)), 5 = zero population"); last <- last + 1
    out[last + 1,] <- paste(input$ref_size_class, "# Reference size-class for initial conditons = 3"); last <- last + 1
    out[last + 1,] <- paste(input$spr_lambda, "# Lambda (proportion of mature male biomass for SPR reference points)"); last <- last + 1
    out[last + 1,] <- paste(input$stock_recruit_relationship, "# Stock-Recruit-Relationship (0 = none, 1 = Beverton-Holt)"); last <- last + 1
    out[last + 1,] <- paste(input$use_yr_avg_sex_ratio, "# Use years specified to computed average sex ratio in the calculation of average recruitment for reference points (0 = off -i.e. Rec based on End year, 1 = on)"); last <- last + 1
    out[last + 1,] <- paste(input$years_to_compute_equilibria, "# Years to compute equilibria"); last <- last + 1
    out[last + 1,] <- paste(input$dev_phase, "# Phase for deviation parameters"); last <- last + 1
    out[last + 1,] <- paste(input$first_bias_correction, "# First year of bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$first_full_bias_correction, "# First full bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$last_full_bias_correction, "# Last full bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$last_bias_correction, "# Last year of bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$recruitment_size_distribution_option, "# recruitment size distribution option (0: standard way; 1: Tanner crab approach)"); last <- last + 1
    out[last + 1,] <- paste(input$terminal_molt, "# Molt to maturity is terminal (0=false; 1=true). If true, the calc_stock_recruitment_relationship() isn't called"); last <- last + 1
    out[last + 1,] <- paste(input$copy_growth_males_to_females, "# Set (0=false; 1=true) to copy growth from males to females"); last <- last + 1

    # thetas ----
    out[last + 1,] <- paste("# Expecting", nrow(input$thetas$main), "theta parameters"); last <- last + 1
    r <- write_main_extra(out, last, input$thetas$main, input$thetas$extra); out <- r$out; last <- r$last

    # allometry ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "## Allometry"; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "# weight-at-length input  method:"; last <- last + 1
    out[last + 1,] <- "## 1 = allometry  [w_l = a*l^b]"; last <- last + 1
    out[last + 1,] <- "## 2 = vector by sex"; last <- last + 1
    out[last + 1,] <- "## 3 = matrix by sex"; last <- last + 1
    out[last + 1,] <- paste(input$lw_type, " #--selected method"); last <- last + 1
    if(input$lw_type == 1){
      for(i in 1:nrow(input$allometry_pars)){
        out[last + 1,] <- paste(input$allometry_pars$alpha[i], input$allometry_pars$beta[i],
                                 "#--sex", input$allometry_pars$sex[i], "; maturity", input$allometry_pars$maturity[i]); last <- last + 1
      }
    }
    if(input$lw_type %in% c(2,3)){
      group_cols <- if(input$lw_type == 2) c("sex","maturity") else c("sex","maturity","year")
      input$allometry %>% arrange(across(all_of(group_cols))) %>%
        pivot_wider(names_from = size, values_from = wt) -> tmp
      for(i in 1:nrow(tmp)){
        tmp %>% dplyr::select(-all_of(group_cols)) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
        last <- last + 1
      }
    }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # maturity, legal ----
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "## Proportion mature by sex and size"; last <- last + 1
    input$maturity %>% arrange(sex, size) %>% pivot_wider(names_from = size, values_from = maturity) -> tmp
    for(i in 1:nrow(tmp)){ tmp %>% dplyr::select(-sex) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]; last <- last + 1 }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "# Proportion legal by sex and size"; last <- last + 1
    input$legal %>% arrange(sex, size) %>% pivot_wider(names_from = size, values_from = legal) -> tmp
    for(i in 1:nrow(tmp)){ tmp %>% dplyr::select(-sex) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]; last <- last + 1 }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # growth parameter controls ----
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## GROWTH PARAMETER CONTROLS                                                            ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Maximum number of size-classes to which recruitment must occur"; last <- last + 1
    out[last + 1,] <- paste(input$n_size_class_rec, collapse = " "); last <- last + 1
    out[last + 1,] <- "# Use functional maturity for terminally molting animals (0=no; 1=Yes)?"; last <- last + 1
    out[last + 1,] <- input$use_func_maturity; last <- last + 1

    out[last + 1,] <- "# Growth transition"; last <- last + 1
    out[last + 1,] <- "##Type_1: Options for the growth matrix"; last <- last + 1
    out[last + 1,] <- "#  1: Pre-specified growth transition matrix (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  2: Pre-specified size transition matrix (molt probability is ignored)"; last <- last + 1
    out[last + 1,] <- "#  3: Growth increment is gamma distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  4: Post-molt size is gamma distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  5: Von Bert.: kappa varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  6: Von Bert.: Linf varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  7: Von Bert.: kappa and Linf varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  8: Growth increment is normally distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "## Type_2: Options for the growth increment model matrix"; last <- last + 1
    out[last + 1,] <- "#  1: Linear"; last <- last + 1
    out[last + 1,] <- "##     1. intercept "; last <- last + 1
    out[last + 1,] <- "##     2. slope"; last <- last + 1
    out[last + 1,] <- "##     3. gamma distribution scale parameter (on ln-scale)"; last <- last + 1
    out[last + 1,] <- "#  2: Individual"; last <- last + 1
    out[last + 1,] <- "#  3: Individual (Same as 2)"; last <- last + 1
    out[last + 1,] <- "#  4: Power law for mean post-molt size (3 parameters)"; last <- last + 1
    out[last + 1,] <- "##     1. ln-scale intercept "; last <- last + 1
    out[last + 1,] <- "##     2. ln-scale slope"; last <- last + 1
    out[last + 1,] <- "##     3. gamma distribution scale parameter (on ln-scale)"; last <- last + 1
    out[last + 1,] <- "#  5: Alternative power law for mean post-molt size (5 parameters)"; last <- last + 1
    out[last + 1,] <- "##     1. reference (small) pre-molt size (constant: must have phase < 0)"; last <- last + 1
    out[last + 1,] <- "##     2. mean post-molt size corresponding to 1."; last <- last + 1
    out[last + 1,] <- "##     3. reference (large) pre-molt size (constant: must have phase < 0)"; last <- last + 1
    out[last + 1,] <- "##     4. mean post-molt size corresponding to 3."; last <- last + 1
    out[last + 1,] <- "##     5. gamma distribution scale parameter (on arithmetic scale)"; last <- last + 1
    out[last + 1,] <- "#  Block: Block number for time-varying growth   "; last <- last + 1
    out[last + 1,] <- "## Type_1 Type_2  Block"; last <- last + 1
    n_sex <- length(unique(input$growth_controls$sex[input$growth_controls$component == "growth_transition"]))
    input$growth_controls %>% filter(component == "growth_transition") %>% arrange(sex) -> gc
    for(i in 1:nrow(gc)){ out[last + 1,] <- paste(gc$type_1[i], gc$type_2[i], gc$block[i]); last <- last + 1 }

    out[last + 1,] <- "# Molt probability"; last <- last + 1
    out[last + 1,] <- "# Type: Options for the molt probability function"; last <- last + 1
    out[last + 1,] <- "#  0: Pre-specified"; last <- last + 1
    out[last + 1,] <- "#  1: Constant at 1"; last <- last + 1
    out[last + 1,] <- "#  2: Logistic"; last <- last + 1
    out[last + 1,] <- "#  3: Individual"; last <- last + 1
    out[last + 1,] <- "#  Block: Block number for time-varying growth   "; last <- last + 1
    out[last + 1,] <- "## Type Block"; last <- last + 1
    input$growth_controls %>% filter(component == "molt_probability") %>% arrange(sex) -> mc
    for(i in 1:nrow(mc)){ out[last + 1,] <- paste(mc$type_1[i], mc$block[i]); last <- last + 1 }

    if(any(input$growth_controls$component == "mature_probability")){
      out[last + 1,] <- "# Mature probability"; last <- last + 1
      out[last + 1,] <- "# Type: Options for the mature probability function"; last <- last + 1
      out[last + 1,] <- "#  0: Pre-specified"; last <- last + 1
      out[last + 1,] <- "#  1: Constant at 1"; last <- last + 1
      out[last + 1,] <- "#  2: Logistic"; last <- last + 1
      out[last + 1,] <- "#  3: Individual"; last <- last + 1
      out[last + 1,] <- "# Block: Block number for time-varying growth   "; last <- last + 1
      out[last + 1,] <- "## Type Block"; last <- last + 1
      input$growth_controls %>% filter(component == "mature_probability") %>% arrange(sex) -> matc
      for(i in 1:nrow(matc)){ out[last + 1,] <- paste(matc$type_1[i], matc$block[i]); last <- last + 1 }
    }

    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## General parameter specificiations "; last <- last + 1
    out[last + 1,] <- "##  Initial: Initial value for the parameter (must lie between lower and upper)"; last <- last + 1
    out[last + 1,] <- "##  Lower & Upper: Range for the parameter"; last <- last + 1
    out[last + 1,] <- "##  Prior type:"; last <- last + 1
    out[last + 1,] <- "##   0: Uniform   - parameters are the range of the uniform prior"; last <- last + 1
    out[last + 1,] <- "##   1: Normal    - parameters are the mean and sd"; last <- last + 1
    out[last + 1,] <- "##   2: Lognormal - parameters are the mean and sd of the log"; last <- last + 1
    out[last + 1,] <- "##   3: Beta      - parameters are the two beta parameters [see dbeta]"; last <- last + 1
    out[last + 1,] <- "##   4: Gamma     - parameters are the two gamma parameters [see dgamma]"; last <- last + 1
    out[last + 1,] <- "##  Phase: Set equal to a negative number not to estimate"; last <- last + 1
    out[last + 1,] <- "##  Relative: 0: absolute; 1 relative "; last <- last + 1
    out[last + 1,] <- "##  Block: Block number for time-varying selectivity   "; last <- last + 1
    out[last + 1,] <- "##  Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "##  Env_L: Environmental link - options are 0:none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "##  EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "##  RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "##  RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "##  Sigma_RW: Sigma used for the random walk"; last <- last + 1
    for(nm in names(input$growth_pars)){
      out[last + 1,] <- paste("### Parameter inputs for", nm); last <- last + 1
      r <- write_main_extra(out, last, input$growth_pars[[nm]]$main, input$growth_pars[[nm]]$extra); out <- r$out; last <- r$last
    }

    # custom (pre-specified) growth-transition / molt / mature probability matrices ----
    # growth-transition matrices are nclass x nclass; molt/mature probability matrices are
    # one row for the base period plus one per block x nclass -- see gmacs_read_ctl().
    if(!is.null(input$growth_custom_matrices)){
      for(nm in names(input$growth_custom_matrices)){
        mat <- input$growth_custom_matrices[[nm]]
        out[last + 1,] <- paste("# Custom matrix:", nm); last <- last + 1
        id_col <- intersect(c("premolt_size", "year"), names(mat))
        mat %>% dplyr::select(-all_of(id_col)) -> mat_vals
        for(i in 1:nrow(mat_vals)){
          mat_vals %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
          last <- last + 1
        }
      }
    }

    # natural mortality controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## NATURAL MORTALITY PARAMETER CONTROLS                                                 ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Relative: 0 - absolute values; 1+ - based on another M-at-size vector (indexed by ig)"; last <- last + 1
    out[last + 1,] <- "# Type: 0 for standard; 1: Spline"; last <- last + 1
    out[last + 1,] <- "# Extra: control the number of knots for splines"; last <- last + 1
    out[last + 1,] <- "# Brkpts: number of changes in M by size"; last <- last + 1
    out[last + 1,] <- "# Mirror: Mirror M-at-size over to that for another partition (indexed by ig)"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying M-at-size"; last <- last + 1
    out[last + 1,] <- "# Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "# Mirror_RW: Should time-varying aspects be mirrored (Indexed by ig)"; last <- last + 1
    out[last + 1,] <- "## Relative?   Type   Extra  Brkpts  Mirror   Block  Blk_fn Env_L   EnvL_Vr      RW  RW_blk Sigma_RW Mirr_RW"; last <- last + 1
    input$natural_mortality_controls %>% arrange(sex, maturity) -> mctl
    for(i in 1:nrow(mctl)){
      mctl %>% dplyr::select(relative, type, extra, brkpts, mirror, block, block_fn, env_l, env_vr, rw, rw_blk, sigma_rw, mirror_rw) %>%
        .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
      last <- last + 1
    }
    if(!is.null(input$m_breaks)){
      out[last + 1,] <- "# MaxMbreaks"; last <- last + 1
      for(ig in 1:length(input$m_breaks)){
        if(!is.null(input$m_breaks[[ig]])){
          out[last + 1,] <- paste(paste(input$m_breaks[[ig]], collapse = " "), "# sex*maturity state", ig); last <- last + 1
        }
      }
    } else {
      out[last + 1,] <- "# No MaxMbreaks"; last <- last + 1
    }
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$natural_mortality_pars)){
      input$natural_mortality_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$natural_mortality_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # taus ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "# Natural mortality per season input type (1 = vector by season, 2 = matrix by season/year)"; last <- last + 1
    out[last + 1,] <- input$nat_m_input_type; last <- last + 1
    out[last + 1,] <- "# Proportion of the total natural mortality to be applied each season"; last <- last + 1
    n_tau <- ifelse(input$nat_m_input_type == 1, 1, nrow(input$tau))
    for(i in 1:n_tau){
      input$tau %>% dplyr::select(-year) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
      if(input$nat_m_input_type == 2){out[last + 1,] <- paste(out[last + 1,], "#", input$tau$year[i])}
      last <- last + 1
    }

    # selectivity / retention parameter controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## SELECTIVITY PARAMETERS CONTROLS                                                      ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## "; last <- last + 1
    out[last + 1,] <- "## Selectivity parameter controls"; last <- last + 1
    out[last + 1,] <- "## Selectivity (and retention) types"; last <- last + 1
    out[last + 1,] <- "##  <0: Mirror selectivity"; last <- last + 1
    out[last + 1,] <- "##   0: Nonparametric selectivity (one parameter per class)"; last <- last + 1
    out[last + 1,] <- "##   1: Nonparametric selectivity (one parameter per class, constant from last specified class)"; last <- last + 1
    out[last + 1,] <- "##   2: Logistic selectivity (inflection point and width (i.e. 1/slope))"; last <- last + 1
    out[last + 1,] <- "##   3: Logistic selectivity (50% and 95% selection)"; last <- last + 1
    out[last + 1,] <- "##   4: Double normal selectivity (3 parameters)"; last <- last + 1
    out[last + 1,] <- "##   5: Flat equal to zero (1 parameter; phase must be negative)"; last <- last + 1
    out[last + 1,] <- "##   6: Flat equal to one (1 parameter; phase must be negative)"; last <- last + 1
    out[last + 1,] <- "##   7: Flat-topped double normal selectivity (4 parameters)"; last <- last + 1
    out[last + 1,] <- "##   8: Declining logistic selectivity with initial values (50% and 95% selection plus extra)"; last <- last + 1
    out[last + 1,] <- "##   9: Cubic-spline (specified with knots and values at knots)"; last <- last + 1
    out[last + 1,] <- "##      Inputs: knots (in length units); values at knots (0-1) - at least one should have phase -1"; last <- last + 1
    out[last + 1,] <- "##  10: One parameter logistic selectivity (inflection point and slope)"; last <- last + 1
    out[last + 1,] <- "##  11: Pre-specified selectivity (matrix by year and class)"; last <- last + 1
    out[last + 1,] <- "##  12: Spline with 0 until one size-class and 1 after another"; last <- last + 1
    out[last + 1,] <- "##      Inputs: knots (in length units); values at knots (0-1) - at least one should have phase -1"; last <- last + 1
    out[last + 1,] <- "##  13: Stacked logistic"; last <- last + 1
    out[last + 1,] <- "##  14: Ascending normal (2 parameters: ascending width; size at mode)"; last <- last + 1
    out[last + 1,] <- "## Selectivity specifications --"; last <- last + 1
    out[last + 1,] <- "## Extra (type 1): number of selectivity parameters to estimated"; last <- last + 1
    if(!is.null(input$fishing_mortality_options)){
      out[last + 1,] <- paste("#", paste(input$fishing_mortality_options$fleet, collapse = " ")); last <- last + 1
    }
    so <- input$selectivity_options
    out[last + 1,] <- paste(paste(so$sex_specific_selectivity, collapse = " "), "# is selectivity sex-specific? (1=Yes; 0=No)"); last <- last + 1
    for(h in 1:nrow(so$selectivity_type)){ out[last + 1,] <- paste(paste(so$selectivity_type[h,], collapse = " "), "# sex", h, "selectivity type"); last <- last + 1 }
    out[last + 1,] <- paste(paste(so$selectivity_within_another_fleet, collapse = " "), "# selectivity within another gear"); last <- last + 1
    for(h in 1:nrow(so$selectivity_extra_pars)){ out[last + 1,] <- paste(paste(so$selectivity_extra_pars[h,], collapse = " "), "# sex", h, "extra parameters for each pattern"); last <- last + 1 }
    for(h in 1:nrow(so$max_selectivity_at_1)){ out[last + 1,] <- paste(paste(so$max_selectivity_at_1[h,], collapse = " "), "# sex", h, ": is maximum selectivity at size forced to equal 1 (1) or not (0)"); last <- last + 1 }
    for(h in 1:nrow(so$size_class_selectivity_1)){ out[last + 1,] <- paste(paste(so$size_class_selectivity_1[h,], collapse = " "), "# size-class at which selectivity is forced to equal 1 (ignored if the previous input is 1)"); last <- last + 1 }
    out[last + 1,] <- "## Retention specifications --"; last <- last + 1
    out[last + 1,] <- paste(paste(so$sex_specific_retention, collapse = " "), "# is retention sex-specific? (1=Yes; 0=No)"); last <- last + 1
    for(h in 1:nrow(so$retention_type)){ out[last + 1,] <- paste(paste(so$retention_type[h,], collapse = " "), "# sex", h, "retention type"); last <- last + 1 }
    for(h in 1:nrow(so$retention_flag)){ out[last + 1,] <- paste(paste(so$retention_flag[h,], collapse = " "), "# sex", h, "retention flag (0 = no, 1 = yes)"); last <- last + 1 }
    for(h in 1:nrow(so$retention_extra_pars)){ out[last + 1,] <- paste(paste(so$retention_extra_pars[h,], collapse = " "), "# sex", h, "extra parameters for each pattern"); last <- last + 1 }
    for(h in 1:nrow(so$estimate_max_retention)){ out[last + 1,] <- paste(paste(so$estimate_max_retention[h,], collapse = " "), "# sex", h, "- should maximum retention be estimated (1=Yes; 0=No)"); last <- last + 1 }
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## General parameter specificiations "; last <- last + 1
    out[last + 1,] <- "##  Initial: Initial value for the parameter (must lie between lower and upper)"; last <- last + 1
    out[last + 1,] <- "##  Lower & Upper: Range for the parameter"; last <- last + 1
    out[last + 1,] <- "##  Prior type:"; last <- last + 1
    out[last + 1,] <- "##   0: Uniform   - parameters are the range of the uniform prior"; last <- last + 1
    out[last + 1,] <- "##   1: Normal    - parameters are the mean and sd"; last <- last + 1
    out[last + 1,] <- "##   2: Lognormal - parameters are the mean and sd of the log"; last <- last + 1
    out[last + 1,] <- "##   3: Beta      - parameters are the two beta parameters [see dbeta]"; last <- last + 1
    out[last + 1,] <- "##   4: Gamma     - parameters are the two gamma parameters [see dgamma]"; last <- last + 1
    out[last + 1,] <- "##  Phase: Set equal to a negative number not to estimate"; last <- last + 1
    out[last + 1,] <- "##  Relative: 0: absolute; 1 relative "; last <- last + 1
    out[last + 1,] <- "##  Block: Block number for time-varying selectivity   "; last <- last + 1
    out[last + 1,] <- "##  Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "##  Env_L: Environmental link - options are 0:none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "##  EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "##  RW: 0: no random walk changes; 1: devs are exponentiated and multiplied; 2: devs are additive (sel params only)"; last <- last + 1
    out[last + 1,] <- "##  RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "##  Sigma_RW: Sigma used for the random walk"; last <- last + 1

    for(nm in names(input$selectivity_pars)){
      r <- write_main_extra(out, last, input$selectivity_pars[[nm]]$main, input$selectivity_pars[[nm]]$extra,
                             header = paste("# Inputs for", nm)); out <- r$out; last <- r$last
    }
    for(nm in names(input$retention_pars)){
      r <- write_main_extra(out, last, input$retention_pars[[nm]]$main, input$retention_pars[[nm]]$extra,
                             header = paste("# Inputs for", nm)); out <- r$out; last <- r$last
    }

    # pre-specified selectivity / retention, one row per year
    if(!is.null(input$selectivity_custom)){
      for(nm in names(input$selectivity_custom)){
        mat <- input$selectivity_custom[[nm]]
        out[last + 1,] <- paste("# Pre-specified values for", nm); last <- last + 1
        for(i in 1:nrow(mat)){
          mat %>% dplyr::select(-year) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
            paste(., "#", mat$year[i]) -> out[last + 1,]
          last <- last + 1
        }
      }
    }

    # catchability controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## CATCHABILITY PARAMETER CONTROLS                                                      ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Catchability (specifications)"; last <- last + 1
    out[last + 1,] <- "# Analytic: should q be estimated analytically (1) or not (0)"; last <- last + 1
    out[last + 1,] <- "# Lambda: the weight lambda"; last <- last + 1
    out[last + 1,] <- "# Emphasis: the weighting emphasis"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying q"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "## Analytic  Lambda Emphasis  Mirror   Block   Env_L EnvL_Vr      RW  RW_blk Sigma_RW"; last <- last + 1
    for(i in 1:nrow(input$catchability_options)){
      input$catchability_options %>% dplyr::select(-index_series) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#--Survey", input$catchability_options$index_series[i]) -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "# Catchability (parameters)"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$catchability_pars)){
      input$catchability_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$catchability_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # additional cv controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## ADDITIONAL CV PARAMETER CONTROLS                                                     ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Additiional CV controls (specifications)"; last <- last + 1
    out[last + 1,] <- "# Mirror: should additional variance be mirrored (value > 1) or not (0)?"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying additional variance"; last <- last + 1
    out[last + 1,] <- "# Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "##   Mirror   Block   Env_L EnvL_Vr     RW   RW_blk Sigma_RW"; last <- last + 1
    for(i in 1:nrow(input$additional_cv_options)){
      input$additional_cv_options %>% dplyr::select(-index_series) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "# Additional variance (parameters)"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$additional_cv_pars)){
      input$additional_cv_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$additional_cv_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # fishing mortality controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## CONTROLS ON F                                                                        ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Controls on F"; last <- last + 1
    out[last + 1,] <- "#--male init F's are arithmetic scale, female init F's are multiplicative offsets"; last <- last + 1
    out[last + 1,] <- "#  -Init Mean F-   -----Pen_SD-----     -Mean F Phase-   -Mean F Bounds- -Annual Male F-  -Mean Female F-"; last <- last + 1
    out[last + 1,] <- "#  male   female    (early)  (later)     males  females    lower  upper     lower upper      lower upper"; last <- last + 1
    for(i in 1:nrow(input$fishing_mortality_options)){
      input$fishing_mortality_options %>% dplyr::select(-fleet) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$fishing_mortality_options$fleet[i]) -> out[last + 1,]
      last <- last + 1
    }

    # size composition controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## SIZE COMPOSITIONS OPTIONS                                                            ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## One column for each data matrix in order of entry into dat file                      ##"; last <- last + 1
    out[last + 1,] <- "## LEGEND                                                                               ##"; last <- last + 1
    out[last + 1,] <- "##     Likelihood: 1 = Multinomial with estimated/fixed sample size                     ##"; last <- last + 1
    out[last + 1,] <- "##                 2 = Robust approximation to multinomial                              ##"; last <- last + 1
    out[last + 1,] <- "##                 3 = logistic normal (NIY)                                            ##"; last <- last + 1
    out[last + 1,] <- "##                 4 = multivariate-t (NIY)                                             ##"; last <- last + 1
    out[last + 1,] <- "##                 5 = Dirichlet-Multinomial                                            ##"; last <- last + 1
    out[last + 1,] <- "##                 6 = Dirichlet-Multinomial Alt (Thorson et al 206 rec'd)              ##"; last <- last + 1
    out[last + 1,] <- "##                 7 = Multinomial Alternative (exact fit has nll=0)                    ##"; last <- last + 1
    out[last + 1,] <- "## AUTO TAIL COMPRESSION                                                                ##"; last <- last + 1
    out[last + 1,] <- "##     pmin is the cumulative proportion used in tail compression                       ##"; last <- last + 1
    out[last + 1,] <- "## CALCULATION/EXTENSION OPTIONS                                                        ##"; last <- last + 1
    out[last + 1,] <- "##   1 - as fishery catch data, scale extended comps by sample sizes                    ##"; last <- last + 1
    out[last + 1,] <- "##   2 - as survey data                                                                 ##"; last <- last + 1
    out[last + 1,] <- "##  -1 - as fishery catch data, do not scale comps by sample sizes                      ##"; last <- last + 1
    out[last + 1,] <- "##  -2 - as surveyh data, do not scale comps by sample sizes                            ##"; last <- last + 1
    out[last + 1,] <- "## NOTE: when fitting 'extended' size comps                                             ##"; last <- last + 1
    out[last + 1,] <- "##   for fishery comps, 1 is appropriate for normalized input comps                     ##"; last <- last + 1
    out[last + 1,] <- "##                      3 ia appropriate for inputs comps scaled to catch abundance     ##"; last <- last + 1
    out[last + 1,] <- "##   otherwise the choice is irrelevant                                                 ##"; last <- last + 1
    out[last + 1,] <- "## ———————————————————————————————————————————————————————————————————————————————————— ##"; last <- last + 1
    sco <- input$size_composition_options
    out[last + 1,] <- paste("#", paste(sco$fleet, collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$sex == 1, " M  ", ifelse(sco$sex == 2, " F  ", "M+F ")), collapse = " ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$type == 1, "ret", ifelse(sco$type == 2, "dsc", "tot")), collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$shell == 1, " NS ", ifelse(sco$shell == 2, " OS ", "N+S ")), collapse = " ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$maturity == 1, "mat", ifelse(sco$maturity == 2, "imm", "I+M")), collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lik_type, collapse = " "), "# Type of likelihood"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$tail_compression, collapse = " "), "# Auto tail compression"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$pmin, collapse = " "), "# Auto tail compression (pmin)"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$aggregator_code, collapse = " "), "# Composition aggregator codes"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$prediction_type, collapse = " "), "# CALCULATION/EXTENSION options (see box above)"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lambda_sample_size, collapse = " "), "# Lambda for effective sample size"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lambda, collapse = " "), "# Lambda for overall likelihood"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$survey_q, collapse = " "), "# Survey to set Q for this comp"); last <- last + 1
    out[last + 1,] <- "#--the number of parameters listed here must match the MAXIMUM composition aggregator index"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$size_composition_pars)){
      input$size_composition_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$size_composition_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # tagging, catch, and penalty emphasis ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## EMPHASIS FACTORS                                                                     ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- paste(input$emphasis_tagging, "# Emphasis on tagging data"); last <- last + 1
    out[last + 1,] <- paste(paste(input$emphasis_catch, collapse = " "), "# Emphasis on Catch: (by catch dataframes)"); last <- last + 1
    out[last + 1,] <- "# Weights for penalties 1, 11, and 12"; last <- last + 1
    out[last + 1,] <- "#   Mean_M_fdevs | Mean_F_fdevs |  Ann_M_fdevs |  Ann_F_fdevs"; last <- last + 1
    for(i in 1:nrow(input$fishing_mortality_pen)){
      input$fishing_mortality_pen %>% dplyr::select(-fleet) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$fishing_mortality_pen$fleet[i]) -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "## Emphasis Factors (Priors/Penalties: 13 values) ##"; last <- last + 1
    pen_labels <- c("Penalty on log_fdev (male+combined; female) to ensure they sum to zero",
                    "Penalty on mean F by fleet to regularize the solution",
                    "Not used", "Not used", "Not used",
                    "Smoothness penalty on the recruitment devs",
                    "Penalty on the difference of the mean_sex_ratio from 0.5",
                    "Smoothness penalty on molting probability",
                    "Smoothness penalty on selectivity patterns with class-specific coefficients",
                    "Smoothness penalty on initial numbers at length",
                    "Penalty on annual F-devs for males by fleet",
                    "Penalty on annual F-devs for females by fleet",
                    "Penalty on deviation parameters")
    for(i in 1:13){
      out[last + 1,] <- paste(input$emphasis_factors$emphasis[i], "#--", pen_labels[i]); last <- last + 1
    }

    # eof ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "9999"; last <- last + 1

    # write
    writeLines(out[!is.na(out[,1]),], file)

  }
  if(version %in% c("2.20.44")){

    # ---- helper: write a "main pars" + "extra pars" parameter group -----------------------
    # Mirrors read_main_extra() in gmacs_read_ctl(): writes n_par 14-column "main" lines, then
    # (in parameter order) any 8-column "extra" lines associated with a block or environmental
    # link, with the same header comments GMACS itself writes to gmacs_in.ctl.
    write_main_extra <- function(out, last, main, extra, header = NULL){
      if(!is.null(header)){out[last + 1,] <- header; last <- last + 1}
      out[last + 1,] <- "# MAIN PARS:  Initial  Lower_bound  Upper_bound Prior_type     Prior_1      Prior_2  Phase  Block Blk_fn  Env_L Env_vr     RW RW_Blk RW_Sigma"; last <- last + 1
      for(i in 1:nrow(main)){
        main %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
          paste(., "#", main$par[i]) -> out[last + i,]
      }
      last <- last + nrow(main)
      if(!is.null(extra) && nrow(extra) > 0){
        out[last + 1,] <- "# EXTRA PARS: Initial  Lower_bound  Upper_bound Prior_type      Prior_1     Prior_2  Phase    Reltve"; last <- last + 1
        for(i in 1:nrow(extra)){
          extra %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
            paste(., "#", extra$par[i]) -> out[last + i,]
        }
        last <- last + nrow(extra)
      } else {
        out[last + 1,] <- "# NO EXTRA PARS: Initial  Lower_bound  Upper_bound Prior_type      Prior_1     Prior_2  Phase    Reltve"; last <- last + 1
      }
      list(out = out, last = last)
    }

    # header ----
    out[last + 1,] <- paste0("## GMACS Version ", ifelse(!is.null(input$version), input$version, version), "; Control File"); last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # block structure ----
    out[last + 1,] <- "# Block structure"; last <- last + 1
    out[last + 1,] <- "# Number of block groups"; last <- last + 1
    n_block_groups <- if(!is.null(input$block_structure)) length(unique(input$block_structure$block_group)) else 0
    out[last + 1,] <- n_block_groups; last <- last + 1
    out[last + 1,] <- "# Block structure (number of blocks per block group)"; last <- last + 1
    blocks_per_group <- NULL
    if(n_block_groups > 0){
      for(i in 1:n_block_groups){
        nb <- input$block_structure %>% filter(block_group == i) %>% nrow()
        blocks_per_group[i] <- nb
        out[last + 1,] <- paste(nb, "# block group", i); last <- last + 1
      }
      out[last + 1,] <- "# The blocks"; last <- last + 1
      for(i in 1:n_block_groups){
        out[last + 1,] <- paste("#Block", i, ": "); last <- last + 1
        input$block_structure %>% filter(block_group == i) -> bg
        for(j in 1:nrow(bg)){
          out[last + 1,] <- paste(bg$l_blk[j], bg$u_blk[j], paste0("# block_group_", i, "_block_", j)); last <- last + 1
        }
      }
    }

    # environmental setup ----
    out[last + 1,] <- "# Number of environmental treatments"; last <- last + 1
    n_env_treat <- ifelse(!is.null(input$n_env_treatments), input$n_env_treatments, 0)
    out[last + 1,] <- n_env_treat; last <- last + 1
    n_env_par <- input$env_link_nums
    if(n_env_treat > 0){
      out[last + 1,] <- "# Number of links for each treatment"; last <- last + 1
      for(i in 1:n_env_treat){ out[last + 1,] <- n_env_par[i]; last <- last + 1 }
      for(ii in 1:n_env_treat){
        out[last + 1,] <- paste("# Treatment #", ii); last <- last + 1
        out[last + 1,] <- "# Var power Zscore"; last <- last + 1
        input$env_specs %>% filter(treatment == ii) -> tt
        for(jj in 1:nrow(tt)){
          out[last + 1,] <- paste(tt$env_index[jj], tt$power[jj], tt$zscore_start[jj], tt$zscore_end[jj]); last <- last + 1
        }
      }
    }

    # general controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "##  OTHER  CONTROLS"; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- paste(input$first_yr_rec, "# First year of recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$last_yr_rec, "# Last year of recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$terminal_molt, "# Consider terminal molting (0 = off; 1 = on, post-molt; 2 = on, pre-molt). If on (>0), the calc_stock_recruitment_relationship() isn't called in the procedure"); last <- last + 1
    out[last + 1,] <- paste(input$rec_phase, "# Phase for recruitment estimation"); last <- last + 1
    out[last + 1,] <- paste(input$rec_sex_ratio_phase, "# Phase for recruitment sex-ratio estimation"); last <- last + 1
    out[last + 1,] <- paste(input$init_sex_ratio, "# Initial value for recruitment sex-ratio"); last <- last + 1
    out[last + 1,] <- paste(input$init_conditions_type, "# Initial conditions (0 = Unfished, 1 = Steady-state fished, 2 = Free parameters, 3 = Free parameters (revised)), 5 = zero population"); last <- last + 1
    out[last + 1,] <- paste(input$ref_size_class, "# Reference size-class for initial conditons = 3"); last <- last + 1
    out[last + 1,] <- paste(input$spr_lambda, "# Lambda (proportion of mature male biomass for SPR reference points)"); last <- last + 1
    out[last + 1,] <- paste(input$stock_recruit_relationship, "# Stock-Recruit-Relationship (0 = none, 1 = Beverton-Holt)"); last <- last + 1
    out[last + 1,] <- paste(input$use_yr_avg_sex_ratio, "# Use years specified to computed average sex ratio in the calculation of average recruitment for reference points (0 = off -i.e. Rec based on End year, 1 = on)"); last <- last + 1
    out[last + 1,] <- paste(input$years_to_compute_equilibria, "# Years to compute equilibria"); last <- last + 1
    out[last + 1,] <- paste(input$dev_phase, "# Phase for deviation parameters"); last <- last + 1
    out[last + 1,] <- paste(input$first_bias_correction, "# First year of bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$first_full_bias_correction, "# First full bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$last_full_bias_correction, "# Last full bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$last_bias_correction, "# Last year of bias-correction"); last <- last + 1
    out[last + 1,] <- paste(input$recruitment_size_distribution_option, "# recruitment size distribution option (0: standard way; 1: Tanner crab approach)"); last <- last + 1
    out[last + 1,] <- paste(input$copy_growth_males_to_females, "# Set to 1 to copy growth from males to females)"); last <- last + 1

    # thetas ----
    out[last + 1,] <- paste("# Expecting", nrow(input$thetas$main), "theta parameters"); last <- last + 1
    r <- write_main_extra(out, last, input$thetas$main, input$thetas$extra); out <- r$out; last <- r$last

    # allometry ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "## Allometry"; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "# weight-at-length input  method:"; last <- last + 1
    out[last + 1,] <- "## 1 = allometry  [w_l = a*l^b]"; last <- last + 1
    out[last + 1,] <- "## 2 = vector by sex"; last <- last + 1
    out[last + 1,] <- "## 3 = matrix by sex"; last <- last + 1
    out[last + 1,] <- paste(input$lw_type, " #--selected method"); last <- last + 1
    if(input$lw_type == 1){
      for(i in 1:nrow(input$allometry_pars)){
        out[last + 1,] <- paste(input$allometry_pars$alpha[i], input$allometry_pars$beta[i],
                                 "#--sex", input$allometry_pars$sex[i], "; maturity", input$allometry_pars$maturity[i]); last <- last + 1
      }
    }
    if(input$lw_type %in% c(2,3)){
      group_cols <- if(input$lw_type == 2) c("sex","maturity") else c("sex","maturity","year")
      input$allometry %>% arrange(across(all_of(rev(group_cols)))) %>%
        pivot_wider(names_from = size, values_from = wt) -> tmp
      for(i in 1:nrow(tmp)){
        tmp %>% dplyr::select(-all_of(group_cols)) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
        last <- last + 1
      }
    }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # maturity, legal ----
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "## Proportion mature by sex and size"; last <- last + 1
    input$maturity %>% arrange(sex, size) %>% pivot_wider(names_from = size, values_from = maturity) -> tmp
    for(i in 1:nrow(tmp)){ tmp %>% dplyr::select(-sex) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]; last <- last + 1 }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- "# Proportion legal by sex and size"; last <- last + 1
    input$legal %>% arrange(sex, size) %>% pivot_wider(names_from = size, values_from = legal) -> tmp
    for(i in 1:nrow(tmp)){ tmp %>% dplyr::select(-sex) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]; last <- last + 1 }
    out[last + 1,] <- "##  ------------------------------------------------------------------------------------ ##"; last <- last + 1
    out[last + 1,] <- " "; last <- last + 1

    # growth parameter controls ----
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## GROWTH PARAMETER CONTROLS                                                            ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Maximum number of size-classes to which recruitment must occur"; last <- last + 1
    out[last + 1,] <- paste(input$n_size_class_rec, collapse = " "); last <- last + 1
    out[last + 1,] <- "# Use functional maturity for terminally molting animals (0=no; 1=Yes)?"; last <- last + 1
    out[last + 1,] <- input$use_func_maturity; last <- last + 1

    out[last + 1,] <- "# Growth transition"; last <- last + 1
    out[last + 1,] <- "##Type_1: Options for the growth matrix"; last <- last + 1
    out[last + 1,] <- "#  1: Pre-specified growth transition matrix (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  2: Pre-specified size transition matrix (molt probability is ignored)"; last <- last + 1
    out[last + 1,] <- "#  3: Growth increment is gamma distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  4: Post-molt size is gamma distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  5: Von Bert.: kappa varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  6: Von Bert.: Linf varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  7: Von Bert.: kappa and Linf varies among individuals (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "#  8: Growth increment is normally distributed (requires molt probability)"; last <- last + 1
    out[last + 1,] <- "## Type_2: Options for the growth increment model matrix"; last <- last + 1
    out[last + 1,] <- "#  1: Linear"; last <- last + 1
    out[last + 1,] <- "##     1. intercept "; last <- last + 1
    out[last + 1,] <- "##     2. slope"; last <- last + 1
    out[last + 1,] <- "##     3. gamma distribution scale parameter (on ln-scale)"; last <- last + 1
    out[last + 1,] <- "#  2: Individual"; last <- last + 1
    out[last + 1,] <- "#  3: Individual (Same as 2)"; last <- last + 1
    out[last + 1,] <- "#  4: Power law for mean post-molt size (3 parameters)"; last <- last + 1
    out[last + 1,] <- "##     1. ln-scale intercept "; last <- last + 1
    out[last + 1,] <- "##     2. ln-scale slope"; last <- last + 1
    out[last + 1,] <- "##     3. gamma distribution scale parameter (on ln-scale)"; last <- last + 1
    out[last + 1,] <- "#  5: Alternative power law for mean post-molt size (5 parameters)"; last <- last + 1
    out[last + 1,] <- "##     1. reference (small) pre-molt size (constant: must have phase < 0)"; last <- last + 1
    out[last + 1,] <- "##     2. mean post-molt size corresponding to 1."; last <- last + 1
    out[last + 1,] <- "##     3. reference (large) pre-molt size (constant: must have phase < 0)"; last <- last + 1
    out[last + 1,] <- "##     4. mean post-molt size corresponding to 3."; last <- last + 1
    out[last + 1,] <- "##     5. gamma distribution scale parameter (on arithmetic scale)"; last <- last + 1
    out[last + 1,] <- "#  Block: Block number for time-varying growth   "; last <- last + 1
    out[last + 1,] <- "## Type_1 Type_2  Block"; last <- last + 1
    n_sex <- length(unique(input$growth_controls$sex[input$growth_controls$component == "growth_transition"]))
    input$growth_controls %>% filter(component == "growth_transition") %>% arrange(sex) -> gc
    for(i in 1:nrow(gc)){ out[last + 1,] <- paste(gc$type_1[i], gc$type_2[i], gc$block[i]); last <- last + 1 }

    out[last + 1,] <- "# Molt probability"; last <- last + 1
    out[last + 1,] <- "# Type: Options for the molt probability function"; last <- last + 1
    out[last + 1,] <- "#  0: Pre-specified"; last <- last + 1
    out[last + 1,] <- "#  1: Constant at 1"; last <- last + 1
    out[last + 1,] <- "#  2: Logistic"; last <- last + 1
    out[last + 1,] <- "#  3: Individual"; last <- last + 1
    out[last + 1,] <- "#  Block: Block number for time-varying growth   "; last <- last + 1
    out[last + 1,] <- "## Type Block"; last <- last + 1
    input$growth_controls %>% filter(component == "molt_probability") %>% arrange(sex) -> mc
    for(i in 1:nrow(mc)){ out[last + 1,] <- paste(mc$type_1[i], mc$block[i]); last <- last + 1 }

    if(any(input$growth_controls$component == "mature_probability")){
      out[last + 1,] <- "# Mature probability"; last <- last + 1
      out[last + 1,] <- "# Type: Options for the mature probability function"; last <- last + 1
      out[last + 1,] <- "#  0: Pre-specified"; last <- last + 1
      out[last + 1,] <- "#  1: Constant at 1"; last <- last + 1
      out[last + 1,] <- "#  2: Logistic"; last <- last + 1
      out[last + 1,] <- "#  3: Individual"; last <- last + 1
      out[last + 1,] <- "# Block: Block number for time-varying growth   "; last <- last + 1
      out[last + 1,] <- "## Type Block"; last <- last + 1
      input$growth_controls %>% filter(component == "mature_probability") %>% arrange(sex) -> matc
      for(i in 1:nrow(matc)){ out[last + 1,] <- paste(matc$type_1[i], matc$block[i]); last <- last + 1 }
    }

    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## General parameter specificiations "; last <- last + 1
    out[last + 1,] <- "##  Initial: Initial value for the parameter (must lie between lower and upper)"; last <- last + 1
    out[last + 1,] <- "##  Lower & Upper: Range for the parameter"; last <- last + 1
    out[last + 1,] <- "##  Prior type:"; last <- last + 1
    out[last + 1,] <- "##   0: Uniform   - parameters are the range of the uniform prior"; last <- last + 1
    out[last + 1,] <- "##   1: Normal    - parameters are the mean and sd"; last <- last + 1
    out[last + 1,] <- "##   2: Lognormal - parameters are the mean and sd of the log"; last <- last + 1
    out[last + 1,] <- "##   3: Beta      - parameters are the two beta parameters [see dbeta]"; last <- last + 1
    out[last + 1,] <- "##   4: Gamma     - parameters are the two gamma parameters [see dgamma]"; last <- last + 1
    out[last + 1,] <- "##  Phase: Set equal to a negative number not to estimate"; last <- last + 1
    out[last + 1,] <- "##  Relative: 0: absolute; 1 relative "; last <- last + 1
    out[last + 1,] <- "##  Block: Block number for time-varying selectivity   "; last <- last + 1
    out[last + 1,] <- "##  Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "##  Env_L: Environmental link - options are 0:none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "##  EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "##  RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "##  RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "##  Sigma_RW: Sigma used for the random walk"; last <- last + 1
    for(nm in names(input$growth_pars)){
      out[last + 1,] <- paste("### Parameter inputs for", nm); last <- last + 1
      r <- write_main_extra(out, last, input$growth_pars[[nm]]$main, input$growth_pars[[nm]]$extra); out <- r$out; last <- r$last
    }

    # custom (pre-specified) growth-transition / molt / mature probability matrices ----
    # growth-transition matrices are nclass x nclass; molt/mature probability matrices are
    # one row per model year x nclass -- see gmacs_read_ctl() for how these are inferred.
    if(!is.null(input$growth_custom_matrices)){
      for(nm in names(input$growth_custom_matrices)){
        mat <- input$growth_custom_matrices[[nm]]
        out[last + 1,] <- paste("# Custom matrix:", nm); last <- last + 1
        id_col <- intersect(c("premolt_size", "year"), names(mat))
        mat %>% dplyr::select(-all_of(id_col)) -> mat_vals
        for(i in 1:nrow(mat_vals)){
          mat_vals %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
          last <- last + 1
        }
      }
    }

    # natural mortality controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## NATURAL MORTALITY PARAMETER CONTROLS                                                 ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Relative: 0 - absolute values; 1+ - based on another M-at-size vector (indexed by ig)"; last <- last + 1
    out[last + 1,] <- "# Type: 0 for standard; 1: Spline"; last <- last + 1
    out[last + 1,] <- "# Extra: control the number of knots for splines"; last <- last + 1
    out[last + 1,] <- "# Brkpts: number of changes in M by size"; last <- last + 1
    out[last + 1,] <- "# Mirror: Mirror M-at-size over to that for another partition (indexed by ig)"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying M-at-size"; last <- last + 1
    out[last + 1,] <- "# Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "# Mirror_RW: Should time-varying aspects be mirrored (Indexed by ig)"; last <- last + 1
    out[last + 1,] <- "## Relative?   Type   Extra  Brkpts  Mirror   Block  Blk_fn Env_L   EnvL_Vr      RW  RW_blk Sigma_RW Mirr_RW"; last <- last + 1
    input$natural_mortality_controls %>% arrange(sex, maturity) -> mctl
    for(i in 1:nrow(mctl)){
      mctl %>% dplyr::select(relative, type, extra, brkpts, mirror, block, block_fn, env_l, env_vr, rw, rw_blk, sigma_rw, mirror_rw) %>%
        .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
      last <- last + 1
    }
    if(!is.null(input$m_breaks)){
      out[last + 1,] <- "# MaxMbreaks"; last <- last + 1
      for(ig in 1:length(input$m_breaks)){
        if(!is.null(input$m_breaks[[ig]])){
          out[last + 1,] <- paste(paste(input$m_breaks[[ig]], collapse = " "), "# sex*maturity state", ig); last <- last + 1
        }
      }
    } else {
      out[last + 1,] <- "# No MaxMbreaks"; last <- last + 1
    }
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$natural_mortality_pars)){
      input$natural_mortality_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$natural_mortality_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # selectivity / retention parameter controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## SELECTIVITY PARAMETERS CONTROLS                                                      ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## "; last <- last + 1
    out[last + 1,] <- "## Selectivity parameter controls"; last <- last + 1
    out[last + 1,] <- "## Selectivity (and retention) types"; last <- last + 1
    out[last + 1,] <- "##  <0: Mirror selectivity"; last <- last + 1
    out[last + 1,] <- "##   0: Nonparametric selectivity (one parameter per class)"; last <- last + 1
    out[last + 1,] <- "##   1: Nonparametric selectivity (one parameter per class, constant from last specified class)"; last <- last + 1
    out[last + 1,] <- "##   2: Logistic selectivity (inflection point and width (i.e. 1/slope))"; last <- last + 1
    out[last + 1,] <- "##   3: Logistic selectivity (50% and 95% selection)"; last <- last + 1
    out[last + 1,] <- "##   4: Double normal selectivity (3 parameters)"; last <- last + 1
    out[last + 1,] <- "##   5: Flat equal to zero (1 parameter; phase must be negative)"; last <- last + 1
    out[last + 1,] <- "##   6: Flat equal to one (1 parameter; phase must be negative)"; last <- last + 1
    out[last + 1,] <- "##   7: Flat-topped double normal selectivity (4 parameters)"; last <- last + 1
    out[last + 1,] <- "##   8: Declining logistic selectivity with initial values (50% and 95% selection plus extra)"; last <- last + 1
    out[last + 1,] <- "##   9: Cubic-spline (specified with knots and values at knots)"; last <- last + 1
    out[last + 1,] <- "##      Inputs: knots (in length units); values at knots (0-1) - at least one should have phase -1"; last <- last + 1
    out[last + 1,] <- "##  10: One parameter logistic selectivity (inflection point and slope)"; last <- last + 1
    out[last + 1,] <- "##  11: Pre-specified selectivity (matrix by year and class)"; last <- last + 1
    out[last + 1,] <- "##  12: Spline with 0 until one size-class and 1 after another"; last <- last + 1
    out[last + 1,] <- "##      Inputs: knots (in length units); values at knots (0-1) - at least one should have phase -1"; last <- last + 1
    out[last + 1,] <- "##  13: Stacked logistic"; last <- last + 1
    out[last + 1,] <- "##  14: Ascending normal (2 parameters: ascending width; size at mode)"; last <- last + 1
    out[last + 1,] <- "## Selectivity specifications --"; last <- last + 1
    out[last + 1,] <- "## Extra (type 1): number of selectivity parameters to estimated"; last <- last + 1
    if(!is.null(input$fishing_mortality_options)){
      out[last + 1,] <- paste("#", paste(input$fishing_mortality_options$fleet, collapse = " ")); last <- last + 1
    }
    so <- input$selectivity_options
    out[last + 1,] <- paste(paste(so$sex_specific_selectivity, collapse = " "), "# is selectivity sex-specific? (1=Yes; 0=No)"); last <- last + 1
    for(h in 1:nrow(so$selectivity_type)){ out[last + 1,] <- paste(paste(so$selectivity_type[h,], collapse = " "), "# sex", h, "selectivity type"); last <- last + 1 }
    out[last + 1,] <- paste(paste(so$selectivity_within_another_fleet, collapse = " "), "# selectivity within another gear"); last <- last + 1
    for(h in 1:nrow(so$selectivity_extra_pars)){ out[last + 1,] <- paste(paste(so$selectivity_extra_pars[h,], collapse = " "), "# sex", h, "extra parameters for each pattern"); last <- last + 1 }
    for(h in 1:nrow(so$max_selectivity_at_1)){ out[last + 1,] <- paste(paste(so$max_selectivity_at_1[h,], collapse = " "), "# sex", h, ": is maximum selectivity at size forced to equal 1 (1) or not (0)"); last <- last + 1 }
    for(h in 1:nrow(so$size_class_selectivity_1)){ out[last + 1,] <- paste(paste(so$size_class_selectivity_1[h,], collapse = " "), "# size-class at which selectivity is forced to equal 1 (ignored if the previous input is 1)"); last <- last + 1 }
    out[last + 1,] <- "## Retention specifications --"; last <- last + 1
    out[last + 1,] <- paste(paste(so$sex_specific_retention, collapse = " "), "# is retention sex-specific? (1=Yes; 0=No)"); last <- last + 1
    for(h in 1:nrow(so$retention_type)){ out[last + 1,] <- paste(paste(so$retention_type[h,], collapse = " "), "# sex", h, "retention type"); last <- last + 1 }
    for(h in 1:nrow(so$retention_flag)){ out[last + 1,] <- paste(paste(so$retention_flag[h,], collapse = " "), "# sex", h, "retention flag (0 = no, 1 = yes)"); last <- last + 1 }
    for(h in 1:nrow(so$retention_extra_pars)){ out[last + 1,] <- paste(paste(so$retention_extra_pars[h,], collapse = " "), "# sex", h, "extra parameters for each pattern"); last <- last + 1 }
    for(h in 1:nrow(so$estimate_max_retention)){ out[last + 1,] <- paste(paste(so$estimate_max_retention[h,], collapse = " "), "# sex", h, "- should maximum retention be estimated (1=Yes; 0=No)"); last <- last + 1 }
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## General parameter specificiations "; last <- last + 1
    out[last + 1,] <- "##  Initial: Initial value for the parameter (must lie between lower and upper)"; last <- last + 1
    out[last + 1,] <- "##  Lower & Upper: Range for the parameter"; last <- last + 1
    out[last + 1,] <- "##  Prior type:"; last <- last + 1
    out[last + 1,] <- "##   0: Uniform   - parameters are the range of the uniform prior"; last <- last + 1
    out[last + 1,] <- "##   1: Normal    - parameters are the mean and sd"; last <- last + 1
    out[last + 1,] <- "##   2: Lognormal - parameters are the mean and sd of the log"; last <- last + 1
    out[last + 1,] <- "##   3: Beta      - parameters are the two beta parameters [see dbeta]"; last <- last + 1
    out[last + 1,] <- "##   4: Gamma     - parameters are the two gamma parameters [see dgamma]"; last <- last + 1
    out[last + 1,] <- "##  Phase: Set equal to a negative number not to estimate"; last <- last + 1
    out[last + 1,] <- "##  Relative: 0: absolute; 1 relative "; last <- last + 1
    out[last + 1,] <- "##  Block: Block number for time-varying selectivity   "; last <- last + 1
    out[last + 1,] <- "##  Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "##  Env_L: Environmental link - options are 0:none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "##  EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "##  RW: 0: no random walk changes; 1: devs are exponentiated and multiplied; 2: devs are additive (sel params only)"; last <- last + 1
    out[last + 1,] <- "##  RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "##  Sigma_RW: Sigma used for the random walk"; last <- last + 1

    for(nm in names(input$selectivity_pars)){
      r <- write_main_extra(out, last, input$selectivity_pars[[nm]]$main, input$selectivity_pars[[nm]]$extra,
                             header = paste("# Inputs for", nm)); out <- r$out; last <- r$last
    }
    for(nm in names(input$retention_pars)){
      r <- write_main_extra(out, last, input$retention_pars[[nm]]$main, input$retention_pars[[nm]]$extra,
                             header = paste("# Inputs for", nm)); out <- r$out; last <- r$last
    }

    # catchability controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## CATCHABILITY PARAMETER CONTROLS                                                      ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Catchability (specifications)"; last <- last + 1
    out[last + 1,] <- "# Analytic: should q be estimated analytically (1) or not (0)"; last <- last + 1
    out[last + 1,] <- "# Lambda: the weight lambda"; last <- last + 1
    out[last + 1,] <- "# Emphasis: the weighting emphasis"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying q"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "## Analytic  Lambda Emphasis  Mirror   Block   Env_L EnvL_Vr      RW  RW_blk Sigma_RW"; last <- last + 1
    for(i in 1:nrow(input$catchability_options)){
      input$catchability_options %>% dplyr::select(-index_series) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#--Survey", input$catchability_options$index_series[i]) -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "# Catchability (parameters)"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$catchability_pars)){
      input$catchability_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$catchability_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # additional cv controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## ADDITIONAL CV PARAMETER CONTROLS                                                     ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Additiional CV controls (specifications)"; last <- last + 1
    out[last + 1,] <- "# Mirror: should additional variance be mirrored (value > 1) or not (0)?"; last <- last + 1
    out[last + 1,] <- "# Block: Block number for time-varying additional variance"; last <- last + 1
    out[last + 1,] <- "# Block_fn: 0:absolute values; 1:exponential"; last <- last + 1
    out[last + 1,] <- "# Env_L: Environmental link - options are 0: none; 1:additive; 2:multiplicative; 3:exponential"; last <- last + 1
    out[last + 1,] <- "# EnvL_var: Environmental variable"; last <- last + 1
    out[last + 1,] <- "# RW: 0 for no random walk changes; 1 otherwise"; last <- last + 1
    out[last + 1,] <- "# RW_blk: Block number for random walks"; last <- last + 1
    out[last + 1,] <- "# Sigma_RW: Sigma for the random walk parameters"; last <- last + 1
    out[last + 1,] <- "##   Mirror   Block   Env_L EnvL_Vr     RW   RW_blk Sigma_RW"; last <- last + 1
    for(i in 1:nrow(input$additional_cv_options)){
      input$additional_cv_options %>% dplyr::select(-index_series) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "# Additional variance (parameters)"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$additional_cv_pars)){
      input$additional_cv_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$additional_cv_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # fishing mortality controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## CONTROLS ON F                                                                        ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "# Controls on F"; last <- last + 1
    out[last + 1,] <- "#--male init F's are arithmetic scale, female init F's are multiplicative offsets"; last <- last + 1
    out[last + 1,] <- "#  -Init Mean F-   -----Pen_SD-----     -Mean F Phase-   -Mean F Bounds- -Annual Male F-  -Mean Female F-"; last <- last + 1
    out[last + 1,] <- "#  male   female    (early)  (later)     males  females    lower  upper     lower upper      lower upper"; last <- last + 1
    for(i in 1:nrow(input$fishing_mortality_options)){
      input$fishing_mortality_options %>% dplyr::select(-fleet) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$fishing_mortality_options$fleet[i]) -> out[last + 1,]
      last <- last + 1
    }

    # size composition controls ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## SIZE COMPOSITIONS OPTIONS                                                            ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## One column for each data matrix in order of entry into dat file                      ##"; last <- last + 1
    out[last + 1,] <- "## LEGEND                                                                               ##"; last <- last + 1
    out[last + 1,] <- "##     Likelihood: 1 = Multinomial with estimated/fixed sample size                     ##"; last <- last + 1
    out[last + 1,] <- "##                 2 = Robust approximation to multinomial                              ##"; last <- last + 1
    out[last + 1,] <- "##                 3 = logistic normal (NIY)                                            ##"; last <- last + 1
    out[last + 1,] <- "##                 4 = multivariate-t (NIY)                                             ##"; last <- last + 1
    out[last + 1,] <- "##                 5 = Dirichlet-Multinomial                                            ##"; last <- last + 1
    out[last + 1,] <- "##                 6 = Dirichlet-Multinomial Alt (Thorson et al 206 rec'd)              ##"; last <- last + 1
    out[last + 1,] <- "##                 7 = Multinomial Alternative (exact fit has nll=0)                    ##"; last <- last + 1
    out[last + 1,] <- "## AUTO TAIL COMPRESSION                                                                ##"; last <- last + 1
    out[last + 1,] <- "##     pmin is the cumulative proportion used in tail compression                       ##"; last <- last + 1
    out[last + 1,] <- "## CALCULATION/EXTENSION OPTIONS                                                        ##"; last <- last + 1
    out[last + 1,] <- "##   1 - as fishery catch data, scale extended comps by sample sizes                    ##"; last <- last + 1
    out[last + 1,] <- "##   2 - as survey data                                                                 ##"; last <- last + 1
    out[last + 1,] <- "##  -1 - as fishery catch data, do not scale comps by sample sizes                      ##"; last <- last + 1
    out[last + 1,] <- "##  -2 - as surveyh data, do not scale comps by sample sizes                            ##"; last <- last + 1
    out[last + 1,] <- "## NOTE: when fitting 'extended' size comps                                             ##"; last <- last + 1
    out[last + 1,] <- "##   for fishery comps, 1 is appropriate for normalized input comps                     ##"; last <- last + 1
    out[last + 1,] <- "##                      3 ia appropriate for inputs comps scaled to catch abundance     ##"; last <- last + 1
    out[last + 1,] <- "##   otherwise the choice is irrelevant                                                 ##"; last <- last + 1
    out[last + 1,] <- "## ———————————————————————————————————————————————————————————————————————————————————— ##"; last <- last + 1
    sco <- input$size_composition_options
    out[last + 1,] <- paste("#", paste(sco$fleet, collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$sex == 1, " M  ", ifelse(sco$sex == 2, " F  ", "M+F ")), collapse = " ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$type == 1, "ret", ifelse(sco$type == 2, "dsc", "tot")), collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$shell == 1, " NS ", ifelse(sco$shell == 2, " OS ", "N+S ")), collapse = " ")); last <- last + 1
    out[last + 1,] <- paste("#", paste(ifelse(sco$maturity == 1, "mat", ifelse(sco$maturity == 2, "imm", "I+M")), collapse = "  ")); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lik_type, collapse = " "), "# Type of likelihood"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$tail_compression, collapse = " "), "# Auto tail compression"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$pmin, collapse = " "), "# Auto tail compression (pmin)"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$aggregator_code, collapse = " "), "# Composition aggregator codes"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$prediction_type, collapse = " "), "# CALCULATION/EXTENSION options (see box above)"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lambda_sample_size, collapse = " "), "# Lambda for effective sample size"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$lambda, collapse = " "), "# Lambda for overall likelihood"); last <- last + 1
    out[last + 1,] <- paste(paste(sco$survey_q, collapse = " "), "# Survey to set Q for this comp"); last <- last + 1
    out[last + 1,] <- "#--the number of parameters listed here must match the MAXIMUM composition aggregator index"; last <- last + 1
    out[last + 1,] <- "#      Initial    Lower_bound    Upper_bound  Prior_type        Prior_1        Prior_2  Phase "; last <- last + 1
    for(i in 1:nrow(input$size_composition_pars)){
      input$size_composition_pars %>% dplyr::select(-par) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$size_composition_pars$par[i]) -> out[last + 1,]
      last <- last + 1
    }

    # tagging, catch, and penalty emphasis ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- "## EMPHASIS FACTORS                                                                     ##"; last <- last + 1
    out[last + 1,] <- "## ==================================================================================== ##"; last <- last + 1
    out[last + 1,] <- paste(input$emphasis_tagging, "# Emphasis on tagging data"); last <- last + 1
    out[last + 1,] <- paste(paste(input$emphasis_catch, collapse = " "), "# Emphasis on Catch: (by catch dataframes)"); last <- last + 1
    out[last + 1,] <- "# Weights for penalties 1, 11, and 12"; last <- last + 1
    out[last + 1,] <- "#   Mean_M_fdevs | Mean_F_fdevs |  Ann_M_fdevs |  Ann_F_fdevs"; last <- last + 1
    for(i in 1:nrow(input$fishing_mortality_pen)){
      input$fishing_mortality_pen %>% dplyr::select(-fleet) %>% .[i,] %>% t %>% .[,1] %>% str_c(., collapse = " ") %>%
        paste(., "#", input$fishing_mortality_pen$fleet[i]) -> out[last + 1,]
      last <- last + 1
    }
    out[last + 1,] <- "## Emphasis Factors (Priors/Penalties: 13 values) ##"; last <- last + 1
    pen_labels <- c("Penalty on log_fdev (male+combined; female) to ensure they sum to zero",
                    "Penalty on mean F by fleet to regularize the solution",
                    "Not used", "Not used", "Not used",
                    "Smoothness penalty on the recruitment devs",
                    "Penalty on the difference of the mean_sex_ratio from 0.5",
                    "Smoothness penalty on molting probability",
                    "Smoothness penalty on selectivity patterns with class-specific coefficients",
                    "Smoothness penalty on initial numbers at length",
                    "Penalty on annual F-devs for males by fleet",
                    "Penalty on annual F-devs for females by fleet",
                    "Penalty on deviation parameters")
    for(i in 1:13){
      out[last + 1,] <- paste(input$emphasis_factors$emphasis[i], "#--", pen_labels[i]); last <- last + 1
    }

    # eof ----
    out[last + 1,] <- " "; last <- last + 1
    out[last + 1,] <- "9999"; last <- last + 1

    # write
    writeLines(out[!is.na(out[,1]),], file)

  }

}
