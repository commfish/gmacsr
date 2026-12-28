#' Run Jitter Analysis
#'
#' Run GMACS jitter analysis, then save and plot results.
#' @param gmacs.dat File path to gmacs.dat file.
#' @param jitter_type Method used for jittering: 1) asymmetric normal within bounds, 2) uniform with shrunken interval around initial value, 3) normal with logistic transformation
#' @param jitter_use_pin Use .PIN file for jittered starting values.
#' @param sd Jitter standard deviation.
#' @param iter Number of jittering runs.
#' @param save_csv  T/F save csv file output. Default = T.
#' @param csv_dir  Null. Directory in which to save output. If NULL, a directory called 'output' will be created in the same directory as gmacs.dat.
#' @param save_plot  T/F save plot. Default = T.
#' @param plot_dir  Null. Directory in which to save plot. If NULL, a directory called 'plots' will be created in the same directory as gmacs.dat.
#' @param plot_only  T/F only plot results (analysis already run). Default = F.
#' @param batch T/F Run jitter iterations in batch file, skip reading and saving results. Default = F.
#' @param model_name NULL. Character string to save as object in output, later to be used for plot legends. Example: "23.1b".
#' @param version NULL. Character string denoting GMACS version. Default: "2.20.16".

#'
#' @return A subdirectory called 'jitter' will be created in the same directory as the gmacs.dat file. Within './jitter' a subdirectory corresponding to each run will be created. The output and plot will be saved in the provided directories or output as a list if save_csv and save_plot = F.
#' @examples gmacs_do_jitter(gmacs.dat = "./AIGKC/models/2024/may/EAG/23.1b/gmacs.dat", sd = 0.3, iter = 100)
#'
#' @export
#'
gmacs_do_jitter <- function(gmacs.dat, jitter_type = 1, jitter_use_pin = 0, sd, iter, model_name = NULL, version = NULL) {

  if(is.null(version)) {version <- "3.00.01"}

  options(warn = -1)
  # get parent directory
  dir <- dirname(gmacs.dat)
  # save working dir
  wd <- getwd()
  setwd(dir) # change wd


  # check for other needed inputs
  if(!file.exists("gmacs.exe")){setwd(wd); stop("Cannot find gmacs.exe!!")}
  dat <- gmacs_read_files_dat("./gmacs.dat", version = version)

  if(!file.exists(file.path(dat[grep("\\.dat", dat)]))) {setwd(wd); stop(paste("Cannot find", file.path(dat[grep("\\.dat", dat)]), "!!"))}
  if(!file.exists(file.path(dat[grep("\\.ctl", dat)]))) {setwd(wd); stop(paste("Cannot find", file.path(dat[grep("\\.ctl", dat)]), "!!"))}
  if(!file.exists(file.path(dat[grep("\\.prj", dat)]))) {setwd(wd); stop(paste("Cannot find", file.path(dat[grep("\\.prj", dat)]), "!!"))}

  # turn on reference points
  dat$calc_ref_points <- 1
  # set up jitter
  dat$jitter <- jitter_type
  if("jitter_use_pin" %in% names(dat)) {dat$jitter_use_pin <- jitter_use_pin}
  dat$jitter_sd <- sd
  # turn verbose off
  dat$verbose <- 0

  if(dat$jitter_use_pin == 1) {
    if(!file.exists("gmacs.pin")) {setwd(wd); stop("Cannot find gmacs.pin!!")}
  }

  # do jitter ----

  # jitter name
  jit <- paste0("./jitter_", sd)
  # create subdirectory for jitter run files
  dir.create(jit)
  # rewrite gmacs.dat
  gmacs_write_files_dat(input = dat, file = file.path(jit, "gmacs.dat"))
  # put files in - this likely will not work with relative paths
  files_to_copy <- c(dat$dat_file, dat$ctl_file, dat$prj_file, "gmacs.exe")
  # make sure pin file is being used as expected
  if(dat$jitter_use_pin == 1){
    files_to_copy <- c(files_to_copy, "gmacs.pin")
  }
  file.copy(files_to_copy, to = jit)
  # set working
  setwd(jit)
  # names of necessary gmacs files
  gfiles <- list.files()

  batch <- c(
    "@echo off",
    "echo Starting GMACS jitter batch runs"
  )

  for (i in 1:iter) {
    rundir <- paste0("run_", i)
    dir.create(rundir)
    file.copy(from = gfiles, to = rundir)

    batch <- c(
      batch,
      sprintf('echo Running %s', rundir),
      sprintf('cd "%s"', rundir),
      "gmacs.exe",
      "cd .."
    )
  }
  # print note at finish
  batch <- c(batch, "echo All jitter runs complete")
  # write batch file
  writeLines(batch, "gmacs_run_jitter.bat")
  # run batch file
  shell('start "" "gmacs_run_jitter.bat"', wait = FALSE)

  # return to directory
  setwd(wd)
  return("Running...")


}
