library(tidyverse)

  sitecode <- 'US-Uaf'
  site <- 'US-Uaf'
  
  load( paste(localdir,'/US-Uaf/US-Uaf_aligned_conc_flux_9min.RData', sep=""))
  source(file.path(DirRepo, "functions", "fix.pressure.units.R"))
  min9Diff.list <- fix.pressure.units(min9Diff.list, "US-Uaf")  # P_kPa in kPa for the Obukhov length
  
  dirTmp <- paste(localdir,sitecode,sep="/")

  drive_url <- googledrive::as_id("https://drive.google.com/drive/folders/1Q99CT77DnqMl2mrUtuikcY47BFpckKw3")
  
  data_folder <- googledrive::drive_ls(path = drive_url)
  
  setwd(DirRepo)
source(file.path(paste(DirRepo, "/workflows/flow.calc.flag.mbr.batch.R", sep="")))
  setwd(DirRepo)
  source(file.path(paste(DirRepo, "/workflows/flow.calc.flag.aero.batch.R", sep="")))
  setwd(DirRepo)
  # WP fluxes (Eq. 7) are written by flow.calc.flag.aero.batch.R (DoWP = 1); the old windprof batch is in deprecated/
  
  
message('Next run the flow.validation.dataframe.batch.R')
