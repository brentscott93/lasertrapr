read_impetux <- function(input_data, project, conditions, date, find_cal = TRUE){
  withProgress(message = 'Initializing Data', value = 0, {
    ## browser()

    files <- list.files(input_data, pattern = "data.txt", recursive = TRUE)

    for(r in seq_along(files)){
      shiny::incProgress(1/nrow(files))

      file1 <- files[[r]]
      filepath <- file.path(input_data, file1)

      if(r < 10){
        obs <- paste0("obs-0", r)
      } else {
        obs <- paste0("obs-", r)
      }

      dir.create(file.path(date$path, obs))
      ## lumicks <- rhdf5::h5read(input_data$datapath[[r]], name = "Force HF")
      ## lumicks <- rhdf5::h5read("~/Downloads/20240305-131442 Marker 1.h5", name = "Force HF")
      dat <- fread(filepath)

      if(ncol(dat) == 7){
      new_hz <- 25000
      n_traps <- 1
      } else if(ncol(dat) == 14){
      new_hz <- 12500
      n_traps <- 2
      } else {
        stop("only 1 or 2 traps supported for impetux data")
      }

      col_names <- c("frame_number", "time_s", "force_x_pn", "force_y_pn", "position_x_microns", "position_y_microns", "power_milliwatts")
      col_names_expanded <- unlist(purrr::imap(seq_len(n_traps), ~paste0(col_names, "_", .x)))
      colnames(dat) <- col_names_expanded

      if(find_cal){
      #find calibration file
      f_num <- stringr::str_extract(file1, "(?<=f)\\d+")
      d_num <- stringr::str_extract(file1, "(?<=_d)\\d+")
      mogul_num <- stringr::str_extract(file1, "(?<=_m)\\d+")
      record_num <- stringr::str_extract(file1, "(?<=_)\\d+(?=/)")

      cal_file_name1 <- paste0("f",f_num, "_d", d_num, "_cal_b1.lvm")
      cal_file_name2 <- paste0("f", f_num, "_d", d_num, "_cal_b2.lvm")

      cal_file_name1_path <- list.files(path = input_data, pattern = cal_file_name1, recursive = TRUE, full.names = TRUE)
      cal_file_name2_path <- list.files(path = input_data, pattern = cal_file_name2, recursive = TRUE, full.names = TRUE)

      cal1 <- fread(cal_file_name1_path)
      cal2 <- fread(cal_file_name2_path)

        # sencocell raw data is in pN
        # we want to go the nanometers
        # sensocell power spectrum calibrations gives pN/micron
        # divide by 1000 to get pN/nm
        # then 1 / (pN/nm) to get nanameters per pN
      nm_per_pn1 <- 1/(cal1$V8[5]/1000)
      nm_per_pn2 <- 1/(cal2$V8[5]/1000)
        ## print(cal_file_name1)
        ## print(cal_file_name2)

        #save the cal values in a header.csv file
        #actually - dont write header.csv, this might make the app logic hard later
        #having impetux be its own condition will make it easier
        # this gives impetux data header == TRUE attribute
      ## calibrations numbers are in column 8
      cal_data <- na.omit(data.table(cal_bead_1 = cal1$V8,
                                cal_bead_2 = cal2$V8))

      data.table::fwrite(cal_data, file.path(date$path, obs, "sensocell-calibrations.csv"), sep = ",")
      }

      # raw_data column will be in pN for sensocell
      if(n_traps == 1){
      t <- data.table(project = project$name,
                      conditions = conditions$name,
                      date = date$name,
                      obs = "",
                      raw_bead = dat$force_x_pn_1)


      o <- data.frame(project = project$name,
                      conditions = conditions$name,
                      date = date$name,
                      obs = "",
                      flowcell = f_num,
                      actin_dumbbell = d_num,
                      mogul = mogul_num,
                      record_num = record_num,
                      hz = new_hz,
                      processor = NA,
                      include = NA,
                      mv2nm = 1,
                      nm2pn = 1,
                      pn2nm1 = nm_per_pn1,
                      analyzer = NA,
                      report = 'not run',
                      review = NA,
                      channels = n_traps,
                      lab = "impetux",
                      original_filename = file1)


      } else if(n_traps == 2){
      t <- data.table(project = project$name,
                      conditions = conditions$name,
                      date = date$name,
                      obs = "",
                      raw_bead_1 = dat$force_x_pn_1,
                      raw_bead_2 = dat$force_x_pn_2)


      o <- data.frame(project = project$name,
                      conditions = conditions$name,
                      date = date$name,
                      obs = "",
                      flowcell = f_num,
                      actin_dumbbell = d_num,
                      mogul = mogul_num,
                      record_num = record_num,
                      hz = new_hz,
                      processor = NA,
                      include = NA,
                      mv2nm = 1,
                      nm2pn = 1/nm_per_pn1,
                      mv2nm2 = 1,
                      nm2pn2 = 1/nm_per_pn2,
                      pn2nm1 = nm_per_pn1,
                      pn2nm2 = nm_per_pn2,
                      analyzer = NA,
                      report = 'not run',
                      review = NA,
                      channels = n_traps,
                      lab = "impetux",
                      original_filename = file1)

      } else {
        stop("only 1 or 2 traps supported for impetux data")
      }


      t$obs <- obs
      data.table::fwrite(t, file = file.path(date$path, obs, "trap-data.csv"), sep = ",")

      o$obs <- obs
      data.table::fwrite(o, file = file.path(date$path, obs, "options.csv"), sep = ",")


    }
})
}
