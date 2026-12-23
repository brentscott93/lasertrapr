read_impetux <- function(input_data, n_traps, project, conditions, date, find_cal = TRUE){
  withProgress(message = 'Initializing Data', value = 0, {
    ## browser()

    files <- list.files(input_data, pattern = "\\.dat$", recursive = TRUE)

    for(r in seq_along(files)){
      shiny::incProgress(1/(nrow(files)*10))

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
      ## dat <- fread(filepath)
      dat <- read_sensocell(path = filepath)

      if(ncol(dat) == 7){
        new_hz <- 25000
        n_traps <- 1
      } else if(ncol(dat) == 14){
        new_hz <- 12500
        n_traps <- 2
      } else {
        stop("only 1 or 2 traps supported for impetux data")
      }

      ## col_names <- c("frame_number", "time_s", "force_x_pn", "force_y_pn", "position_x_microns", "position_y_microns", "power_milliwatts")
      ## col_names_expanded <- unlist(purrr::imap(seq_len(n_traps), ~paste0(col_names, "_", .x)))
      ## colnames(dat) <- col_names_expanded

      if(find_cal){
                                        #find calibration file
        file_base <- stringr::str_sub(basename(file1), end = -5)
        f_num      <- stringr::str_extract(file_base, "(?<=^f)\\d+")
        d_num      <- stringr::str_extract(file_base, "(?<=_d)\\d+")
        mogul_num  <- stringr::str_extract(file_base, "(?<=_m)\\d+")
        record_num <- stringr::str_extract(file_base, "\\d+$")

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
        ## nm_per_pn1 <- 1/(cal1$V8[5]/1000)
        ## nm_per_pn2 <- 1/(cal2$V8[5]/1000)
        ## just divide by pN/nm to get nm
        nm2pn <- cal1$V8[5]/1000
        nm2pn2 <- cal2$V8[5]/1000
        ## print(cal_file_name1)
        ## print(cal_file_name2)

                                        #save the cal values in a header.csv file
                                        #actually - dont write header.csv, this might make the app logic hard later
                                        #having impetux be its own condition will make it easier
                                        # this gives impetux data header == TRUE attribute
        ## calibrations numbers are in column 8
        cal_data <- data.table(cal_bead_1 = cal1$V8,
                               cal_bead_2 = cal2$V8)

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
                        nm2pn = nm2pn,
                        mv2nm2 = 1,
                        nm2pn2 = nm2pn2,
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

                                        # From Claude - decoding sensocell dat files to avoid manually converting
                                        # Reader for SENSOCELL .dat files (layout inferred from one 2-trap sample file)
                                        # Little-endian chunks; each chunk = 7 arrays, each with a header of two int32: samples per trap, traps
                                        # Arrays 1-2 are int32 (confirmed). Arrays 3-7 are assumed to be doubles.
                                        # Returns one column set per trap, like the exported .txt: 7 x n_traps columns

                                        # n_traps: leave NULL to use the value in the file header
read_sensocell <- function(path, n_traps = NULL, max_chunks = Inf) {
  dt <- 1/25000                                        # SENSOCELL always samples at 25 kHz
  con <- file(path, "rb")
  on.exit(close(con))

  dims <- readBin(con, "integer", 2, size = 4, endian = "little")
  if (is.null(n_traps)) {
    n_traps <- dims[2]
  } else if (n_traps != dims[2]) {
    warning("n_traps = ", n_traps, " but the file header suggests ", dims[2])
  }
  n <- prod(dims)                                   # values per array
  chunk_bytes <- 7 * 8 + 2 * 4 * n + 5 * 8 * n
  if (file.size(path) %% chunk_bytes != 0) stop("File size does not fit the expected layout")
  n_chunks <- min(file.size(path) / chunk_bytes, max_chunks)
  seek(con, 0)

  read_array <- function(type, size) {
    d <- readBin(con, "integer", 2, size = 4, endian = "little")
    if (!identical(d, dims)) stop("Unexpected array header")
    readBin(con, type, n, size = size, endian = "little")
  }

  long <- matrix(0, nrow = n * n_chunks, ncol = 7)
  for (i in seq_len(n_chunks)) {
    rows <- (i - 1) * n + seq_len(n)
    for (j in 1:2) long[rows, j] <- read_array("integer", 4)
    for (j in 3:7) long[rows, j] <- read_array("double", 8)
  }
  long[, 2] <- (long[, 2] - long[1, 2]) * dt        # seconds from start
  long[, 5:6] <- long[, 5:6] / 1000                 # positions: nm in .dat, microns in .txt

  col_names <- c("frame_number", "time_s", "force_x_pn", "force_y_pn",
                 "position_x_microns", "position_y_microns", "power_milliwatts")
  per_trap <- nrow(long) %/% n_traps                # drops any incomplete last cycle
  traps <- lapply(seq_len(n_traps), function(k) {
    x <- long[seq(k, by = n_traps, length.out = per_trap), , drop = FALSE]
    colnames(x) <- paste0(col_names, "_", k)
    x
  })
  as.data.frame(do.call(cbind, traps))
}

                                        # Compare the start of a .dat file with its exported .txt (largest error per column)
check_sensocell <- function(dat, txt, lines = 200) {
  ref <- as.matrix(read.delim(txt, header = FALSE, nrows = lines))
  new <- as.matrix(read_sensocell(dat, max_chunks = 1))
  stopifnot(ncol(ref) == ncol(new))
  apply(abs(new[seq_len(nrow(ref)), ] - ref), 2, max)
}
