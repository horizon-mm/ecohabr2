#' Migrate data
#' @description
#' Migrate data from an old version of EcoHAB instance to current version
#' @param ehd_old An instance of EcoHAB containing previous data
#' @return An instance of current EcoHAB version with previous data
#' @export
migrate_data <- function(ehd_old = NULL) {
  if (is.null(ehd_old) || !inherits(ehd_old, "EcoHAB")) {
    warning("Old instance must be provided.")
    return()
  }
  suppressWarnings(ehd <- EcoHAB$new())
  ehd$.__enclos_env__$private$.raw <- ehd_old$raw
  ehd$.__enclos_env__$private$.idlist <- ehd_old$idlist
  ehd$.__enclos_env__$private$.timeline <- ehd_old$timeline
  ehd$.__enclos_env__$private$.timeline_bin <- ehd_old$timeline_bin
  ehd$.__enclos_env__$private$.events <- copy(ehd_old$.__enclos_env__$private$.events)
  for (result in ehd_old$all_results()) {
    ehd$.__enclos_env__$private$results[[result]] <- ehd_old$get_result(result)
  }
  ehd$.__enclos_env__$private$timezone <- ehd_old$.__enclos_env__$private$timezone
  ehd$.__enclos_env__$private$loc_threshold <- ehd_old$.__enclos_env__$private$loc_threshold
  ehd$.__enclos_env__$private$follow_threshold <- ehd_old$.__enclos_env__$private$follow_threshold
  ehd$.__enclos_env__$private$n_partial <- ehd_old$.__enclos_env__$private$n_partial
  ehd$.__enclos_env__$private$n_fixed <- ehd_old$.__enclos_env__$private$n_fixed
  ehd
}

#' Convert raw file
#' @description
#' Convert the parsed file by the EcoHAB recording software into raw format
#' @param file The path to the file to be converted
#' @return NULL
#' @export
convert_raw <- function(file = NULL) {
  if (is.null(file) || !is.character(file)) {
    warning("The merged recording file must be provided.")
    return()
  }
  if (!file.exists(file)) {
    warning("Can't open the file.")
    return()
  }
  dt <- data.table::fread(file)
  data.table::setnames(dt, c("V1", "V2", "V3", "V4", "V5", "V6"),
                       c("serial", "date", "time", "id_reader", "delay", "rfid"))
  dt[, timestamp := paste(date, time, sep = " ") |> lubridate::ymd_hms()]
  dt2 <- dt[, c("id_reader", "delay", "rfid", "timestamp")]
  dt2[, timestamp := timestamp + (delay - 50) / 1000]
  # dt2 calculate the last RFID read in a row
  # the software assigns 50 milliseconds to each RFID read
  # repeated reads between the first and the last are missing
  dt <- data.table::rbindlist(list(dt[, c("timestamp", "rfid", "id_reader")],
                                   dt2[, c("timestamp", "rfid", "id_reader")]),
                              use.names = TRUE)
  data.table::setorder(dt, timestamp)
  dt[, timestamp := format(timestamp, "%Y%m%d_%H%m%OS3")]
  dt[, timestamp := gsub("\\.", "", timestamp)]
  data.table::fwrite(dt, paste0("RAW_", basename(file)), sep = "\t", col.names = FALSE)
  # write the raw data format file to the working directory
}