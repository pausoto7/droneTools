# TEMPORARY TIMEZONE FIX ----------------------------------------------------
# Older R versions don't recognise Windows' new "British Columbia Standard Time"
# zone (BC moved to permanent UTC-7 in 2026) and throw "unknown timezone" warnings.
# After updating R: delete this line, restart R, and run Sys.timezone().
# No warning means the new R handles it and this fix isn't needed.
Sys.setenv(TZ = "America/Vancouver")
# ---------------------------------------------------------------------------

library(readr)
library(dplyr)
library(lubridate)
library(terra)
library(exiftoolr)   # install.packages("exiftoolr"); exiftoolr::install_exiftool() if you don't have exiftool

# Calibration CSV ------------------------------------------------------------
# Columns are read by POSITION: 1 = time, 2 = real (bucket) temp, 3 = drone temp.
# Extra columns (e.g. a Departures column), a title row above the headers, and
# summary rows below (e.g. "Total drift:") are ignored.
# Times can be full date-times (2024-05-03 11:49:00) or times only (11:49).
# For times only, the date comes from survey_date, or from the images if not given.
#
# Departures are always calculated here as drone temp - real temp, straight from
# columns 2 and 3. Any Departures column in the sheet is never read.
# Signed: negative means the drone read LOW, positive means it read HIGH.
#
# Drift model ------------------------------------------------------------------
# Works with 2 or more readings.
#   "curve":  departure = k * t^b. With b between 0 and 1 this rises quickly then
#             levels off (the usual pattern: accurate at the start, then drifting up).
#             With b below 0 it decays (starts high, settles). Needs every
#             departure to be above 0, since it can't cross zero.
#   "linear": straight line through the readings. Handles readings that cross
#             zero (low then high), but keeps climbing at the same rate forever,
#             so it can be badly off for images taken after the last reading.
#   "auto":   "curve" if every departure is above 0, otherwise "linear".
#             With 3+ readings where both are possible, picks whichever fits better.
#
# start_floor (optional, off by default) -----------------------------------------
# If the FIRST departure is 0, slightly negative, or just above 0, the curve either
# can't be used or gets pulled into an extreme shape. Setting e.g. start_floor = 0.01
# raises only that first departure to 0.01 for fitting, so the curve can be used.
# It only applies if the first departure is within start_floor_max_adjust (default
# 0.1 C) of the floor, so a clearly negative start is never quietly changed.
# Your actual readings are untouched, and the report shows both values. Run once
# with and once without, and compare the reports.
# The model used, its equation, and why it was picked are printed at the end and
# saved to drift_correction_report.txt in the output folder.

correctTemperatureDrift <- function(drift_data_csv,
                                    raster_filepath,
                                    output_location,
                                    model = c("auto", "curve", "linear"),
                                    start_floor = NULL,
                                    start_floor_max_adjust = 0.1,
                                    survey_date = NULL,
                                    csv_offset_hours = 0,
                                    fit_points = c("all", "first_two"),
                                    tz = NULL) {
  
  if (identical(model, "power")) model <- "curve"   # old name still accepted
  model <- match.arg(model)
  fit_points <- match.arg(fit_points)
  
  # Camera timestamps and the CSV have no timezone attached. Both are plain clock
  # readings, so we parse both on a fixed clock (UTC) and only use the gaps
  # between them. DST and BC's 2026 switch can't affect the math.
  # (The old `tz` argument is still accepted so existing calls don't break, but it is ignored.)
  tz <- "UTC"
  
  # Find the images and their timestamps first -------------------------------
  # (the image date is needed if the calibration sheet only has times)
  
  files <- list.files(raster_filepath, pattern = "\\.tiff?$",
                      full.names = TRUE, ignore.case = TRUE)
  # Never re-correct outputs if the input and output folders are the same
  files <- files[!grepl("_corrected\\.tiff?$", files, ignore.case = TRUE)]
  if (length(files) == 0) {
    jpgs <- list.files(raster_filepath, pattern = "\\.jpe?g$", ignore.case = TRUE)
    if (length(jpgs) > 0) {
      stop("No .tif/.tiff files in ", raster_filepath, ", but found ", length(jpgs),
           " JPEG(s), e.g. ", jpgs[1], ".\nThese look like raw drone R-JPEGs. Convert them ",
           "to Celsius TIFFs with convertThermalImages() first, then point raster_filepath at that output folder.",
           call. = FALSE)
    }
    stop("No .tif/.tiff files found in ", raster_filepath,
         if (!dir.exists(raster_filepath)) " (that folder doesn't exist, check the path)",
         call. = FALSE)
  }
  
  img_tags <- exif_read(files, tags = "DateTimeOriginal")
  img_dto <- if ("DateTimeOriginal" %in% names(img_tags)) img_tags$DateTimeOriginal else rep(NA, length(files))
  img_times <- suppressWarnings(ymd_hms(img_dto, tz = tz))
  names(img_times) <- normalizePath(img_tags$SourceFile)
  img_times <- img_times[normalizePath(files)]
  if (all(is.na(img_times))) {
    stop("None of the ", length(files), " TIFFs in ", raster_filepath, " have a DateTimeOriginal ",
         "timestamp, so drift can't be matched to time. Were they made with convertThermalImages()?",
         call. = FALSE)
  }
  
  # Read the calibration sheet ----------------------------------------------
  
  if (!file.exists(drift_data_csv)) {
    stop("Calibration CSV not found: ", drift_data_csv, call. = FALSE)
  }
  raw <- read_csv(drift_data_csv, col_names = FALSE, col_types = cols(.default = "c"),
                  trim_ws = TRUE, progress = FALSE)
  if (ncol(raw) < 3) {
    # Some Excel region settings save CSVs with semicolons
    raw <- read_delim(drift_data_csv, delim = ";", col_names = FALSE,
                      col_types = cols(.default = "c"), trim_ws = TRUE, progress = FALSE)
  }
  if (ncol(raw) < 3) {
    stop("The calibration CSV needs at least 3 columns: time, real temp, drone temp.", call. = FALSE)
  }
  
  # Skip any title rows: data starts after the first row that mentions "time"
  header_row <- which(apply(raw, 1, function(r) any(grepl("time", r, ignore.case = TRUE))))[1]
  if (!is.na(header_row)) raw <- raw[-seq_len(header_row), , drop = FALSE]
  
  cal <- data.frame(
    TimeText  = raw[[1]],
    RealTemp  = suppressWarnings(as.numeric(raw[[2]])),
    DroneTemp = suppressWarnings(as.numeric(raw[[3]])),
    stringsAsFactors = FALSE
  )
  # Keep rows with both temperatures (drops blank rows and summary rows like "Total drift:").
  # But a row whose first cell looks like a time and is missing a temperature is
  # probably a typo, so say so instead of dropping it silently.
  has_temps <- !is.na(cal$RealTemp) & !is.na(cal$DroneTemp)
  looks_like_time <- grepl("\\d{1,2}:\\d{2}", cal$TimeText)
  suspect <- looks_like_time & !has_temps
  if (any(suspect)) {
    warning(sum(suspect), " row(s) have a time but a blank or non-numeric temperature, and were left out: ",
            paste(cal$TimeText[suspect], collapse = ", "),
            ". Check for typos like a comma instead of a decimal point.", call. = FALSE)
  }
  cal <- cal[has_temps, , drop = FALSE]
  if (nrow(cal) < 2) {
    stop("Found fewer than 2 readings with both a real and a drone temperature in the calibration CSV.",
         call. = FALSE)
  }
  
  # Parse times: full date-times first, then times only
  full_orders <- c("Ymd HMS", "Ymd HM", "mdY HMS", "mdY HM", "mdY IMS p", "mdY IM p")
  cal$DateTime <- suppressWarnings(parse_date_time(cal$TimeText, orders = full_orders,
                                                   tz = tz, exact = FALSE))
  time_only <- is.na(cal$DateTime)
  if (any(time_only)) {
    if (is.null(survey_date)) {
      img_dates <- unique(as.Date(img_times[!is.na(img_times)]))
      if (length(img_dates) != 1) {
        stop("The calibration sheet has times without a date, and the images span ",
             length(img_dates), " dates. Set survey_date, e.g. survey_date = \"2024-05-03\".",
             call. = FALSE)
      }
      survey_date <- img_dates
      message("Calibration times have no date; using the images' date: ", format(survey_date))
    }
    t_only <- suppressWarnings(parse_date_time(
      paste(format(as.Date(survey_date)), cal$TimeText[time_only]),
      orders = c("Ymd HMS", "Ymd HM", "Ymd IMS p", "Ymd IM p"), tz = tz))
    cal$DateTime[time_only] <- t_only
  }
  
  bad <- is.na(cal$DateTime)
  if (any(bad)) {
    stop("Couldn't read these times in the calibration CSV:\n  ",
         paste(head(cal$TimeText[bad], 5), collapse = "\n  "),
         "\nUse e.g. 11:49:30 or 2024-05-03 11:49:30.", call. = FALSE)
  }
  
  # Shift CSV times onto the camera's clock if they were logged on a different one
  if (csv_offset_hours != 0) {
    cal$DateTime <- cal$DateTime + csv_offset_hours * 3600
    message("Shifted calibration times by ", csv_offset_hours, " h to match the camera clock.")
  }
  
  dup <- duplicated(cal$DateTime)
  if (any(dup)) {
    stop(sum(dup), " calibration readings share a timestamp with another reading ",
         "(e.g. ", format(cal$DateTime[dup][1]), ").\n",
         "If Excel dropped the seconds, format the time column as hh:mm:ss and save as CSV again.",
         call. = FALSE)
  }
  
  cal <- cal[order(cal$DateTime), , drop = FALSE]
  if (fit_points == "first_two") cal <- cal[1:2, , drop = FALSE]
  
  cal$departure <- cal$DroneTemp - cal$RealTemp   # signed, your actual readings
  cal$dep_fit <- cal$departure                    # what the model is fitted to
  
  # Optional: raise a ~0 first departure to just above 0 so the curve can be used
  floor_note <- NULL
  if (!is.null(start_floor)) {
    if (!is.numeric(start_floor) || start_floor <= 0) {
      stop("start_floor must be a number above 0, e.g. 0.01.", call. = FALSE)
    }
    d1 <- cal$departure[1]
    if (d1 >= start_floor) {
      floor_note <- sprintf("start_floor = %.3f set, but not needed: first departure %+.3f C is already above it.",
                            start_floor, d1)
    } else if (start_floor - d1 <= start_floor_max_adjust) {
      cal$dep_fit[1] <- start_floor
      floor_note <- sprintf("start_floor applied: first departure raised from %+.3f to %+.3f C for fitting only.",
                            d1, start_floor)
    } else {
      floor_note <- sprintf(paste0("start_floor = %.3f NOT applied: first departure %+.3f C is more than ",
                                   "%.2f C below it (start_floor_max_adjust), so it was left as measured."),
                            start_floor, d1, start_floor_max_adjust)
      warning(floor_note, call. = FALSE)
    }
  }
  
  start_time <- min(cal$DateTime)
  end_time   <- max(cal$DateTime)
  cal$t <- as.numeric(difftime(cal$DateTime, start_time, units = "secs"))
  
  message("Calibration window: ", format(start_time, "%Y-%m-%d %H:%M:%S"), " to ",
          format(end_time, "%H:%M:%S"), " (", nrow(cal), " readings)")
  # Where each image sits relative to the calibration window
  img_before <- !is.na(img_times) & img_times < start_time
  img_after  <- !is.na(img_times) & img_times > end_time
  outside    <- img_before | img_after
  
  # Sanity check: if every image is hours away from the readings, something is
  # misaligned (day/month swapped by Excel, wrong date, or clocks on different time)
  gap_hours <- pmax(as.numeric(difftime(start_time, img_times, units = "hours")),
                    as.numeric(difftime(img_times, end_time, units = "hours")), 0)
  if (all(gap_hours[!is.na(gap_hours)] > 3)) {
    stop(sprintf(paste0(
      "Every image is more than 3 hours from the calibration readings.\n",
      "  Readings: %s to %s\n  Images:   %s to %s\n",
      "Likely causes: Excel swapped day and month (e.g. 03/05 read as March 5), the wrong date, ",
      "or the CSV clock differs from the drone's (see csv_offset_hours)."),
      format(start_time, "%Y-%m-%d %H:%M"), format(end_time, "%Y-%m-%d %H:%M"),
      format(min(img_times, na.rm = TRUE), "%Y-%m-%d %H:%M"),
      format(max(img_times, na.rm = TRUE), "%Y-%m-%d %H:%M")), call. = FALSE)
  }
  
  # Choose and fit the model -------------------------------------------------
  
  all_positive <- all(cal$dep_fit > 0)
  
  fit_linear <- function() {
    fit <- lm(dep_fit ~ t, data = cal)
    a <- coef(fit)[[1]]; m <- coef(fit)[[2]]
    list(name = "linear",
         fun = function(t) a + m * t,
         equation = sprintf(
           "departure = %+.4f %+.6f * t\n             (t = seconds since %s; changes by %+.3f C every 10 min, at the same rate forever)",
           a, m, format(start_time, "%H:%M:%S"), m * 600))
  }
  fit_curve <- function() {
    # t is counted from 1 s before the first reading, because log(0) is undefined
    t1 <- cal$t + 1
    fit <- lm(log(cal$dep_fit) ~ log(t1))
    k <- exp(coef(fit)[[1]]); b <- coef(fit)[[2]]
    shape <- if (b > 0 && b < 1) "rising, then levelling off"
    else if (b >= 1) "rising faster and faster (be careful extrapolating)"
    else if (b < 0) "decaying (starts high, settles)"
    else "flat"
    list(name = "curve",
         fun = function(t) k * (t + 1)^b,
         equation = sprintf("departure = %.4f * t^%.4f\n             (t = seconds since %s; shape: %s)",
                            k, b, format(start_time - 1, "%H:%M:%S"), shape))
  }
  # Fit error is always measured against your ACTUAL readings, even if start_floor was applied
  rmse <- function(m) sqrt(mean((m$fun(cal$t) - cal$departure)^2))
  
  only_first_low <- !all_positive && all(cal$dep_fit[-1] > 0)
  curve_blockers <- c(
    if (!all_positive) paste0("some departures are 0 or negative, and the curve can't cross zero",
                              if (only_first_low && is.null(start_floor))
                                " (only the first one; see start_floor to test the curve)"),
    if (any(img_before)) "some images were taken before the first reading, where the curve isn't defined"
  )
  
  if (model == "curve" && length(curve_blockers)) {
    stop("Can't use model = \"curve\": ", paste(curve_blockers, collapse = "; "),
         ". Use model = \"linear\" for this data.", call. = FALSE)
  }
  
  if (model == "linear") {
    chosen <- fit_linear(); reason <- "set by you (model = \"linear\")"
  } else if (model == "curve") {
    chosen <- fit_curve();  reason <- "set by you (model = \"curve\")"
  } else if (length(curve_blockers)) {
    chosen <- fit_linear()
    reason <- paste0("picked automatically, because ", paste(curve_blockers, collapse = "; "))
  } else if (nrow(cal) == 2) {
    chosen <- fit_curve()
    reason <- paste0("picked automatically. All departures are above 0",
                     if (any(cal$dep_fit != cal$departure)) " (after start_floor)",
                     ", and with 2 readings both models\n",
                     "             pass exactly through them; the curve levels off instead of climbing at a\n",
                     "             constant rate after the last reading")
  } else {
    lin <- fit_linear(); cur <- fit_curve()
    if (rmse(cur) <= rmse(lin)) { chosen <- cur; other <- lin } else { chosen <- lin; other <- cur }
    reason <- sprintf("picked automatically: fits the %d readings better (error %.3f C vs %.3f C for %s)",
                      nrow(cal), rmse(chosen), rmse(other), other$name)
  }
  drift_fun <- chosen$fun
  fit_error <- rmse(chosen)
  pred_at_readings <- drift_fun(cal$t)
  
  # Process rasters ----------------------------------------------------------
  
  dir.create(output_location, showWarnings = FALSE, recursive = TRUE)
  results <- vector("list", length(files))
  written <- rep(NA_character_, length(files))
  
  for (i in seq_along(files)) {
    file <- files[i]
    img_time <- unname(img_times[i])
    if (is.na(img_time)) {
      warning("No DateTimeOriginal in ", basename(file), ", skipping.", call. = FALSE)
      next
    }
    
    out_file <- file.path(output_location,
                          sub("\\.(tiff?)$", "_corrected.\\1", basename(file), ignore.case = TRUE))
    
    t <- as.numeric(difftime(img_time, start_time, units = "secs"))
    drift_value <- drift_fun(t)
    
    # Apply correction: subtract the signed departure (adds back if the drone read low).
    # dji-thermal-cli marks pixels it couldn't measure as -273.15 C (absolute zero);
    # those are left exactly as they are so they stay recognisable as no-data.
    r <- suppressWarnings(rast(file))   # silences "unknown extent" for non-georeferenced images
    r_corr <- ifel(r <= -273, r, r - drift_value)
    
    # PROFILE=BASELINE stops GDAL from writing fake GeoTIFF tags into a plain image
    writeRaster(r_corr, out_file, overwrite = TRUE,
                datatype = "FLT4S", gdal = c("PROFILE=BASELINE"))
    aux <- paste0(out_file, ".aux.xml")
    if (file.exists(aux)) file.remove(aux)
    
    # Copy EXIF, XMP and GPS from the original onto the corrected file.
    # "-xmp" copies the whole XMP block as-is, so DJI and converter tags exiftool
    # can't write one by one (BandName, GpsStatus, UTCAtExposure...) still come across.
    exif_call(args = c("-TagsFromFile", file, "-all:all", "-xmp", "-overwrite_original"),
              path = out_file, quiet = TRUE)
    
    written[i] <- out_file
    
    results[[i]] <- data.frame(
      file = basename(file),
      image_time = img_time,
      minutes_since_start = round(t / 60, 2),
      inside_calibration_window = unname(!outside[i]),
      model = chosen$name,
      drift_removed_C = drift_value
    )
  }
  
  summary_df <- bind_rows(results)
  rownames(summary_df) <- NULL
  
  # Quick check that geolocation made it across (only files written in this run)
  out_files <- written[!is.na(written)]
  gps <- exif_read(out_files, tags = c("GPSLatitude", "GPSLongitude"))
  if (!all(c("GPSLatitude", "GPSLongitude") %in% names(gps)) ||
      any(is.na(gps$GPSLatitude))) {
    warning("Some corrected files are missing GPS tags. Check whether the originals had them.",
            call. = FALSE)
  } else {
    message("GPS tags present on all corrected files.")
  }
  
  # Summary report -----------------------------------------------------------
  
  done <- !is.na(img_times)
  mins_after  <- as.numeric(difftime(img_times[img_after],  end_time,   units = "mins"))
  mins_before <- as.numeric(difftime(start_time, img_times[img_before], units = "mins"))
  fmt_t <- function(x) format(x, "%H:%M:%S")
  
  report <- c(
    "==================== DRIFT CORRECTION REPORT ====================",
    paste0("Run:              ", format(Sys.time(), "%Y-%m-%d %H:%M")),
    paste0("Calibration file: ", normalizePath(drift_data_csv)),
    paste0("Images folder:    ", normalizePath(raster_filepath)),
    "",
    "Calibration readings (departure = drone - real, calculated from columns 2 and 3;",
    "any Departures column in the sheet is not used):",
    "  time        real    drone   departure  model predicts   miss",
    sprintf("  %s  %7.3f  %7.3f   %+7.3f      %+7.3f       %+6.3f%s",
            fmt_t(cal$DateTime), cal$RealTemp, cal$DroneTemp, cal$departure,
            pred_at_readings, pred_at_readings - cal$departure,
            ifelse(cal$dep_fit != cal$departure,
                   sprintf("   <- fitted as %+.3f (start_floor)", cal$dep_fit), "")),
    if (!is.null(floor_note)) c("", floor_note),
    "",
    paste0("MODEL USED:  ", toupper(chosen$name)),
    paste0("Why:         ", reason),
    paste0("Equation:    ", chosen$equation),
    sprintf("Fit error:   %.3f C vs your actual readings%s", fit_error,
            if (nrow(cal) == 2 && all(cal$dep_fit == cal$departure))
              " (always 0 with 2 readings: any model passes exactly through both)" else ""),
    "",
    sprintf("Images corrected: %d of %d", nrow(summary_df), length(files)),
    sprintf("  Inside the calibration window (%s to %s): %d   <- interpolated",
            fmt_t(start_time), fmt_t(end_time), sum(done & !outside)),
    sprintf("  After the last reading:   %d%s", sum(img_after),
            if (any(img_after)) sprintf("   (up to %.1f min after)  <- EXTRAPOLATED", max(mins_after)) else ""),
    sprintf("  Before the first reading: %d%s", sum(img_before),
            if (any(img_before)) sprintf("   (up to %.1f min before)  <- EXTRAPOLATED", max(mins_before)) else ""),
    if (any(outside) && chosen$name == "linear")
      "  CAUTION: a straight line keeps changing at the same rate outside the readings.",
    sprintf("Correction subtracted from each image: %+.2f to %+.2f C (negative = added)",
            min(summary_df$drift_removed_C), max(summary_df$drift_removed_C)),
    "================================================================="
  )
  
  report_file <- file.path(output_location, "drift_correction_report.txt")
  writeLines(report, report_file)
  message("\n", paste(report, collapse = "\n"))
  message("Report saved to: ", normalizePath(report_file))
  
  attr(summary_df, "model") <- chosen$name
  attr(summary_df, "equation") <- chosen$equation
  invisible(summary_df)
}

# Example:
# drift_log <- correctTemperatureDrift(
#   drift_data_csv  = "C:/Users/sotop/Documents/thermalImagery/bucket_calibration.csv",
#   raster_filepath = "C:/Users/sotop/Documents/thermalImagery/TIR_celsius",
#   output_location = "C:/Users/sotop/Documents/thermalImagery/TIR_corrected"
#   # model = "auto",            # or "curve" / "linear" to force one
#   # start_floor = 0.01,        # raise a ~0 first departure to 0.01 so the curve can be used
#   # survey_date = "2024-05-03" # only needed if the sheet has times without a date
#   #                            # and the images span more than one day
# )