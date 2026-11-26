library(terra)
library(exiftoolr)

# Check whether thermal files actually contain temperatures in degrees C.
# Point it at a folder (checks the first few TIFFs) or a single file, e.g.
#   checkThermalFiles("C:/Users/sotop/Documents/thermalImagery/TIR_celsius")
#   checkThermalFiles("C:/Users/sotop/Documents/thermalImagery/TIR_corrected")
#   checkThermalFiles("C:/.../4_index/indices/group1_grayscale/xxx_index_group1_grayscale.tif")
# Run it on each stage in order. The first stage that says NOT DEGREES C is where it goes wrong.

checkThermalFiles <- function(path, n = 3) {
  
  files <- if (dir.exists(path)) {
    head(list.files(path, pattern = "\\.tiff?$", full.names = TRUE, ignore.case = TRUE), n)
  } else path
  if (length(files) == 0 || !all(file.exists(files))) stop("No TIFFs found at: ", path, call. = FALSE)
  
  tags <- suppressMessages(exif_read(files, tags = c("SampleFormat", "BitsPerSample", "SamplesPerPixel",
                                                     "Compression", "BandName", "Model")))
  get <- function(tag, i) if (tag %in% names(tags) && !is.na(tags[[tag]][i])) as.character(tags[[tag]][i]) else "-"
  
  out <- lapply(seq_along(files), function(i) {
    r <- suppressWarnings(rast(files[i]))
    # Sample instead of reading every pixel, so big orthomosaics are fast
    v <- unlist(spatSample(r[[1]], min(ncell(r), 2e5), method = "regular", na.rm = TRUE))
    v <- v[is.finite(v) & v > -273]      # ignore no-data (-273.15) and NaN
    dt <- datatype(r)[1]
    q <- if (length(v)) quantile(v, c(0, 0.01, 0.5, 0.99, 1)) else rep(NA, 5)
    
    verdict <-
      if (nlyr(r) > 1)                         "NOT DEGREES C: multi-band (colour) image"
    else if (dt %in% c("INT1U", "INT1S"))    "NOT DEGREES C: 8-bit image, values are display shades 0-255"
    else if (grepl("^INT", dt))              "NOT DEGREES C: integer image, likely raw sensor counts"
    else if (!length(v))                     "NO VALID PIXELS"
    else if (q[2] > -40 && q[4] < 100)       "looks like degrees C"
    else if (q[5] > 200 && q[1] >= 0)        "NOT DEGREES C: float but spans ~0-255, likely rescaled for display"
    else                                     "SUSPICIOUS: float, but range is unusual for degrees C"
    
    data.frame(file = basename(files[i]), bands = nlyr(r), type = dt,
               compression = switch(get("Compression", i), "1" = "none", "5" = "LZW", "8" = "Deflate",
                                    "32946" = "Deflate", get("Compression", i)),
               band_name = get("BandName", i),
               model = get("Model", i),
               min = round(q[1], 2), p1 = round(q[2], 2), median = round(q[3], 2),
               p99 = round(q[4], 2), max = round(q[5], 2), verdict = verdict,
               row.names = NULL)
  })
  res <- do.call(rbind, out)
  print(res[, c("file", "bands", "type", "min", "p1", "median", "p99", "max", "verdict")], row.names = FALSE)
  cat("\nTags (Pix4D uses these to recognise a thermal camera):\n")
  print(res[, c("file", "compression", "band_name", "model")], row.names = FALSE)
  invisible(res)
}
