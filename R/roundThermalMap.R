library(terra)

# Round a Pix4D temperature map so ArcGIS can classify it.
# Writes "<name>_rounded.tif" next to the original, which is left untouched.
roundThermalMap <- function(path, digits = 1) {
  r   <- rast(path)
  out <- sub("\\.tif$", "_rounded.tif", path, ignore.case = TRUE)
  writeRaster(round(r, digits), out, overwrite = TRUE)
  message("Wrote ", out, " (", length(unique(values(round(r, digits), na.rm = TRUE))), " distinct values)")
  invisible(out)
}

roundThermalMap("D:/Cowichan_Thermal/ConversionTest_20261125/4_index/indices/lwir/ConversionTest_20261125_index_lwir.tif")