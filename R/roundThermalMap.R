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





# ---------------------------------------

library(sf)
library(tidyverse)

# pulls temperature values from raster to shapefile



# Load raster and vector data (works for both points and polygons)
raster_og <- rast("D:/Cowichan_Thermal/CowichanWrixons_JPEGTOTIFF_PS_20261126/4_index/indices/lwir/CowichanWrixons_JPEGTOTIFF_PS_20261126_index_lwir.tif")
raster_driftCorr <- rast("D:/Cowichan_Thermal/ConversionTest_20261125/4_index/indices/lwir/ConversionTest_20261125_index_lwir_0p1.tif")

names(raster_og) <- "temp_og"
names(raster_driftCorr) <- "temp_driftCorr"


gdb <- "C:/Users/sotop/Documents/thermalImagery/thermalImagery/Default.gdb"

#vec <- read_sf("path/to/vector.shp")
st_layers(gdb)

vec <- st_read(gdb, layer = "Cowichan_TemperatureTransects_XYTableToPoint")


# Match the vector CRS to the raster CRS
pts_og <- st_transform(vec, crs = crs(raster_og))
pts_DC <- st_transform(vec, crs = crs(raster_driftCorr))

# 4. Extract raster values at each point
vals_og <- extract(raster_og, vect(pts_og), ID = FALSE)
vals_DC <- extract(raster_driftCorr, vect(pts_DC), ID = FALSE)


# 5. Attach to the points
pts <- cbind(pts_og, vals_og, vals_DC)


pts_analysis <- pts %>%
  mutate(TOG_d_surface = temp_og - Surface_Celcius, 
         TOG_d_bottom = temp_og - Bottom_Celcius, 
         TDC_d_surface = temp_driftCorr - Surface_Celcius, 
         TDC_d_bottom = temp_driftCorr - Bottom_Celcius)


write_csv(pts_analysis, "D:/Cowichan_thermal/Wrixons_temperature_comparison.csv")


head(pts)


pts




