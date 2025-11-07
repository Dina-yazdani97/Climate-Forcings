library(raster)
library(terra)
library(sf)
library(lattice)
library(RColorBrewer)
library(extrafont)


# Read shapefile ----------------------------------------------------------
Iranboundry <- st_read("iran/iran.shp", stringsAsFactors = FALSE)
new_border <- st_transform(Iranboundry, crs = 4326)

# Read new border shapefile -----------------------------------------------
world_boundaries <- st_read("E:/ShpFile/Iranboundry/new2.shp", stringsAsFactors = FALSE)
world_boundaries <- st_transform(world_boundaries, crs = 4326)

# Combine borders ---------------------------------------------------------
combined_borders <- st_union(new_border, world_boundaries)


#  Load resampled raster files from directory -----------------------------
resampled_dir <- "E:\MyThesis\DAMIP\DAMIP-result-(justHist)-phase6\result"
resampled_files <- list.files(resampled_dir, pattern = "\\.nc$", full.names = TRUE)

# Load rasters ------------------------------------------------------------
cropped_rasters <- lapply(resampled_files, rast)


# Stack the resampled rasters ---------------------------------------------
temp <- rast(cropped_rasters)

# Extract min and max value from Rasters-----------------------------------
min_value <- min(values(temp), na.rm = TRUE)
max_value <- max(values(temp), na.rm = TRUE)

# Legend Classes ----------------------------------------------------------
guide_values <- seq(min_value, max_value, length.out = 35)

# digits ------------------------------------------------------------------
formatted_guide_values <- format(guide_values, digits = 2, nsmall = 2)

# color pallet ------------------------------------------------------------
ylgnbu_colors <- c("#B0E2FF","#FFF8DC","#FFD8BE","#FF8182","#e5383b","#CD2626","#780000","#410000")
custom_colors <- colorRampPalette(ylgnbu_colors)(35)
s <- spplot(temp, colorkey = list(space = "right", height = 1, col.regions = custom_colors))
args <- s$legend$right$args$key


# Legend Setting ----------------------------------------------------------
legendArgs <- list(fun = draw.colorkey,
                   args = list(key = list(col = custom_colors, at = guide_values,
                                          labels = list(at = guide_values,
                                                        labels = formatted_guide_values,
                                                        cex = 0.6, fontface = "bold",
                                                        fontfamily = "Times New Roman"))), corner = c(1.1, 0.5))

#x11(width = 50, height = 40)


#  Define new labels for each map -----------------------------------------
new_labels <- c("SSP2-4.5-ALL(2026-2050)","SSP2-4.5-GHG(2026-2050)","SSP2-4.5-NAT(2026-2050)",
                "SSP2-4.5-ALL(2051-2075)","SSP2-4.5-GHG(2051-2075)","SSP2-4.5-NAT(2051-2075)",
                "SSP2-4.5-ALL(2076-2100)","SSP2-4.5-GHG(2076-2100)","SSP2-4.5-NAT(2076-2100)")

# Adjust xlim and ylim by slightly zooming out based on the bounding box of the new_border
bbox <- st_bbox(new_border)

# Adjust the limits by subtracting 1 from the min values and adding 1 to the max values
xlim <- c(bbox["xmin"] - 1, bbox["xmax"] + 1)
ylim <- c(bbox["ymin"] - 1, bbox["ymax"] + 1)

jpeg("D:/Damip.jpg", width = 4000, height = 3200, res = 300, quality = 100)
spplot(temp, at = guide_values, col.regions = custom_colors,
       sp.layout = list("sp.polygons", as(combined_borders, "Spatial"), first = FALSE, col = "black", lwd = 0.8),
       par.settings = list(axis.line = list(col = "black"),
                           strip.background = list(col = "transparent"),
                           strip.border = list(col = "black"),
                           fontsize = list(text = 16, points = 10),
                           fontfamily = "Times New Roman",
                           fontface = "bold"),
       colorkey = FALSE,
       legend = list(inside = legendArgs),
       layout = c(3, 3), 
       layout.widths = list(left.padding = 1, right.padding = 1),
       layout.heights = list(top.padding = 1, bottom.padding = 1),
       strip = strip.custom(factor.levels = new_labels, par.strip.text = list(fontfamily = "Times New Roman", 
                                                                              cex = 0.6, fontface = "bold", lineheight = 0.8,
                                                                              just = "center")),
       xlim = xlim,  # Apply the xlim to zoom out
       ylim = ylim   # Apply the ylim to zoom out
)

dev.off()
