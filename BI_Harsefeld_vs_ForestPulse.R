# simple validation on BI plots
# Timon Miesner, 16 Dec 2026

# load packages
require(sf)
require(terra)
require(exactextractr)

# define data locations
bi_data_path <- "~/vvvv/vol_stp_harsefeld.gpkg"
fp_vol_map_path <- "C:/Users/miesner/Data/FP-Earlyaccess/v4/ForStr_v04_vol.vrt"
outfilename <- "~/vvvv/ForestPulse_v4_Harsefeld_10m.png"


# read data
bi_data <- sf::read_sf(bi_data_path)
vol_map <- terra::rast(fp_vol_map_path)

# reproject
bi_plots_3035 <- transform(bi_data, crs = terra::crs(vol_map))
# create 10m-circles
bi_plots_circles <- sf::st_buffer(bi_plots_3035, dist = 10)
# extract map values on circles
bi_data$fp_vol <- exact_extract(vol_map, bi_plots_circles, fun = "mean")


## evaluate
rmse <- sqrt(mean((bi_data$vol_ha - bi_data$fp_vol)^2))
rrmse <- rmse / mean(bi_data$vol_ha)
mae <- mean(abs(bi_data$vol_ha - bi_data$fp_vol))
bias <- mean(bi_data$fp_vol - bi_data$vol_ha)
r2 <- cor(bi_data$vol_ha, bi_data$fp_vol)^2
performance_string <- paste0("RRMSE: ", round(rrmse, 3), ",  MAE: ", round(mae,1),
                             ",  Bias: ", round(bias, 2), ",  R²: ", round(r2, 3))

# export scatterplot graph
png(outfilename, width = 580, height = 520, pointsize = 16)
plot(bi_data$vol_ha ~ bi_data$fp_vol,
     pch = 20,
     col = rgb(0,0,0,alpha = 0.2),
     xlab = "Volume per ha (ForestPulse), r=10m circle",
     ylab = "Volume per ha (BI Harsefeld)",
     main = performance_string)+
  abline(0,1,col = "blue", lty = 2)
dev.off()
