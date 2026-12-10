##### Cod Sunrise Wind (SRW) survey design 2026-2027 (Year 3)

##### packages
require(sf)
require(tidyverse)
require(ggplot2)
require(readxl)
require(lubridate)
require(marmap)
library(stars)
library(sftime)
library(writexl)
library(geosphere)
library(RColorBrewer)
library(archive)

#### leases
#leases = st_read(dsn = "~/Downloads/BOEM-Renewable-Energy-Shapefiles_22_10_21/", 
#                 layer = "BOEMWindLeaseOutlines_6_30_2022")
leases = st_read(dsn = "~/Downloads/boem-renewable-energy-shapefiles_0/", 
                 layer = "Offshore_Wind_Leases_outlines")
REV = leases[leases$LEASE_NUMB %in% "OCS-A 0486",]
SFW = leases[leases$LEASE_NUMB %in% "OCS-A 0517",]
SRW = leases[leases$LEASE_NUMB %in% "OCS-A 0487",]
rm(leases)

turbines <- st_read(dsn = "~/Downloads", 
                    layer = "SRW cod y3 turbines")
path2 <- st_read(dsn = "~/Downloads/SRW_cod2", 
                 layer = "SRW cod2")
path1 <- st_read(dsn = "~/Downloads/SRW_cod1", 
                 layer = "SRW cod1")

# bathyetry
bathy = fortify(getNOAA.bathy(-71.4, -70.7, 40.8, 41.3, resolution=1))
bathy$z[bathy$z >= 0] = 0 #
bathy$z = abs(bathy$z) # convert to absolute values so it plots and gradients correctly
blues_extended <- colorRampPalette(brewer.pal(9, "Blues"))(13)  # 20 colors

p = ggplot() + 
  geom_contour_filled(data = bathy, aes(x = x, y = y, z = z), 
                      show.legend = FALSE, alpha = 0.3) +
  scale_fill_manual(values = blues_extended) +
  geom_sf(data = REV, fill=NA, color="black") + 
  geom_sf(data = SRW, fill=NA, color="black") + 
  geom_sf(data = SFW[1,], fill=NA, color="black") +
  coord_sf(xlim = c(-71.35, -70.8), ylim = c(40.88, 41.1)) +
  labs(x="Longitude", y="Latitude") +
  theme(text = element_text(size=15))
p


p + 
  geom_point(data = turbines, aes(x=Longitude, y=Latitude, color="Turbines")) + 
  geom_sf(data = path1$geometry, aes(color="Path 1"), linewidth=1) +
  geom_sf(data = path2$geometry, aes(color="Path 2"), linewidth=1) +
  coord_sf(xlim = c(-71.35, -70.8), ylim = c(40.88, 41.1)) +
  labs(color = "Legend") +
  scale_color_manual(name = "Legend", 
                     values = c("Turbines" = "black",
                                "Path 1" = "magenta",
                                "Path 2" = "green4"))  
  
