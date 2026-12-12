# Copy this file to config.R and edit the paths. config.R is not committed.
#
# The survey files are the 2022–23 Mozambique DHS. Register and download them
# from https://dhsprogram.com. Do not commit the microdata or the GPS file.
#
#   MZKR81FL.SAV   Children's recode (KR)
#   MZHR81FL.SAV   Household recode (HR)
#   MZPR81FL.SAV   Household member recode (PR)
#   MZGE81FL.shp   GPS coordinates of the enumeration areas

DHS_KR <- "path/to/MZKR81FL.SAV"
DHS_HR <- "path/to/MZHR81FL.SAV"
DHS_PR <- "path/to/MZPR81FL.SAV"
DHS_GPS <- "path/to/MZGE81FL.shp"

# Polygon layer used to draw Figure 2 and to build the prediction grid.
# The published map uses a Mozambique admin-2 layer in longitude/latitude
# (WGS 84). If this file is missing, the script downloads the Natural Earth
# 1:50m country boundary, which changes only the outline, not the model.
BOUNDARY_SHP <- "path/to/mozambique_admin.shp"

# Directory for tables and figures, relative to the repository root
# unless an absolute path is given.
OUTPUT_DIR <- "output"

# Resolution of the map grid. 200 matches the published figure and is slow,
# because the joint probability is predicted at every cell inside the country.
MAP_GRID_N <- 200

# Set FALSE to fit the model and write the tables without drawing Figure 2.
RUN_MAPS <- TRUE
