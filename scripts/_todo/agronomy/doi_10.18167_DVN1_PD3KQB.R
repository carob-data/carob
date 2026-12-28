# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tree_species: species of the parkland tree
# tree_height: height of the parkland tree (m)
# tree_crown_radius: crown radius of the parkland tree (m)
# tree_distance: distance between the plot and the trunk of the tree (m)
# SLA: specific leaf area (cm2/g)
# boll_density: number of cotton bolls (bolls/ha)
# boll_weight: mean weight of a cotton boll (g)
# ginning_outturn: lint as percentage of the seed cotton (%)
# fiber_SCI: spinning consistency index
# fiber_micronaire: micronaire
# fiber_length: fiber length (mm)
# fiber_strength: fiber strength (g/tex)
# fiber_elongation: elongation of the fiber at breaking (%)


carob_script <- function(path) {

"
Assessing the impact of agroforestry trees species on microclimate, fiber quality, maize and cotton productivity in the north Cameroon

This dataset describes how different tree species (monospecific vs. mixed) influence microclimate regulation, soil properties, crop productivity, and fiber quality. It includes microclimatic, agronomic, and fiber quality data collected under and outside the tree canopy across different parkland models. This dataset is part of the [DeSIRA INNOVACC](https://capacity4dev.europa.eu/info/innovacc-cameroun_en) Project.
"

issues <- "
	The fertilizer is not reported. The variable 'fertilisation_levels' has codes that are not explained (1 and 2; Djidde, Djidde1 and Langui).
	The sowing and harvest dates of the 2023 maize at Djiddé and Langui are not reported.
	Total biomass of the 2023 maize (Djiddé, Langui) was not used: values are in t/ha, and the grain is more than 70% of it in many plots.
	SPAD at 60 and 90 days is from the column names; the data dictionaries in the crop files have these two swapped.
	The depth of the soil samples for mineral nitrogen is not reported.
"

notes <- "
	On-farm plots at 0.5, 2.5 and 5 times the crown radius (r) from the trunk of a parkland tree; block_id identifies the tree.
	Djiddé and Langui had maize in 2023 and cotton in 2024; Bamé had cotton in 2023 and maize in 2024, on the same plots.
	The emergence date of 21 cotton plots at Bamé is before the sowing date, and was removed.
	One cotton plot at Bamé had no bolls, and a yield of zero.
	The fiber quality file of Bamé has other plot numbers than the crop files; it was linked by tree and position.
	Tree 28 at Bamé has position 5r twice in the fiber quality file; the first one was changed to 0.5r.
	Weather dates of September 2025 at Langui were changed to 2024, as given in the column 'year'.
	Sensor data are for two or three days per tree and season, under (0.5r) and outside (5r or 2.5r) the canopy.
	NOT PROCESSED: numbers of leaves, internodes and fruiting branches, secondary fiber quality variables, presence of rain.
"

	uri <- "doi:10.18167/DVN1/PD3KQB"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD;CIFOR-ICRAF;UDS",
		publication = NA,
		project = "DeSIRA INNOVACC",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "tree_species;tree_distance",
		response_vars = "yield;plant_height;SPAD;fiber_length",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 85
	)

	# the file has extension "tar" but it is a RAR archive, so that untar() may not work
	# (and carobiner does not include it in ff)
	f1 <- file.path(dirname(ff[basename(ff) == "README.txt"]), "agroforestry_data.tar")
	dest <- file.path(tempdir(), "PD3KQB")
	archive::archive_extract(f1, dest)
	pfa <- file.path(dest, "agroforestry_data", "data_raw", "Faidherbia_albida_dominated_parkland")
	pmx <- file.path(dest, "agroforestry_data", "data_raw", "Mixed_species_parkland")

	# "fa" is Faidherbia parkland (Djiddé and Langui), "mx" is mixed species parkland (Bamé)
	fa_maize <- carobiner::read.excel(file.path(pfa, "data_maize.xlsx"), sheet=2)
	fa_cotton <- carobiner::read.excel(file.path(pfa, "data_cotton.xlsx"), sheet=2)
	fa_fiber <- carobiner::read.excel(file.path(pfa, "fiber_quality.xlsx"), sheet=2)
	fa_nitro <- carobiner::read.excel(file.path(pfa, "soil_nutrient.xlsx"), sheet=2)
	fa_water <- carobiner::read.excel(file.path(pfa, "soil_water.xlsx"), sheet=2)
	fa_trees <- carobiner::read.excel(file.path(pfa, "trees_characteristics.xlsx"))
	fa_temp <- carobiner::read.excel(file.path(pfa, "microclimate.xlsx"), sheet="temperature_and_humidity")
	fa_srad <- carobiner::read.excel(file.path(pfa, "microclimate.xlsx"), sheet="solar_radiation")
	mx_maize <- carobiner::read.excel(file.path(pmx, "data_maize.xlsx"), sheet=2)
	mx_cotton <- carobiner::read.excel(file.path(pmx, "data_cotton.xlsx"), sheet=2, na=c("", "na", "NA"))
	mx_fiber <- carobiner::read.excel(file.path(pmx, "Fiber_quality.xlsx"), sheet=2)
	mx_nitro <- carobiner::read.excel(file.path(pmx, "soil_nutrient.xlsx"), sheet=2)
	mx_water <- carobiner::read.excel(file.path(pmx, "soil_water.xlsx"), sheet=2)
	mx_trees <- carobiner::read.excel(file.path(pmx, "trees_characteristics.xlsx"))
	mx_temp <- carobiner::read.excel(file.path(pmx, "microclimate.xlsx"), sheet="temperature_and_humidity")
	mx_srad <- carobiner::read.excel(file.path(pmx, "microclimate.xlsx"), sheet="solor_radiation")

	# the last three rows only have dates
	fa_cotton <- fa_cotton[!is.na(fa_cotton$plot_number), ]

	mx_cotton$locality <- mx_maize$locality <- mx_fiber$locality <- mx_nitro$locality <- "Bame"
	mx_water$locality <- mx_trees$locality <- mx_temp$locality <- mx_srad$locality <- "Bame"

	d1 <- data.frame(
		location = fa_maize$locality,
		plot_number = fa_maize$plot_number,
		tree_number = fa_maize$tree_number,
		position = fa_maize$plot_position,
		tree_species = "Faidherbia albida",
		year = 2023,
		crop = "maize",
		planting_date = "2023",
		yield = fa_maize$yield_kg_ha,
		seed_weight = fa_maize$weight_1000_grains_g,
		SLA = fa_maize$SLA_cm2_g,
		height_90 = fa_maize$height_90days_cm,
		SPAD_60 = fa_maize$SPAD_60,
		SPAD_90 = fa_maize$SPAD_90
	)

	d2 <- data.frame(
		location = fa_cotton$locality,
		plot_number = fa_cotton$plot_number,
		tree_number = fa_cotton$tree_number,
		position = fa_cotton$plot_position,
		tree_species = "Faidherbia albida",
		year = 2024,
		crop = "cotton",
		previous_crop = "maize",
		planting_date = as.character(as.Date(fa_cotton$sowing_date)),
		flowering_date = as.character(as.Date(fa_cotton$flowering_date)),
		maturity_date = as.character(as.Date(fa_cotton$maturity_date)),
		yield = fa_cotton$yield_kg_ha,
		# from plants/m2
		plant_density = fa_cotton$Density_at_harvest * 10000,
		# from bolls/m2
		boll_density = fa_cotton[["Number_of_bolls_boll/m²"]] * 10000,
		boll_weight = fa_cotton$mean_weight_pod_g,
		ginning_outturn = fa_cotton[["Ginning_yield_%"]],
		SLA = fa_cotton$SLA_cm2_g,
		height_60 = fa_cotton$height_60days_cm,
		height_90 = fa_cotton$height_cm_90_cotton,
		SPAD_60 = fa_cotton$SPAD_60,
		SPAD_90 = fa_cotton$SPAD_90
	)

	d3 <- data.frame(
		location = mx_cotton$locality,
		plot_number = mx_cotton$plot_number,
		tree_number = mx_cotton$tree_number,
		position = mx_cotton$plot_position,
		tree_species = mx_cotton$tree_species,
		tree_distance = mx_cotton$plot_distance_from_tree_m,
		year = 2023,
		crop = "cotton",
		planting_date = as.character(as.Date(mx_cotton$sowing_date)),
		emergence_date = as.character(as.Date(mx_cotton$emergence_date)),
		flowering_date = as.character(as.Date(mx_cotton$flowering_date)),
		maturity_date = as.character(as.Date(mx_cotton$maturity_date)),
		yield = mx_cotton$yield_kg_ha,
		# from bolls/m2
		boll_density = mx_cotton[["Number_of_bolls_boll/m²"]] * 10000,
		boll_weight = mx_cotton$mean_weight_pod_g,
		ginning_outturn = mx_cotton[["Ginning_yield_%"]],
		SLA = mx_cotton$SLA_cm2_g,
		height_60 = mx_cotton$height_60days_cm,
		height_90 = mx_cotton$height_90days_cm,
		SPAD_60 = mx_cotton$SPAD_60,
		SPAD_90 = mx_cotton$SPAD_90
	)
	d3$emergence_date[d3$emergence_date < d3$planting_date] <- NA

	d4 <- data.frame(
		location = mx_maize$locality,
		plot_number = mx_maize$plot_number,
		tree_number = mx_maize$tree_number,
		position = mx_maize$plot_position,
		tree_species = mx_maize$tree_species,
		tree_distance = mx_cotton$plot_distance_from_tree_m[match(mx_maize$plot_number, mx_cotton$plot_number)],
		year = 2024,
		crop = "maize",
		previous_crop = "cotton",
		planting_date = as.character(as.Date(mx_maize$sowing_date)),
		flowering_date = as.character(as.Date(mx_maize$flowering_date)),
		maturity_date = as.character(as.Date(mx_maize$maturity_date)),
		yield = mx_maize$yield_kg_ha,
		dmy_total = mx_maize$total_biomass_kg_ha,
		seed_weight = mx_maize$weight_1000_grains_g,
		SLA = mx_maize$SLA_cm2_g,
		height_60 = mx_maize$height_60days_cm,
		height_90 = mx_maize$height_90days_cm,
		SPAD_60 = mx_maize$SPAD_60,
		SPAD_90 = mx_maize$SPAD_90
	)

	d <- carobiner::bindr(d1, d2, d3, d4)

	trees <- data.frame(
		location = c(fa_trees$locality, mx_trees$locality),
		tree_number = c(fa_trees$tree_number, mx_trees$tree_number),
		tree_height = c(fa_trees$tree_hight_m, mx_trees$tree_height_m),
		tree_crown_radius = c(fa_trees$tree_radius_m, mx_trees$tree_radius_m)
	)
	d <- merge(d, trees, by=c("location", "tree_number"), all.x=TRUE)
	# the plots at Djiddé and Langui are at a fixed number of crown radii
	i <- is.na(d$tree_distance)
	d$tree_distance[i] <- as.numeric(gsub("r", "", d$position[i])) * d$tree_crown_radius[i]

	nitro <- data.frame(
		location = c(fa_nitro$locality, mx_nitro$locality),
		year = c(fa_nitro$year, mx_nitro$year),
		plot_number = c(fa_nitro$plot_number, mx_nitro$plot_number),
		soil_NH4 = c(fa_nitro$Ammonium_nitrogen_mg_kg, mx_nitro$ammonium_nitrogen_mg_kg),
		soil_NO3 = c(fa_nitro$Nitrate_nitrogen_mg_kg, mx_nitro$nitrate_nitrogen_mg_kg)
	)
	d <- merge(d, nitro, by=c("location", "year", "plot_number"), all.x=TRUE)

	# the first of the three plots of tree 28 is at 0.5r
	mx_fiber$Position[mx_fiber$plot_number == 53] <- "0.5r"
	fiber <- data.frame(
		location = c(gsub("é", "e", fa_fiber$Locality), mx_fiber$locality),
		crop = "cotton",
		tree_number = c(fa_fiber$tree_number, mx_fiber$tree_number),
		position = c(fa_fiber$plot_position, mx_fiber$Position),
		fiber_SCI = c(fa_fiber$SCI, mx_fiber$SCI),
		fiber_micronaire = c(fa_fiber$Micronnaire, mx_fiber$Micronnaire),
		fiber_length = c(fa_fiber$lenght_mm, mx_fiber$longueur_mm),
		fiber_strength = c(fa_fiber$SF_g_text, mx_fiber$SF_g_text),
		fiber_elongation = c(fa_fiber[["elongation_of_the_fiber_%"]], mx_fiber[["elongation_of_the_fiber_%"]])
	)
	d <- merge(d, fiber, by=c("location", "crop", "tree_number", "position"), all.x=TRUE)

	# from metadata/site_description.csv
	site <- data.frame(
		loc = c("Langui", "Djidde", "Bame"),
		location = c("Langui", "Djiddé", "Bamé"),
		longitude = c(13 + 6/60, 13 + 39/60, 13 + 35/60),
		latitude = c(9 + 8/60, 9 + 21/60, 9 + 4/60),
		elevation = c(190, 190, 252),
		tree_density = c(30, 33, 20),
		soil_type = c("Lixisol", "Luvisol", "Lixisol"),
		soil_texture = c("loamy sand", "sandy loam", "loamy sand")
	)

	names(d)[names(d) == "location"] <- "loc"
	d <- merge(d, site, by="loc", all.x=TRUE)
	d <- d[order(d$loc, d$year, d$plot_number), ]

	d$country <- "Cameroon"
	d$adm1 <- "Nord"
	d$adm2 <- "Bénoué"
	d$geo_from_source <- TRUE
	# coordinates are in whole minutes
	d$geo_uncertainty <- 1500
	d$trial_id <- paste(d$loc, d$year, sep="_")
	d$block_id <- paste(d$loc, d$tree_number, sep="_")
	d$plot_id <- paste(d$loc, d$plot_number, sep="_")
	d$record_id <- 1:nrow(d)
	d$treatment <- paste(d$tree_species, d$position)
	d$crop_rotation <- "maize;cotton"
	d$yield_part <- ifelse(d$crop == "maize", "grain", "bolls")
	# adjusted to 12% moisture, for maize
	d$yield_moisture <- ifelse(d$crop == "maize", 12, NA)
	d$yield_isfresh <- TRUE
	d$irrigated <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	growth <- data.frame(
		record_id = rep(d$record_id, 2),
		DAP = rep(c(60L, 90L), each=nrow(d)),
		plant_height = c(d$height_60, d$height_90),
		SPAD = c(d$SPAD_60, d$SPAD_90)
	)
	growth <- growth[!(is.na(growth$plant_height) & is.na(growth$SPAD)), ]

	months <- c("Jully"="2024-07", "august"="2024-08", "september"="2024-09", "october"="2024-10")
	water <- data.frame(
		plot_id = paste(c(fa_water$locality, mx_water$locality), c(fa_water$plot_number, mx_water$plot_number), sep="_"),
		date = c(months[fa_water$month], as.character(as.Date(mx_water$date))),
		depth_top = c(fa_water$soil_layer, mx_water$soil_layer) - 20,
		depth_bottom = c(fa_water$soil_layer, mx_water$soil_layer),
		# percentage of the available water capacity
		soil_WHC_sat = c(fa_water[["Soil_water_%AWC"]], mx_water[["soil_water_%AWC"]])
	)
	water <- merge(water, d[d$year == 2024, c("plot_id", "record_id")], by="plot_id")
	water$plot_id <- NULL
	long <- carobiner::bindr(growth, water)

	temp <- data.frame(
		loc = c(fa_temp$locality, mx_temp$locality),
		tree_number = c(fa_temp$tree_number, mx_temp$tree_number),
		position = c(fa_temp$plot_position, mx_temp$plot_position),
		date = c(as.character(as.Date(fa_temp$date)), as.character(as.Date(mx_temp$date))),
		tmin = c(fa_temp$t_min, mx_temp$t_min),
		tmax = c(fa_temp$t_max, mx_temp$t_max),
		temp = c(fa_temp$t_mean, mx_temp$t_mean),
		rhmn = c(fa_temp$h_min, mx_temp$h_min),
		rhmx = c(fa_temp$h_max, mx_temp$h_max),
		rhum = c(fa_temp$h_mean, mx_temp$h_mean)
	)
	temp$date <- gsub("2025", "2024", temp$date)

	srad <- data.frame(
		loc = c(fa_srad$locality, mx_srad$locality),
		tree_number = c(fa_srad$tree_number, mx_srad$tree_number),
		position = c(fa_srad$plot_position, mx_srad$plot_position),
		date = c(as.character(as.Date(fa_srad$date)), as.character(as.Date(mx_srad$date))),
		# from MJ/m2/day
		srad = c(fa_srad$srad, mx_srad$srad) * 1000
	)
	# tree 18 at Djiddé has two records for the same day
	srad <- aggregate(srad ~ loc + tree_number + position + date, srad, mean)

	wth <- merge(temp, srad, by=c("loc", "tree_number", "position", "date"), all=TRUE)
	wth <- merge(wth, site[, c("loc", "location", "longitude", "latitude", "elevation")], by="loc")
	wth$station_id <- paste(wth$loc, wth$tree_number, wth$position, sep="_")
	wth$country <- "Cameroon"
	wth$geo_from_source <- TRUE
	wth$loc <- wth$tree_number <- wth$position <- NULL

	d$loc <- d$year <- d$plot_number <- d$tree_number <- d$position <- NULL
	d$height_60 <- d$height_90 <- d$SPAD_60 <- d$SPAD_90 <- NULL

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
