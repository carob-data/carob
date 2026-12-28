# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# OM_type: "digestate" (of biogas production), "wood chips"


carob_script <- function(path) {

"
Yields and field management data of two adjacent field trials with different inputs of organic materials at the Thünen Institute of Organic Farming in North Germany

The dataset contains yields and field management data of two adjacent randomised block trials from 2019 to 2021 at fixed plot locations at the research station of the Thünen-Institute of Organic Farming in North Germany. Different techniques to enrich soil organic matter where applied in field beans, oats and silage maize (trial CF1) or in spring wheat, oats and silage maize (trial CF4). Both field trials followed spring wheat. In trial CF 1 undersown clover grass and harvest residues were incorporated or not. In trial CF4 different organic materials were applied to the soil before cultivation and seeding in spring. This dataset is part of the database compiled as an outcome of Work Area 1 in project OrganicYieldsUP. Variable definitions can be found here: https://doi.org/10.5281/zenodo.15276082
"

issues <- "
	Weed biomass of 2021 is the same as in 2020 for the four plots without undersown crops, and is exactly 400 kg/ha in the four plots where these were removed.
	One and three t/ha of plant material were applied on 2019-01-01 to the plots with undersown crops; it is not clear what this was. It was not used.
	The variety is not reported.
"

notes <- "
	Two organic field trials at the same station: CF1 with undersown grass and clover, and CF4 with organic materials.
	Yield, crop residue, and weed biomass are oven-dry.
	Champost (used mushroom compost) is included as compost.
	N_organic is the applied amount times the N content; it agrees with the N given in the comments of the authors.
	OM_amount is the sum of the solid materials and slurry (assumed to weigh 1 t per m3).
	Slurry was applied to all treatments (not in CF4 in 2019).
	Treatment CF4_5 had a seed treatment that is not described, and no additional organic matter.
	Weed biomass includes the undersown crops where these were present; it was only measured in CF1.
	The weather station (Lübeck-Blankensee) is 15 km from the field.
	NOT PROCESSED: weather_data_monthly_tbl (the daily data were used).
"

	uri <- "doi:10.5281/zenodo.15631936"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=5, minor=NA,
		data_organization = "THU",
		publication = NA,
		project = "OrganicYieldsUP",
		design = "randomized complete block design, four replicates",
		data_type = "experiment",
		treatment_vars = "OM_type;OM_amount;cover_crop",
		response_vars = "yield;dmy_residue;dmy_weeds",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "TI_TI-SOC-Enrichment_2025_06_13.sqlite"]
	con <- DBI::dbConnect(RSQLite::SQLite(), f)
	r1 <- DBI::dbReadTable(con, "harvest_view")
	r2 <- DBI::dbReadTable(con, "farm_operation_fertilisation_tbl")
	r3 <- DBI::dbReadTable(con, "farm_operation_seedingplanting_tbl")
	r4 <- DBI::dbReadTable(con, "farm_operation_harvest_tbl")
	r5 <- DBI::dbReadTable(con, "farm_operation_tillage_tbl")
	r6 <- DBI::dbReadTable(con, "plot_soil_measurement_view")
	r7 <- DBI::dbReadTable(con, "weeds_view")
	r8 <- DBI::dbReadTable(con, "weather_data_daily_tbl")
	DBI::dbDisconnect(con)

	crops <- c("Broad and field beans"="faba bean", "Spring wheat"="wheat", "Oats"="oats", "Silage maize"="silage maize")
	key <- paste(r1$fk_treatment_id, r1$year)

	# planting of the main crop
	r3 <- r3[r3$crop != "Grass-clover mixture", ]
	i <- match(key, paste(r3$fk_treatment_id, r3$year))
	j <- match(key, paste(r4$fk_treatment_id, r4$year))
	silage <- r1$crop_species == "Silage maize"

	d <- data.frame(
		trial_id = paste(sub("TI_SOC_Enrichment_", "CF", r1$fk_study_id), r1$year, sep="_"),
		plot_id = r1$pk_spatial_design_id,
		rep = as.integer(r1$block),
		treatment = trimws(r1$unique_treatment_description),
		crop = crops[r1$crop_species],
		previous_crop = crops[r3$precrop_species[i]],
		planting_date = r3$operation_date[i],
		harvest_date = r4$operation_date[j],
		# from t/ha
		yield = r1$yield_biomass * 1000,
		yield_part = ifelse(silage, "aboveground biomass", ifelse(r1$crop_species == "Broad and field beans", "seed", "grain")),
		yield_moisture = 0,
		dmy_residue = r1$residue_biomass * 1000,
		fertilizer_used = FALSE,
		N_fertilizer = 0,
		P_fertilizer = 0,
		K_fertilizer = 0,
		country = "Germany",
		adm1 = "Schleswig-Holstein",
		location = "Trenthorst",
		latitude = 53.786,
		longitude = 10.517,
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 2000,
		soil_texture = "sandy loam",
		soil_type = "Haplic Luvisol",
		land_prep_method = "tillage",
		irrigated = FALSE,
		on_farm = FALSE,
		is_survey = FALSE
	)
	d$treatment[d$treatment == "other treatment"] <- "seed treatment"

	x <- aggregate(cbind(date=r5$operation_date), list(key=paste(r5$fk_treatment_id, r5$year)), function(x) paste(sort(unique(x)), collapse=";"))
	d$land_prep_date <- x$date[match(key, x$key)]

	# organic matter; plant material has no N content
	r2 <- r2[r2$fertiliser_agent != "plant_material", ]
	r2 <- r2[order(r2$operation_date), ]
	om <- c(pig="liquid manure", cattle="liquid manure", Cattle="liquid manure", mushroom="compost",
		biogas_digestate="digestate", "other (see comments)"="wood chips")
	r2$OM_type <- om[r2$fertiliser_agent]
	r2$N <- r2$fertiliser_quantity * r2$n_total_content
	k <- list(key=paste(r2$fk_treatment_id, r2$year))
	x <- aggregate(r2[, c("fertiliser_quantity", "N")], k, sum)
	y <- aggregate(r2[, c("OM_type", "operation_date")], k, function(x) paste(unique(x), collapse=";"))

	i <- match(key, x$key)
	d$OM_used <- !is.na(i)
	d$OM_type <- ifelse(d$OM_used, y$OM_type[i], "none")
	d$OM_date <- y$operation_date[i]
	# from t/ha
	d$OM_amount <- ifelse(d$OM_used, x$fertiliser_quantity[i] * 1000, 0)
	d$N_organic <- ifelse(d$OM_used, x$N[i], 0)

	d$cover_crop_used <- d$treatment %in% c("undersown crops removed", "undersown crops incorporated")
	d$cover_crop <- ifelse(d$cover_crop_used, "rye grass;white clover", "none")

	i <- match(paste(r1$pk_spatial_design_id, r1$year), paste(r7$pk_spatial_design_id, r7$year))
	d$dmy_weeds <- r7$total_weed_biomass[i]
	d$record_id <- 1:nrow(d)

	# soil of the plots in 2019, and of the field
	soil1 <- data.frame(
		plot_id = r6$pk_spatial_design_id,
		date = as.character(r6$year),
		depth_top = r6$soil_layer_uper_limit,
		depth_bottom = r6$soil_layer_lower_limit,
		soil_SOC = r6$soil_organic_carbon,
		# from %
		soil_N_total = r6$soil_total_nitrogen * 10000
	)
	soil2 <- data.frame(
		trial_id = c("CF1_2019", "CF4_2019"),
		depth_top = 0,
		depth_bottom = 30,
		soil_clay = 13,
		soil_silt = 32,
		soil_sand = 55,
		soil_SOC = c(1.3, 1.6),
		soil_P = 54,
		soil_pH_CaCl2 = 6.2
	)
	long <- carobiner::bindr(soil1, soil2)

	wth <- data.frame(
		station_name = r8$name_weather_station,
		date = r8$weather_date,
		temp = r8$temp_mean,
		tmin = r8$temp_min,
		tmax = r8$temp_max,
		prec = r8$daily_precipitation,
		rhum = r8$humidity_mean,
		wspd = r8$daily_mean_wind_speed,
		country = "Germany",
		adm1 = "Schleswig-Holstein",
		location = "Trenthorst",
		latitude = 53.786,
		longitude = 10.517,
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 2000
	)

	# calcium acetate lactate
	var_meta <- data.frame(variable = "soil_P", method = "CAL")

	carobiner::write_files(path, meta, d, long=long, wth=wth, var_meta=var_meta, issues=issues, notes=notes)
}
