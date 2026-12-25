# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_production: household production of the crop (kg)
# soil_quality_relative: soil fertility of the trial field, relative to other fields of the farmer
# storm_severity: how severe was the damage from storms and hail?
# farm_income_perc: part of the household income that comes from crops and livestock (%)
# wealth_class: wealth category of the household
# food_shortage_months: months in which the household struggles to get sufficient food

## NEW VALUES
# fertilizer_type: PK

carob_script <- function(path) {

"
N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. This dataset covers an N2Africa diagnostic trial (control/PK/NPK/SYMPAL fertilizer treatments on common bean) in northern Tanzania (Lushoto and Moshi Rural districts), 2014 season II, together with household demographics, livestock composition, and farm production context.
"

issues <- "
	This is an on-farm fertilizer trial on 10 farms, with a small farm survey.
	The grade of the NPK (2.5 kg/plot) and the composition of the PK (0.87 kg/plot) fertilizer are not given.
	The grain weight of plot 1 of FB_DIAG_TZ_TL003 (10.7 kg) is higher than the pod weight (7.9 kg).
	The part of the biomass that was weighed is not clear. It is named 'husks, stover, residues'.
	The unit of the production of the main crops is 'kg' in the data, but 'kg_per_ha' in the variable name.
"

notes <- "
	The records with is_survey=FALSE are the trial plots. The others are the main crops of the farm.
	density_1_plot is the number of plants per plot (50 x 20 cm, 2 plants per hole). It was used to compute the plot area.
	Fertilizer rates are based on the plot area, and yields on the harvested area.
	The treatment name was used for the type and amount of fertilizer.
	For FB_DIAG_TZ_TM015 there are 2 kg of Sympal for all plots; that is an error.
	No yield was recorded for four farms, because of severe drought.
	The years of the dates are not in production.csv. They are 2014 for October to December, and 2015 for January and February.
	The coordinates are rounded to 0.1 degree and the latitudes were positive in the source.
	Livestock numbers are in the long table.
	NOT PROCESSED
	production.csv: areas, crops and inputs of the other fields of the farm; opinions about the treatments
	labour_income_and_assets.csv: household assets
"

	uri <- "doi:10.25502/f46k-yh57"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group,
		major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "N2Africa",
		data_type = "on-farm experiment",
		treatment_vars = "fertilizer_type;fertilizer_amount",
		response_vars = "yield",
		carob_completion = 90,
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-07-14",
		carob_effort = 3,
		carob_LLM = "Claude Opus 5.6",
		design = NA
	)

	f1 <- ff[basename(ff) == "general.csv"]
	f2 <- ff[basename(ff) == "land_crops_and_livestock.csv"]
	f3 <- ff[basename(ff) == "experiment.csv"]
	f4 <- ff[basename(ff) == "production.csv"]
	f5 <- ff[basename(ff) == "labour_income_and_assets.csv"]
	f6 <- ff[basename(ff) == "nutrition.csv"]

	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	r6 <- read.csv(f6, na.strings = c("", "NA"), colClasses = "character")

	# the year depends on the month; these are the short rains of 2014
	get_date <- function(dd, mm) {
		m <- match(gsub("desember", "december", tolower(mm)), tolower(month.name))
		out <- sprintf("%04d-%02d", ifelse(m > 9, 2014, 2015), m)
		out <- ifelse(is.na(dd), out, sprintf("%s-%02d", out, dd))
		ifelse(is.na(m), NA, out)
	}

	# general.csv: farm and farmer
	district <- tolower(r1$district)
	hh <- r1[, grep("^no_(fe)?males", names(r1))]
	hh_size <- rowSums(hh, na.rm = TRUE)
	hh[is.na(hh)] <- 0
	hh[hh_size == 0, ] <- NA
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Tanzania",
		# the farm id has TL for Lushoto and TM for Moshi
		adm1 = ifelse(grepl("_TL", r1$farm_id), "Tanga", "Kilimanjaro"),
		adm2 = ifelse(grepl("_TL", r1$farm_id), "Lushoto", "Moshi Rural"),
		adm3 = carobiner::fix_name(r1$sector_ward, "title"),
		location = r1$village,
		latitude = -r1$gps_latitude_hh.decimal_degrees,
		longitude = r1$gps_longitude_hh.decimal_degrees,
		elevation = ifelse(is.na(r1$gps_altitude_field.m), r1$gps_altitude_hh.m, r1$gps_altitude_field.m),
		geo_from_source = !is.na(r1$gps_latitude_hh.decimal_degrees),
		geo_uncertainty = 8000,
		geo_source = NA_character_,
		interview_date = get_date(r1$date_hhsurvey_dd.days, r1$date_hhsurvey_mm.months),
		sex = carobiner::replace_values(tolower(r1$gender_of_farmer), c("m", "f"), c("male", "female")),
		age = r1$age_of_farmer.years,
		hh_adult_women = hh$no_females_17_35_yrs + hh$no_females_36_60_yrs,
		hh_adult_men = hh$no_males_17_35_yrs + hh$no_males_36_60_yrs,
		hh_child_18 = hh$no_females_0_16_yrs + hh$no_males_0_16_yrs,
		hh_elders = hh$no_females_over_60_yrs + hh$no_males_over_60_yrs,
		hh_size = rowSums(hh),
		education = ifelse(!is.na(r1$education_hh_head_yrs_secondary), "secondary", ifelse(!is.na(r1$education_hh_head_yrs_primary), "primary", NA))
	)
	# two farms in Lushoto have a longitude, but no latitude
	i <- is.na(d1$latitude)
	d1$latitude[i] <- -4.8
	d1$longitude[i] <- r1$gps_longitude_field[i]
	d1$geo_uncertainty[i] <- 20000
	d1$geo_source[i] <- "longitude from the source, latitude of the other farms in Lushoto"

	# land_crops_and_livestock.csv
	d2 <- data.frame(
		hhid = r2$farm_id,
		farmland = r2$farm_size * 0.4046863
	)
	animals <- data.frame(
		cattle = r2$no_cattle, sheep = r2$no_sheep, goat = r2$no_goats,
		pig = r2$no_pigs, poultry = r2$no_poutry,
		dog = ifelse(r2$spec_livestock_other1 == "dogs", r2$no_livestock_other1, NA),
		duck = ifelse(r2$spec_livestock_other2 == "ducks", r2$no_livestock_other2, NA)
	)
	dlong <- data.frame(
		hhid = rep(r2$farm_id, ncol(animals)),
		animal = rep(names(animals), each = nrow(animals)),
		heads = unlist(animals)
	)
	dlong <- dlong[!is.na(dlong$heads), ]
	rownames(dlong) <- NULL

	# the main crops of the farm
	ds <- lapply(1:3, \(i) {
		data.frame(
			hhid = r2$farm_id,
			crop = tolower(r2[[paste0("main_crop_", i)]]),
			crop_production = r2[[paste0("yield_main_crop_", i)]],
			cropland_used = r2[[paste0("area_main_crop_", i)]] * 0.4046863
		)
	})
	ds <- do.call(rbind, ds)
	ds <- ds[!is.na(ds$crop), ]
	ds$yield <- ds$crop_production / ds$cropland_used
	ds$variety_type <- ifelse(ds$crop == "bush bean", "bush", NA)
	ds$crop <- carobiner::replace_values(ds$crop,
		c("potatoes", "fruits", "bush bean", "beans", "carrots", "vegetables"),
		c("potato", "fruit", "common bean", "common bean", "carrot", "vegetable"), must_have = FALSE)
	ds$yield_part <- carobiner::replace_values(ds$crop,
		c("maize", "potato", "fruit", "common bean", "cabbage", "groundnut", "sunflower", "carrot", "vegetable"),
		c("grain", "tubers", "fruit", "seed", "leaves", "seed", "seed", "roots", "leaves"))
	ds$is_survey <- TRUE
	ds$trial_id <- ds$hhid

	# labour_income_and_assets.csv and nutrition.csv
	crops <- r5$proportion_income_from_crops.percentage
	stock <- r5$proportion_income_from_livestock.percentage
	d5 <- data.frame(
		hhid = r5$farm_id,
		hired_labour = !grepl("^4", r5$hired_labour),
		farm_income_perc = ifelse(is.na(crops) & is.na(stock), NA, rowSums(cbind(crops, stock), na.rm = TRUE)),
		wealth_class = tolower(r5$estimated_wealth)
	)
	d5$hired_labour[is.na(r5$hired_labour)] <- NA
	m <- r6[, paste0("not_enough_food_month_", 1:12)]
	d6 <- data.frame(
		hhid = r6$farm_id,
		food_shortage_months = apply(m, 1, \(x) paste(month.name[!is.na(x)], collapse = ";"))
	)
	d6$food_shortage_months[d6$food_shortage_months == ""] <- NA

	# experiment.csv: trial plots
	de <- lapply(1:4, \(p) {
		v <- names(r3)
		get_var <- function(pattern) r3[[grep(paste0(pattern, ".*crop_1_plot_", p, "(\\.|$)"), v)]]
		data.frame(
			hhid = r3$farm_id,
			plot_id = as.character(p),
			treatment = r3[[paste0("name_treatment_", p)]],
			germination_class = r3[[paste0("germination_crop_1_treatment_", p)]],
			insecticide_used = tolower(r3[[paste0("chemical_y_n_plot_", p)]]) == "y",
			plants = r3[[paste0("density_1_plot_", p)]],
			harvest_area = get_var("^width_of_harvested") * get_var("^depth_of_harvested"),
			grain = get_var("^grain_weight"),
			residue = get_var("^above_ground_biomass")
		)
	})
	de <- do.call(rbind, de)
	# the plant number is the same for all plots of a farm
	i <- match(de$hhid, r3$farm_id)
	de$plants <- r3$density_1_plot_1[i]
	# 0.5 x 0.2 m with two plants
	de$plot_area <- de$plants * 0.05
	de$yield <- 10000 * de$grain / de$harvest_area
	de$yield_part <- ifelse(is.na(de$yield), NA, "seed")
	de$yield_isfresh <- ifelse(is.na(de$yield), NA, TRUE)
	de$fwy_residue <- 10000 * de$residue / de$harvest_area
	kg <- c(control = 0, npk = 2.5, pk = 0.87, sympal = 2)
	ftype <- c(control = "none", npk = "NPK", pk = "PK", sympal = "sympal")
	de$fertilizer_type <- unname(ftype[de$treatment])
	de$fertilizer_used <- de$treatment != "control"
	de$fertilizer_amount <- unname(kg[de$treatment]) * 10000 / de$plot_area
	# sympal is 0-23-15 with 4 % S
	sympal <- ifelse(de$treatment %in% c("control", "sympal"), de$fertilizer_amount, NA)
	de$N_fertilizer <- ifelse(de$treatment == "npk", NA, 0)
	de$P_fertilizer <- sympal * 0.23 / 2.29
	de$K_fertilizer <- sympal * 0.15 / 1.2051
	de$S_fertilizer <- sympal * 0.04
	de$crop <- "common bean"
	de$variety_type <- "bush"
	de$variety <- ifelse(is.na(r3$experimental_treatments_variety_crop_1[i]), NA, "Lyamungo 90")
	de$inoculated <- FALSE
	de$insecticide_product <- ifelse(de$insecticide_used, "pirimiphos-methyl", "none")
	de$plant_density <- 200000
	de$row_spacing <- 50
	de$plant_spacing <- 20
	de$plants <- de$harvest_area <- de$grain <- de$residue <- NULL
	de$is_survey <- FALSE
	de$trial_id <- paste0(de$hhid, "_trial")

	# production.csv: management and stresses of the trial
	crop_names <- function(x) {
		x <- tolower(x)
		x[grepl("bean", x)] <- "common bean"
		x[x == "potatoes"] <- "potato"
		x[x == "vegetables"] <- "vegetable"
		x
	}
	pc <- cbind(crop_names(r4$crop_1_previous_season), crop_names(r4$crop_2_previous_season), crop_names(r4$crop_3_previous_season))
	pc <- apply(pc, 1, \(x) paste(unique(x[!is.na(x)]), collapse = ";"))
	pc[pc == ""] <- NA
	d4 <- data.frame(
		hhid = r4$farm_id,
		planting_date = get_date(r4$date_of_planting_dd, r4$date_of_planting_mm),
		fertilizer_date = get_date(r4$date_of_mineral_fertiliser_application_dd, r4$date_of_mineral_fertiliser_application_mm),
		OM_date = get_date(r4$date_of_organic_manure_application_dd, r4$date_of_organic_manure_application_mm),
		land_prep_date = get_date(r4$date_of_land_preparation_dd, r4$date_of_land_preparation_mm),
		flowering_date = get_date(r4$X50pct_flowering_dd, r4$X50pct_flowering_mm),
		maturity_date = get_date(r4$X50pct_maturity_dd, r4$X50pct_maturity_mm),
		harvest_date = get_date(r1$date_harvest_dd_technician_1, r1$date_harvest_mm_technician_1)[match(r4$farm_id, r1$farm_id)],
		previous_crop = pc,
		land_tenure = carobiner::replace_values(tolower(r4$ownership_of_n2africa_field), c("famil land", "local gvt onership"), c("family land", "local government"), must_have = FALSE),
		soil_quality = tolower(r4$farmer_perception_of_soil_fertility_in_n2africa_field),
		soil_quality_relative = gsub("the ", "", tolower(r4$relative_fertility_n2africa_field)),
		# "up to 0.5" m, but the values are in cm
		soil_depth = rowMeans(r4[, grep("^soil_depth", names(r4))]),
		drought_stress = tolower(r4$severity_drought),
		waterlogging_severity = r4$severity_water_logging,
		storm_severity = r4$severity_storm_hail,
		pest_severity = r4$severity_pests,
		pest_species = carobiner::replace_values(trimws(r4$type_of_pest),
			c("aphids", "bean beetles", "flower beetles", "flower beetle per bean flies"),
			c("aphid", "bean beetle", "flower beetle", "flower beetle;bean fly"), must_have = FALSE),
		disease_severity = r4$severity_disease,
		disease = carobiner::replace_values(r4$type_of_disease, c("bean moasic", "angular leafspot", "bean mosaic"), c("bean common mosaic virus", "angular leaf spot", "bean common mosaic virus"), must_have = FALSE),
		weed_severity = r4$severity_weeds
	)
	w1 <- get_date(r4$date_of_1st_weeding_dd, r4$date_of_1st_weeding_mm)
	w2 <- get_date(r4$date_of_2nd_weeding_dd, r4$date_of_2nd_weeding_mm)
	d4$weeding_dates <- ifelse(is.na(w2), w1, paste0(w1, ";", w2))
	d4$weeding_times <- ifelse(is.na(w2), 1L, 2L)
	de <- merge(de, d4, by = "hhid", all.x = TRUE)
	de$fertilizer_date[!de$fertilizer_used] <- NA
	de$OM_used <- !is.na(de$OM_date)

	d <- carobiner::bindr(de, ds)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)

	d$survey_year <- ifelse(d$is_survey, 2014L, NA)
	d$on_farm <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
