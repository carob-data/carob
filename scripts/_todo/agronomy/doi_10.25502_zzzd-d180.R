# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# germination_class: crop_1_germination class (50-75%, 75-90%, >90%).
# yield_score, labour_score, weediness_score, pest_score, overall_score: farmer assessment scores (1-3, scale undefined).
# soil_fertility_farmer: farmer soil fertility rating (poor, moderate, fertile).
# soil_drainage_farmer: farmer drainage rating (good, moderate, poor).
# earlier_crop: crop two seasons before the trial (main_crop_before_last_season).
# soil_conservation: TRUE/FALSE from soil_conservation_structures Y/N.
# farm_area: whole-farm area (ha) converted from farm_size_acre.


carob_script <- function(path) {

"
N2Africa farm monitoring - Uganda, 2013, Season II Groundnut

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	One TSP plot records 1.38 kg (others are 0.38 kg); kept as recorded.
	gps_altitude values (3381-3517) lack a unit (implausible as metres for Oyam); omitted.
	Previous crop \"peas\" mapped to \"pea\" (may be pigeon pea in northern Uganda).
	Harvest date year typos on 3 farms (2 farms Jan 2013 before Sep 2013 planting; 1 farm Dec 2014 = 466 d); kept as recorded.
	Farmer assessment scores (1-3) have no scale legend in the files.
"

notes <- "
	N2Africa on-farm groundnut monitoring in Oyam district (Minakulu), Uganda, season 2013B (mapped to \"second\"); 60 farms x 4 plots (50 m2).
	Crop is groundnut (Serenut 5/6 varieties) and yield_part = \"pod\" (unshelled Y); TSP (19.23% P, 2% S, 14% Ca) and gypsum (19% S, 22% Ca) converted (\"o.5\" -> 0.5 kg).
	inoculant_used, chemicals_used, and organic fertilizer are all N/none; 3 weeding dates per farm; farm_size_acre * 0.4046863 -> farm_area (ha).
	GPS lat/lon are empty; Oyam/Minakulu coordinates (2.4167, 32.4500; geo_from_source = FALSE, geo_uncertainty = 15000 m; CKAN point unused) assigned.
	Missing: yield_moisture and irrigated are not reported.
	Not processed: a_family_composition.csv, a_inputs.csv (units blank), a_livestock.csv, a_technician.csv, b_conservation_structure.csv, g_treatments_*.csv.
	Not processed: Household fields and gps_altitude in a_general.csv, remarks in f_farmer_assessment.csv, empty columns in c_use_of_package_2/3 and b_info_site_2.
"

	uri <- "doi:10.25502/zzzd-d180"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;fertilizer_type",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0
	)

	f2 <- ff[basename(ff) == "a_general.csv"]
	f1 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f3 <- ff[basename(ff) == "c_use_of_package_3.csv"]
	f4 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f5 <- ff[basename(ff) == "e_harvest.csv"]
	f6 <- ff[basename(ff) == "b_info_site_2.csv"]
	f7 <- ff[basename(ff) == "b_info_site_1.csv"]
	f8 <- ff[basename(ff) == "f_farmer_assessment.csv"]

	r2 <- read.csv(f2, na.strings = c("", "NA"))
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	r8 <- read.csv(f8, na.strings = c("", "NA"))

	loc <- gsub("['\"]", "", trimws(r2$vilage))
	loc <- gsub("\\s+", " ", loc)
	loc[loc == ""] <- NA

	adm3 <- trimws(r2$sector_ward)
	adm3 <- gsub("(?i)\\s*parish$", "", adm3, perl = TRUE)
	adm3[adm3 == ""] <- NA

	d0 <- data.frame(
		trial_id = r2$farm_id,
		country = "Uganda",
		adm2 = "Oyam",
		adm3 = carobiner::fix_name(adm3, "title"),
		location = carobiner::fix_name(loc, "title"),
		latitude = 2.4167,
		longitude = 32.4500,
		geo_from_source = FALSE,
		geo_uncertainty = 15000,
		geo_source = "gazetteer",
		season = "second",
		farmer_gender = tolower(trimws(r2$gender_of_farmer)),
		farm_area = as.numeric(r2$farm_size_acre) * 0.4046863
	)
	d0$adm3[is.na(adm3)] <- NA
	d0$location[is.na(loc)] <- NA

	ft <- trimws(r1$min_fertilizer_type)
	amt <- tolower(trimws(r1$min_fertiliser_amount_kg))
	amt <- gsub("o\\.", "0.", amt)
	amt <- gsub("kg", "", amt)
	amt <- gsub(" ", "", amt)
	first_n <- as.numeric(sub("\\+.*", "", amt))
	second_n <- rep(NA_real_, length(amt))
	has2 <- grepl("\\+", amt, fixed = FALSE)
	second_n[has2] <- as.numeric(sub(".*\\+", "", amt[has2]))

	is_none <- tolower(ft) == "control"
	is_tsp <- ft == "TSP"
	is_gyp <- ft == "Gypsum"
	is_both <- grepl("TSP", ft) & grepl("Gypsum", ft)

	tsp_kg <- rep(0, nrow(r1))
	gyp_kg <- rep(0, nrow(r1))
	tsp_kg[is_tsp | is_both] <- first_n[is_tsp | is_both]
	gyp_kg[is_gyp] <- first_n[is_gyp]
	gyp_kg[is_both] <- second_n[is_both]

	fertilizer_type <- rep(NA_character_, nrow(r1))
	fertilizer_type[is_none] <- "none"
	fertilizer_type[is_tsp] <- "TSP"
	fertilizer_type[is_gyp] <- "gypsum"
	fertilizer_type[is_both] <- "TSP; gypsum"

	d1 <- data.frame(
		trial_id = r1$farm_id,
		plot_id = as.character(r1$plot_no),
		crop = "groundnut",
		variety = trimws(r1$variety),
		treatment = paste(trimws(r1$variety), fertilizer_type, sep = "; "),
		fertilizer_type = fertilizer_type,
		inoculated = FALSE,
		herbicide_used = FALSE,
		insecticide_used = FALSE,
		fungicide_used = FALSE,
		OM_used = FALSE,
		OM_type = "none",
		OM_amount = 0,
		tsp_kg = tsp_kg,
		gyp_kg = gyp_kg
	)

	d3 <- data.frame(
		trial_id = r3$farm_id,
		plot_id = as.character(r3$plot_no),
		row_spacing = as.numeric(r3$crop_1_spacing_row_to_row),
		plant_spacing = as.numeric(r3$crop_1_spacing_plant_to_plant),
		germination_class = trimws(r3$crop_1_germination)
	)

	ymd <- function(dd, mm, yyyy) {
		dd <- as.integer(dd)
		mm <- as.integer(mm)
		yyyy <- as.integer(yyyy)
		ok <- !is.na(yyyy) & yyyy > 1900 & !is.na(mm) & mm >= 1 & mm <= 12 & !is.na(dd) & dd >= 1 & dd <= 31
		out <- rep(NA_character_, length(yyyy))
		out[ok] <- sprintf("%04d-%02d-%02d", yyyy[ok], mm[ok], dd[ok])
		out
	}
	w1 <- ymd(r4$date_weeding_1_dd, r4$date_weeding_1_mm, r4$date_weeding_1_yyyy)
	w2 <- ymd(r4$date_weeding_2_dd, r4$date_weeding_2_mm, r4$date_weeding_2_yyyy)
	w3 <- ymd(r4$date_weeding_3_dd, r4$date_weeding_3_mm, r4$date_weeding_3_yyyy)
	d4 <- data.frame(
		trial_id = r4$farm_id,
		planting_date = ymd(r4$date_planting_dd, r4$date_planting_mm, r4$date_planting_yyyy),
		harvest_date = ymd(r4$date_harvest_dd, r4$date_harvest_mm, r4$date_harvest_yyyy),
		fertilizer_date = ymd(r4$date_min_fert_dd, r4$date_min_fert_mm, r4$date_min_fert_yyyy),
		weeding_times = 3L,
		weeding_dates = paste(w1, w2, w3, sep = "; ")
	)

	d5 <- data.frame(
		trial_id = r5$farm_id,
		plot_id = as.character(r5$plot_no),
		plot_area = as.numeric(r5$area_harvested_m2),
		weight_kg = as.numeric(r5$weight_kg)
	)

	map_prev <- function(x) {
		x <- trimws(tolower(x))
		x[x %in% c("bean", "beans")] <- "common bean"
		x[x %in% c("groundnut", "groundnuts", "gnut", "gnuts")] <- "groundnut"
		x[x %in% c("cowpea", "cowpeas")] <- "cowpea"
		x[x == "simsim"] <- "sesame"
		x[x == "fallow"] <- "none"
		x[x == "simsim/sorghum"] <- "sesame; sorghum"
		x[x == "cotton/beans"] <- "cotton; common bean"
		x[x == "peas"] <- "pea"
		x[x == ""] <- NA
		x
	}
	prev <- map_prev(r6$main_crop_last_season)
	bef <- map_prev(r6$main_crop_before_last_season)
	d6 <- data.frame(
		trial_id = r6$farm_id,
		previous_crop = prev,
		earlier_crop = bef
	)

	ten <- trimws(r7$owner_trial_plot)
	ten[ten == "Family land"] <- "family"
	ten[ten == "Hired land"] <- "hired"
	d7 <- data.frame(
		trial_id = r7$farm_id,
		land_tenure = ten,
		soil_fertility_farmer = tolower(trimws(r7$perception_soil_fertility_farmer)),
		soil_drainage_farmer = tolower(trimws(r7$soil_drainage)),
		soil_conservation = toupper(trimws(r7$soil_conservation_structures)) == "Y"
	)

	d8 <- data.frame(
		trial_id = r8$farm_id,
		plot_id = as.character(r8$plot_no),
		yield_score = as.integer(r8$yield),
		labour_score = as.integer(r8$labour),
		weediness_score = as.integer(r8$weediness),
		pest_score = as.integer(r8$pests_diseases),
		overall_score = as.integer(r8$overall)
	)

	d <- merge(d1, d5, by = c("trial_id", "plot_id"), all = TRUE)
	d <- merge(d, d3, by = c("trial_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d8, by = c("trial_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d0, by = "trial_id", all.x = TRUE)
	d <- merge(d, d4, by = "trial_id", all.x = TRUE)
	d <- merge(d, d6, by = "trial_id", all.x = TRUE)
	d <- merge(d, d7, by = "trial_id", all.x = TRUE)

	# kg product per plot -> kg nutrient / ha. Plot area is m2.
	per_ha <- 10000 / d$plot_area
	d$N_fertilizer <- 0
	d$K_fertilizer <- 0
	d$P_fertilizer <- d$tsp_kg * per_ha * 0.1923
	d$S_fertilizer <- d$tsp_kg * per_ha * 0.02 + d$gyp_kg * per_ha * 0.19
	d$Ca_fertilizer <- d$tsp_kg * per_ha * 0.14 + d$gyp_kg * per_ha * 0.22
	d$yield <- d$weight_kg / d$plot_area * 10000
	d$tsp_kg <- NULL
	d$gyp_kg <- NULL
	d$weight_kg <- NULL

	d$yield_part <- "pod"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$trial_id <- as.character(d$trial_id)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
