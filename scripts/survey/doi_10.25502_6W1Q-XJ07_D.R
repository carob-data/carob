# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"N2Africa is to contribute to increasing biological nitrogen fixation and
productivity of grain legumes among African smallholder farmers which will
contribute to enhancing soil fertility, improving household nutrition and
increasing income levels of smallholder farmers. As a vision of success,
N2Africa will build sustainable, long-term partnerships to enable African
smallholder farmers to benefit from symbiotic N2-fixation by grain legumes
through effective production technologies including inoculants and fertilizers
adapted to local settings. A strong national expertise in grain legume
production and N2-fixation research and development will be the legacy of the
project. This dataset covers the Tanzania baseline survey conducted in 2013
across four districts in the Northern Zone: Moshi Rural (Kilimanjaro),
Lushoto (Tanga), Arumeru (Arusha), and Hai (Kilimanjaro)."

notes <- "
	No GPS latitude/longitude in source data (altitude only); village coordinates assigned externally (geo_from_source = FALSE).
	Livestock counts from a_d_general_4.csv are stored in the long table (hhid, animal, heads).
	Non-numeric harvest entries ('100(rete)', '50 cofee', '200kg', '4000kg') cleaned explicitly; tomato row in 'CRETES' set to NA.
	Legume utilization weight_unit values '115' and '345' treated as kg; trailing 'S' in amount_for_sale stripped.
	Yield values <=0 or >150000 kg/ha set to NA as entry errors.
	Not processed: walking_distance_min in f_crop_production.csv (mixes minutes and km); a_d_general_3.csv, h_production_constraints_1-2.csv, j_nutrition_1-2.csv, k_information_accessk_information_access.csv (assets, constraints, nutrition, information access).
"

	uri <- "doi:10.25502/6W1Q-XJ07/D"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group,
		major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "N2Africa",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_completion = 100,
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-06-24",
		carob_effort = NA,
		design = NA
	)

	f1 <- ff[basename(ff) == "a_d_general_1.csv"]
	f2 <- ff[basename(ff) == "a_d_general_2.csv"]
	f3 <- ff[basename(ff) == "a_d_general_4.csv"]
	f4 <- ff[basename(ff) == "e_land_use_1.csv"]
	f5 <- ff[basename(ff) == "e_land_use_2.csv"]
	f6 <- ff[basename(ff) == "f_crop_production.csv"]
	f7 <- ff[basename(ff) == "g_legume_utilisation_1.csv"]
	f8 <- ff[basename(ff) == "g_legume_utilisation_2.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)
	r5 <- read.csv(f5)
	r6 <- read.csv(f6)
	r7 <- read.csv(f7)
	r8 <- read.csv(f8)

	# Standardize crop names to terminag vocabulary across all modules
	clean_crop_token <- function(x) {
		x <- trimws(tolower(as.character(x)))
		x <- gsub("\\s+", " ", x)
		x <- carobiner::replace_values(x,
			c("maze", "lyamungo maize", "beans", "bean", "cowpeas", "cow peas", "cow pea",
			  "pigeon peas", "pegion peas", "pegion pea", "pegeon pea", "pegeon peas", "pegeonpea", "pepeion pea", "pigeonpea",
			  "soya", "groundnuts", "ground nuts", "ground nut", "bambara nut", "bambaranati",
			  "green gram", "greengram", "greengrams", "green harm",
			  "sunflowes", "sanflower", "soughum", "soghum", "raice", "fingermillet",
			  "sweet potato", "sweet potatoes", "sseet potato",
			  "irish potato", "irish potatoes", "irishpotatoes", "potatoes", "pottato", "irish potato(red type)",
			  "tomatoes", "tomatto", "cabbaage", "onions", "yams", "yarms",
			  "pepper", "sweet pepper", "pili pili hoho", "hoho", "chill", "onex",
			  "vegetables", "vergetables", "small veges",
			  "fruits", "fruits(eg ovacado,sandarose0", "various", "trees",
			  "grasses", "grazing", "grazing area", "graizing", "majani ya malisho"),
			c("maize", "maize", "common bean", "common bean", "cowpea", "cowpea", "cowpea",
			  "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea",
			  "soybean", "groundnut", "groundnut", "groundnut", "bambara groundnut", "bambara groundnut",
			  "mung bean", "mung bean", "mung bean", "mung bean",
			  "sunflower", "sunflower", "sorghum", "sorghum", "rice", "finger millet",
			  "sweetpotato", "sweetpotato", "sweetpotato",
			  "potato", "potato", "potato", "potato", "potato", "potato",
			  "tomato", "tomato", "cabbage", "onion", "yam", "yam",
			  "bell pepper", "bell pepper", "chili pepper", "chili pepper", "chili pepper", "chili pepper",
			  "vegetable", "vegetable", "vegetable",
			  "fruit", "fruit", "fruit", "fruit",
			  "pasture", "pasture", "pasture", "pasture", "pasture"),
			must_have = FALSE
		)
		# Drop non-crop noise, season labels, and unresolvable typos
		drop <- c("", "na", "fallow", "main", "rains", "short", "legron pea",
			"trees+grasses for animals+potatoes", "v")
		x[x %in% drop] <- NA_character_
		x
	}

	split_crops <- function(s) {
		if (is.na(s) || !nzchar(trimws(s))) return(character(0))
		s <- tolower(trimws(as.character(s)))
		s <- gsub("\\s+", " ", s)
		s <- gsub("maize and beans|maize beans", "maize;common bean", s)
		s <- gsub("beans and sunflower", "common bean;sunflower", s)
		s <- gsub("/", ";", s)
		toks <- clean_crop_token(unlist(strsplit(s, ";")))
		unique(toks[!is.na(toks)])
	}

	# Household location and interview date
	dist_raw <- sub("/.*$", "", trimws(as.character(r1$action_site)))
	adm2 <- carobiner::fix_name(tolower(dist_raw), "title")
	adm1 <- carobiner::replace_values(adm2,
		c("Moshi Rural", "Hai", "Lushoto", "Arumeru"),
		c("Kilimanjaro", "Kilimanjaro", "Tanga", "Arusha")
	)

	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		country = "Tanzania",
		adm1 = adm1,
		adm2 = adm2,
		location_key = tolower(trimws(r1$village)),
		location = carobiner::fix_name(tolower(trimws(r1$village)), "title"),
		elevation = as.numeric(r1$gps_altitude),
		interview_date = sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd),
		survey_year = as.integer(r1$date_interview_yyyy),
		geo_from_source = FALSE
	)

	geocodes <- data.frame(
		location_key = c(
			"arisi", "ashira", "baga", "kiruweni", "kwembago", "kwemkwazu",
			"makiba", "kilimo makuyuni", "malibwi", "malula", "mbaaseni",
			"mbuguni", "mungushi", "ngu'ni", "rundugai", "tindigani"
		),
		longitude = c(
			37.5141, 37.5093, 38.4167, 37.4850, 38.2806, 37.4800,
			36.8950, 37.5500, 38.2833, 37.0234, 37.2100,
			36.9186, 37.1308, 37.2000, 37.1942, 37.1950
		),
		latitude = c(
			-3.2775, -3.2820, -4.7833, -3.3900, -4.7851, -3.3950,
			-3.5300, -3.3500, -4.7667, -3.3742, -3.5650,
			-3.5452, -3.3092, -3.3800, -3.4153, -3.5700
		)
	)
	d1 <- merge(d1, geocodes, by = "location_key", all.x = TRUE)
	d1$location_key <- NULL

	# Household demographics
	d2 <- data.frame(
		hhid = as.character(r2$farm_id),
		sex = carobiner::replace_values(trimws(r2$sex_farmer), c("M", "F", ""), c("male", "female", NA_character_), must_have = FALSE),
		age = as.numeric(r2$age_farmer),
		is_head = trimws(r2$farmer_head_hh) == "Y",
		hh_size = as.numeric(r2$total_number_hh),
		hh_adult_women = as.numeric(r2$females_17_35) + as.numeric(r2$females_36_60),
		hh_adult_men = as.numeric(r2$males_17_35) + as.numeric(r2$males_36_60),
		hh_child_18 = as.numeric(r2$children_0_16),
		hh_elders = as.numeric(r2$females_over_60) + as.numeric(r2$males_over_60),
		education = trimws(tolower(r2$highest_education_hh)),
		hired_labour = trimws(r2$hired_labour_outside_hh) == "Y"
	)
	d2$education[d2$education %in% c("", "none")] <- NA_character_
	d2$hh_size[!is.na(d2$hh_size) & (d2$hh_size > 50 | d2$hh_size < 0)] <- NA_real_

	# Livestock herd counts in long table (avoids duplicating crop rows)
	dlong <- data.frame(
		hhid = as.character(r3$farm_id),
		animal = trimws(tolower(r3$livestock_type)),
		heads = as.numeric(r3$livestock_number)
	)
	dlong$animal <- carobiner::replace_values(dlong$animal,
		c("goats", "pigs", "ducks", "rabbits", ""),
		c("goat", "pig", "duck", "rabbit", NA_character_),
		must_have = FALSE
	)
	dlong <- dlong[!is.na(dlong$animal), ]

	# Total farm area
	d4 <- data.frame(
		hhid = as.character(r4$farm_id),
		farmland = ifelse(!is.na(r4$total_area_ha) & r4$total_area_ha > 0, as.numeric(r4$total_area_ha), NA_real_)
	)

	# Crop rotation across 4 seasons
	rot_per_row <- apply(r5[, c("season_2012a", "season_2012b", "season_2013a", "season_2013b")], 1, function(row) {
		toks <- unique(unlist(lapply(row, split_crops)))
		if (length(toks) == 0) NA_character_ else paste(toks, collapse = ";")
	})
	d5 <- data.frame(hhid = as.character(r5$farm_id), crop_rotation = rot_per_row)
	d5 <- d5[!is.na(d5$crop_rotation), ]
	d5 <- aggregate(crop_rotation ~ hhid, data = d5, FUN = function(x) {
		toks <- unique(unlist(strsplit(x, ";")))
		paste(toks, collapse = ";")
	})

	# Field-level crop production (f_crop_production.csv)
	f_ha <- as.numeric(r6$size_ha)
	f_m2 <- as.numeric(r6$size_m2)
	fsize <- ifelse(!is.na(f_ha) & f_ha > 0, f_ha, ifelse(!is.na(f_m2) & f_m2 > 0, f_m2 / 10000, NA_real_))

	# Clean known non-numeric harvest strings explicitly before coercion
	h_raw <- trimws(as.character(r6$harvest_amount))
	h_raw <- gsub("(kg|kgs|\\(rete\\)|cofee.*)$", "", h_raw, ignore.case = TRUE)
	h_raw <- trimws(h_raw)
	h_raw[h_raw == ""] <- NA_character_
	harv_kg <- as.numeric(h_raw)
	# Row with weight_unit == "CRETES" (tomato crates, unknown kg weight) left NA
	harv_kg[toupper(trimws(r6$weight_unit)) == "CRETES"] <- NA_real_

	# Primary crop and intercrops per field
	crop_mat <- r6[, c("crop_1", "crop_2", "crop_3", "crop_4")]
	crop_list <- apply(crop_mat, 1, function(row) unique(unlist(lapply(row, split_crops))))
	primary_crop <- sapply(crop_list, function(x) if (length(x) >= 1) x[1] else NA_character_)
	inter_crop <- sapply(crop_list, function(x) if (length(x) > 1) paste(x[-1], collapse = ";") else NA_character_)

	# Standardize fertilizer_type (Minjingu -> Phosphate rock, SO4 -> DAS, booster -> unknown)
	ft <- trimws(tolower(as.character(r6$min_fert_type)))
	ft[ft %in% c("", "none", "not used", "n")] <- NA_character_
	ft <- carobiner::replace_values(ft,
		c("dap", "urea", "can", "npk", "mpk", "minjingu",
		  "dap urea", "dap/urea", "urea/dap",
		  "minjingu/urea", "urea minjingu", "urea/minjingu",
		  "dap/minjingu", "npk/minjungu",
		  "npk/urea", "urea/npk", "npk/dap", "dap/npk",
		  "urea/can", "dap/so4",
		  "minjingu/urea/npk/dap.",
		  "npk mixture with organic",
		  "booster", "busta/urea", "urea/booster", "urea/boosier", "urea/boosier/dap"),
		c("DAP", "urea", "CAN", "NPK", "NPK", "Phosphate rock",
		  "DAP;urea", "DAP;urea", "DAP;urea",
		  "Phosphate rock;urea", "Phosphate rock;urea", "Phosphate rock;urea",
		  "DAP;Phosphate rock", "NPK;Phosphate rock",
		  "NPK;urea", "NPK;urea", "NPK;DAP", "NPK;DAP",
		  "CAN;urea", "DAP;DAS",
		  "Phosphate rock;urea;NPK;DAP",
		  "NPK",
		  "unknown", "urea", "urea", "urea", "DAP;urea"),
		must_have = FALSE
	)

	d6 <- data.frame(
		hhid = as.character(r6$farm_id),
		field_id = as.character(r6$field),
		crop = primary_crop,
		intercrops = inter_crop,
		field_size = fsize,
		yield = ifelse(!is.na(harv_kg) & !is.na(fsize) & fsize > 0, harv_kg / fsize, NA_real_),
		fertilizer_type = ft,
		OM_used = trimws(r6$organic_input_applied) == "Y",
		inoculated = trimws(r6$inoculant_applied) == "Y"
	)
	d6 <- d6[!is.na(d6$crop), ]
	d6$yield[!is.na(d6$yield) & (d6$yield <= 0 | d6$yield > 150000)] <- NA_real_

	# Legume utilization and sales (g_legume_utilisation_1.csv)
	sale_raw <- trimws(as.character(r7$amount_for_sale))
	# Strip trailing 'S' suffix present in source kg amounts
	sale_raw <- sub("S$", "", sale_raw)
	sale_raw[sale_raw == ""] <- NA_character_
	d7 <- data.frame(
		hhid = as.character(r7$farm_id),
		crop = clean_crop_token(r7$crop),
		leg_prod_kg = ifelse(!is.na(r7$total_production_farm) & r7$total_production_farm > 0, as.numeric(r7$total_production_farm), NA_real_),
		crop_amount_sold = as.numeric(sale_raw)
	)
	d7 <- d7[!is.na(d7$crop), ]
	d7 <- aggregate(
		cbind(leg_prod_kg, crop_amount_sold) ~ hhid + crop,
		data = d7,
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE),
		na.action = na.pass
	)

	# Legume residue management (g_legume_utilisation_2.csv)
	mgmt <- tolower(trimws(r8$haulm_use))
	res_mgmt <- rep(NA_character_, length(mgmt))
	res_mgmt[grepl("feed|feeds|animal|livestock|zero grazing", mgmt)] <- "fed to livestock"
	res_mgmt[grepl("incorporat|incooperat|incoperat|incooprat", mgmt)] <- "incorporated"
	res_mgmt[grepl("burn|burned", mgmt)] <- "burned"
	res_mgmt[grepl("sale|sell", mgmt)] <- "sold"
	res_mgmt[grepl("donate|give|friend|neighbour", mgmt)] <- "given away"
	res_mgmt[grepl("feed.*incorporat|incorporat.*feed", mgmt)] <- "fed to livestock; incorporated"

	d8 <- data.frame(
		hhid = as.character(r8$farm_id),
		crop = clean_crop_token(r8$legume_type),
		previous_crop_residue_management = res_mgmt
	)
	d8 <- d8[!is.na(d8$crop) & !is.na(d8$previous_crop_residue_management), ]
	d8 <- aggregate(
		previous_crop_residue_management ~ hhid + crop,
		data = d8,
		FUN = function(x) paste(unique(x), collapse = "; ")
	)

	# Assemble field-level table with household and legume utilization attributes
	d <- merge(d6, d7, by = c("hhid", "crop"), all = TRUE)
	d <- merge(d, d8, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)

	# Compute marketable yield and fallback legume yield using household total area for that crop
	crop_ha <- aggregate(field_size ~ hhid + crop, data = d, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)
	names(crop_ha)[3] <- "crop_ha"
	d <- merge(d, crop_ha, by = c("hhid", "crop"), all.x = TRUE)
	ok_cha <- !is.na(d$crop_ha) & d$crop_ha > 0
	fb <- is.na(d$yield) & !is.na(d$leg_prod_kg) & ok_cha
	d$yield[fb] <- d$leg_prod_kg[fb] / d$crop_ha[fb]
	d$yield_marketable <- ifelse(!is.na(d$crop_amount_sold) & ok_cha, d$crop_amount_sold / d$crop_ha, NA_real_)
	d$yield[!is.na(d$yield) & (d$yield <= 0 | d$yield > 150000)] <- NA_real_
	d$leg_prod_kg <- d$crop_ha <- NULL

	d$trial_id <- ifelse(!is.na(d$field_id), paste0(d$hhid, "_", d$field_id), d$hhid)
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("maize", "sorghum", "rice", "millet", "finger millet")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "cowpea", "pigeon pea", "soybean", "groundnut", "bambara groundnut", "chickpea", "mung bean", "sunflower", "cotton", "coffee")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop == "onion"] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "tea")] <- "leaves"
	d$yield_part[d$crop %in% c("tomato", "bell pepper", "chili pepper", "banana", "fruit")] <- "fruit"
	d$yield_part[d$crop == "pasture"] <- "aboveground biomass"
	d$yield_isfresh <- TRUE

	d <- unique(d)

	carobiner::write_files(path, meta, d, long = dlong, notes = notes)
}
