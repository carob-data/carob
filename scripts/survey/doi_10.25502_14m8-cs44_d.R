# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Title: N2Africa farm monitoring - Malawi, 2011 - 2012

Description: N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	FM_MAL052_2012 plot 3 reports 11 kg TSP on 100 m2 (1100 kg/ha), likely a typo for 1 kg; kept.
	Four farms report harvest dates 28-44 days after planting; kept as reported.
"

notes <- "
	Raw gps_longitude and gps_latitude are swapped and latitude lacks its minus sign; swapped and negated.
	Source GPS is rounded to 0.1 deg (~11 km), placing three border farms slightly across the Zambia/Mozambique border.
	FM_MAL054_2012 raw latitude 4.2 corrected to -14.2 (Dedza); 15 missing GPS filled from village or district medians (geo_from_source = FALSE).
	Year typos in planting_date (2012-12 -> 2011-12, 2011-01 -> 2012-01) and DD/MM swap in FM_MAL202_2012 harvest_date fixed.
	Mineral fertilizer label 0.972916667 is Excel time 23:21:00, decoded as 23:21:0+4S (NPS).
	Elemental fertilizer rates calculated from product weight per plot_area using standard Malawi grades; N/P/K left NA for NPK; urea and unknown.
	Thirteen e_harvest rows without matching package/crop records in c_use_of_package_2 and 7 households without plot records were excluded.
	Not processed: a_inputs.csv (farm input purchases with unstated quantity units), a_livestock.csv (household livestock counts), c_use_of_package_3.csv (inoculant storage/handling), f_treatments.csv and g_farmer_assessment.csv (qualitative farmer evaluations).
"

	uri <- "doi:10.25502/14m8-cs44/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project = "N2Africa",
		publication = NA,
		data_organization = "IITA;ICRAF;WUR",
		carob_contributor = "Rachel Mukami",
		carob_date = "2022-09-26",
		carob_effort = NA,
		carob_completion = 85,
		data_type = "survey",
		response_vars = "yield",
		treatment_vars = "none"
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "a_family_composition.csv"]
	f3 <- ff[basename(ff) == "b_info_site_1.csv"]
	f4 <- ff[basename(ff) == "b_info_site_2.csv"]
	f5 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f6 <- ff[basename(ff) == "c_use_of_package_2.csv"]
	f7 <- ff[basename(ff) == "c_use_of_package_4.csv"]
	f8 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f9 <- ff[basename(ff) == "e_harvest.csv"]

	# Household general info, demographics, and coordinates
	r1 <- read.csv(f1)
	# Household family composition (counts by age/sex)
	r2 <- read.csv(f2)
	# Site landscape, drainage, and farmer soil-fertility perception
	r3 <- read.csv(f3)
	# Previous season crop history
	r4 <- read.csv(f4)
	# Monitored plot size (m2)
	r5 <- read.csv(f5)
	# Plot-level crop, variety, inoculant, organic and mineral fertilizer inputs
	r6 <- read.csv(f6)
	# Plot-level planting row and plant spacing (cm)
	r7 <- read.csv(f7)
	# Farm-level planting and harvest calendar dates
	r8 <- read.csv(f8)
	# Plot-level harvested area, grain weight, and shelling status
	r9 <- read.csv(f9)

	# Household general table (gps_longitude and gps_latitude are swapped in source and latitude is positive)
	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		country = trimws(r1$country),
		adm1 = carobiner::fix_name(trimws(r1$district), "title"),
		adm2 = carobiner::fix_name(trimws(r1$sector_ward), "title"),
		location = carobiner::fix_name(trimws(r1$vilage), "title"),
		latitude = -as.numeric(r1$gps_longitude),
		longitude = as.numeric(r1$gps_latitude),
		elevation = as.numeric(r1$gps_altitude),
		sex = tolower(trimws(r1$gender_of_farmer)),
		age = ifelse(r1$age > 0, as.numeric(r1$age), NA_real_),
		is_head = ifelse(r1$interviewee_head_household == "Y", TRUE,
			ifelse(r1$interviewee_head_household == "N", FALSE, NA)),
		education = trimws(r1$highest_education_household),
		farmland = ifelse(r1$farm_size > 0, as.numeric(r1$farm_size), NA_real_)
	)

	d1$adm1[d1$adm1 == ""] <- NA
	d1$adm2[d1$adm2 == ""] <- NA
	d1$location[d1$location == ""] <- NA
	d1$sex[d1$sex == ""] <- NA
	d1$education[d1$education %in% c("", "37/M/HUSBAND")] <- NA
	d1$adm1 <- carobiner::replace_values(d1$adm1, c("Dedaza", "Mnchinji"), c("Dedza", "Mchinji"))
	d1$location <- carobiner::replace_values(d1$location, "Mtupira", "Ntupira")
	# FM_MAL249_2012 has blank district and village Mtupira (Ntupira in Dowa)
	d1$adm1[is.na(d1$adm1) & d1$location == "Ntupira"] <- "Dowa"
	# FM_MAL054_2012 (Dedza, Linthipe EPA, Gome) recorded 4.2 instead of 14.2
	d1$latitude[d1$hhid == "FM_MAL054_2012"] <- -14.2

	d1$geo_from_source <- !is.na(d1$latitude) & !is.na(d1$longitude)
	# Fill missing coordinates from other farms in the same village, then district medians
	vlat <- ave(d1$latitude, d1$location, FUN = function(x) if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE))
	vlon <- ave(d1$longitude, d1$location, FUN = function(x) if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE))
	i <- is.na(d1$latitude) & !is.na(d1$location) & !is.na(vlat)
	d1$latitude[i] <- vlat[i]
	j <- is.na(d1$longitude) & !is.na(d1$location) & !is.na(vlon)
	d1$longitude[j] <- vlon[j]

	dlat <- ave(d1$latitude, d1$adm1, FUN = function(x) if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE))
	dlon <- ave(d1$longitude, d1$adm1, FUN = function(x) if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE))
	i <- is.na(d1$latitude) & !is.na(d1$adm1) & !is.na(dlat)
	d1$latitude[i] <- dlat[i]
	j <- is.na(d1$longitude) & !is.na(d1$adm1) & !is.na(dlon)
	d1$longitude[j] <- dlon[j]

	# Household size from family composition
	hh_cnt <- rowSums(r2[, grep("^no_", names(r2))], na.rm = TRUE)
	d2 <- data.frame(
		hhid = as.character(r2$farm_id),
		hh_size = ifelse(hh_cnt > 0, hh_cnt, NA_real_)
	)

	# Site characteristics
	d3 <- data.frame(
		hhid = as.character(r3$farm_id),
		landscape_position = tolower(trimws(r3$location_plot_landscape)),
		soil_drainage = carobiner::replace_values(
			tolower(trimws(r3$soil_drainage)),
			c("", "good", "moderate", "poor"),
			c(NA, "well drained", "moderately well drained", "poorly drained")
		),
		soil_quality = tolower(trimws(r3$perception_soil_fertility_farmer))
	)
	d3$landscape_position[d3$landscape_position == ""] <- NA
	d3$soil_quality[d3$soil_quality == ""] <- NA

	# Previous crop
	pc <- tolower(trimws(r4$main_crop_last_season))
	pc <- carobiner::replace_values(pc,
		c("", "beans", "fallow", "farrow", "groundnuts", "irish potato", "local maize",
		  "maize, groundnuts", "maize, soybean", "pegion pea", "soya", "soybeans",
		  "soybean, groundnuts", "sweet potato", "sweet potatoes", "sweetpotao",
		  "sweetpotatoes", "swetpotato"),
		c(NA, "common bean", "none", "none", "groundnut", "potato", "maize",
		  "maize; groundnut", "maize; soybean", "pigeon pea", "soybean", "soybean",
		  "soybean; groundnut", "sweetpotato", "sweetpotato", "sweetpotato",
		  "sweetpotato", "sweetpotato")
	)
	d4 <- data.frame(
		hhid = as.character(r4$farm_id),
		previous_crop = pc
	)

	# Plot size (m2); values of 0 or 10 (10m side) fall back to harvested area below
	d5 <- data.frame(
		hhid = as.character(r5$farm_id),
		raw_plot_size = ifelse(r5$plot_size >= 50, as.numeric(r5$plot_size), NA_real_)
	)

	# Plot-level crop and inputs
	crop_raw <- tolower(trimws(r6$crop_1))
	ft_raw <- trimws(r6$mineral_fert_type)
	ft <- rep(NA_character_, length(ft_raw))
	ft[grepl("TSP", ft_raw, ignore.case = TRUE)] <- "TSP"
	ft[grepl("phosphate", ft_raw, ignore.case = TRUE)] <- "SSP"
	ft[grepl("D[- ]?Comp|Super D", ft_raw, ignore.case = TRUE)] <- "D-compound"
	ft[grepl("S-Compound", ft_raw, ignore.case = TRUE)] <- "S-compound"
	ft[grepl("Sympal", ft_raw, ignore.case = TRUE)] <- "sympal"
	# 0.972916667 is Excel time 23:21:00 -> Malawi 23:21:0+4S (NPS)
	ft[grepl("23:21:0|0\\.972916667", ft_raw)] <- "NPS"
	ft[ft_raw == "UREA"] <- "urea"
	ft[ft_raw == "NPK,UREA"] <- "NPK; urea"
	ft[ft_raw == "Fertilizer"] <- "unknown"
	ft[tolower(ft_raw) %in% c("no", "non", "none", "noon")] <- "none"
	ft[is.na(ft) & r6$mineral_fert_amount > 0] <- "unknown"
	ft[is.na(ft) & r6$mineral_fert_amount == 0] <- "none"

	om_raw <- tolower(trimws(r6$organic_fert_type))
	om_type <- rep(NA_character_, length(om_raw))
	om_type[om_raw %in% c("animal dung", "animal manure")] <- "animal dung"
	om_type[om_raw %in% c("compost", "compost manure")] <- "compost"
	om_type[om_raw == "compost, animal manure"] <- "compost; animal dung"
	om_type[om_raw %in% c("farm yard", "farmyard")] <- "farmyard manure"
	om_used <- !is.na(om_type) | r6$organic_fert_amount > 0
	om_type[om_used & is.na(om_type)] <- "unknown"

	d6 <- data.frame(
		hhid = as.character(r6$farm_id),
		plot_id = as.character(r6$plot_no),
		crop = carobiner::replace_values(crop_raw, c("bush bean", "sweet potato"), c("common bean", "sweetpotato")),
		variety_type = ifelse(crop_raw == "bush bean", "bush bean", NA_character_),
		variety = trimws(r6$variety_1),
		inoculated = ifelse(r6$inoculant_used == "Y", TRUE,
			ifelse(r6$inoculant_used == "N", FALSE, NA)),
		OM_used = om_used,
		OM_type = om_type,
		raw_OM_kg = ifelse(om_used & r6$organic_fert_amount > 0, as.numeric(r6$organic_fert_amount), NA_real_),
		fertilizer_used = ft != "none" | r6$mineral_fert_amount > 0,
		fertilizer_type = ft,
		raw_fert_kg = as.numeric(r6$mineral_fert_amount)
	)
	d6$variety[d6$variety == ""] <- NA

	# Planting spacing (cm)
	d7 <- data.frame(
		hhid = as.character(r7$farm_id),
		plot_id = as.character(r7$plot_no),
		row_spacing = ifelse(r7$crop_1_spacing_row_to_row > 0, as.numeric(r7$crop_1_spacing_row_to_row), NA_real_),
		plant_spacing = ifelse(r7$crop_1_spacing_plant_to_plant > 0, as.numeric(r7$crop_1_spacing_plant_to_plant), NA_real_)
	)

	# Build ISO date strings from separate yyyy, mm, dd columns (0 indicates missing component)
	mk_date <- function(y, m, day) {
		out <- rep(NA_character_, length(y))
		ok <- !is.na(y) & y > 0 & !is.na(m) & m > 0
		has_d <- ok & !is.na(day) & day > 0
		out[has_d] <- sprintf("%04d-%02d-%02d", y[has_d], m[has_d], day[has_d])
		out[ok & !has_d] <- sprintf("%04d-%02d", y[ok & !has_d], m[ok & !has_d])
		out
	}
	# Season is 2011/2012 (Nov-Dec 2011 and Jan-Feb 2012 planting; Mar-Jun 2012 harvest)
	py <- r8$date_planting_yyyy
	py[py == 2012 & r8$date_planting_mm == 12] <- 2011
	py[py == 2011 & r8$date_planting_mm == 1] <- 2012
	hm <- r8$date_harvest_mm
	hd <- r8$date_harvest_dd
	# FM_MAL202_2012 harvested 2012-11-05 (planted 2011-11-22): DD/MM swap -> 2012-05-11
	k <- r8$farm_id == "FM_MAL202_2012"
	hm[k] <- 5
	hd[k] <- 11

	d8 <- data.frame(
		hhid = as.character(r8$farm_id),
		planting_date = mk_date(py, r8$date_planting_mm, r8$date_planting_dd),
		harvest_date = mk_date(r8$date_harvest_yyyy, hm, hd)
	)

	# Harvest data
	d9 <- data.frame(
		hhid = as.character(r9$farm_id),
		plot_id = as.character(r9$plot_no),
		harv_area_m2 = ifelse(r9$crop_1_area_harvested > 0, as.numeric(r9$crop_1_area_harvested), NA_real_),
		raw_grain_kg = as.numeric(r9$crop_1_weight_grain),
		unshelled = trimws(r9$crop_1_grain_unshelled)
	)

	# Assemble plot-level and household-level tables
	d <- merge(d6, d7, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d8, by = "hhid", all.x = TRUE)

	# Plot area (m2) for normalizing per-plot fertilizer/OM applications
	d$plot_area <- ifelse(!is.na(d$raw_plot_size), d$raw_plot_size, d$harv_area_m2)
	d$yield <- 10000 * d$raw_grain_kg / d$harv_area_m2
	d$yield_part <- ifelse(d$crop == "sweetpotato", "roots",
		ifelse(d$unshelled == "Y", "pod", "seed"))
	d$yield_part[is.na(d$yield_part)] <- "seed"
	d$yield_isfresh <- NA

	# Fertilizer and OM amounts (kg/ha); elemental rates using standard Malawi grades
	d$fertilizer_amount <- 10000 * d$raw_fert_kg / d$plot_area
	d$fertilizer_amount[d$fertilizer_type == "none"] <- 0
	d$OM_amount <- 10000 * d$raw_OM_kg / d$plot_area

	# Nutrient fractions: urea (46-0-0), NPS 23:21:0+4S (23% N, 21% P2O5, 4% S),
	# D-compound (8% N, 18% P2O5, 15% K2O, 6% S), S-compound (6% N, 18% P2O5, 6% K2O, 9% S),
	# sympal (0% N, 23% P2O5, 15% K2O, 4% S), SSP (8.74% P, 12% S), TSP (19.23% P, 2% S)
	nf <- c(none = 0, urea = 0.46, NPS = 0.23, "D-compound" = 0.08, "S-compound" = 0.06, sympal = 0, SSP = 0, TSP = 0)
	pf <- c(none = 0, urea = 0, NPS = 0.21 / 2.29, "D-compound" = 0.18 / 2.29, "S-compound" = 0.18 / 2.29,
		sympal = 0.23 / 2.29, SSP = 0.0874, TSP = 0.1923)
	kf <- c(none = 0, urea = 0, NPS = 0, "D-compound" = 0.15 / 1.2051, "S-compound" = 0.06 / 1.2051,
		sympal = 0.15 / 1.2051, SSP = 0, TSP = 0)
	sf <- c(none = 0, urea = 0, NPS = 0.04, "D-compound" = 0.06, "S-compound" = 0.09,
		sympal = 0.04, SSP = 0.12, TSP = 0.02)

	d$N_fertilizer <- d$fertilizer_amount * unname(nf[d$fertilizer_type])
	d$P_fertilizer <- d$fertilizer_amount * unname(pf[d$fertilizer_type])
	d$K_fertilizer <- d$fertilizer_amount * unname(kf[d$fertilizer_type])
	d$S_fertilizer <- d$fertilizer_amount * unname(sf[d$fertilizer_type])

	d$raw_plot_size <- d$harv_area_m2 <- d$raw_grain_kg <- d$unshelled <- NULL
	d$raw_OM_kg <- d$raw_fert_kg <- NULL

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
