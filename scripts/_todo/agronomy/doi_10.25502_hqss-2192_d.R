# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
N2Africa farm monitoring - Ghana, 2012

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	Unresolved whether mineral_fert_amount applies to harvested subplot (~20 m2 -> ~221 kg P/ha) or farm plot_size (~150 m2 -> ~30 kg P/ha); harvested area used.
	Eight grain weights exceed 100 kg (up to 2694 kg), giving implausible yields; kept as recorded.
	39 of 318 farms lack GPS coordinates (left NA); district spellings are not reconciled to GADM.
"

notes <- "
	N2Africa on-farm cowpea, soybean, and groundnut monitoring in northern Ghana, 2012.
	TSP converted at 19.23% P; mixed products (TSP with urea/KCl/S) keep fertilizer_type without splitting one amount into N/P/K.
	\"cyperdicot\" (pesticide) in organic fertilizer column mapped to \"none\"; Excel \"#NAME?\" in plot_treatment set NA; season \"2012\" omitted (planting_date holds year).
	GPS zeros set to NA; sector_ward mixes region names and local codes so not mapped to adm3.
	Missing: yield_moisture and irrigated are not reported.
	Not processed: a_family_composition.csv, a_livestock.csv, a_inputs.csv, b_info_site_1.csv, c_use_of_package_1.csv (farm plot_size), c_use_of_package_3.csv.
	Not processed: f_treatments.csv, g_farmer_assessment.csv; household fields in a_general.csv, secondary crops/dates, germination in c_use_of_package_4.csv.
"

	uri <- "doi:10.25502/hqss-2192/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;inoculated;fertilizer_type",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 58,
		carob_effort = 0
	)

	ymd <- function(dd, mm, yyyy) {
		dd <- as.numeric(dd)
		mm <- as.numeric(mm)
		yyyy <- as.numeric(yyyy)
		dim <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
		leap <- !is.na(yyyy) & (yyyy %% 4 == 0) & ((yyyy %% 100 != 0) | (yyyy %% 400 == 0))
		ok_y <- !is.na(yyyy) & yyyy > 1900 & yyyy < 2100
		ok_m <- ok_y & !is.na(mm) & mm >= 1 & mm <= 12
		maxd <- rep(NA_real_, length(mm))
		maxd[ok_m] <- dim[mm[ok_m]]
		feb <- which(ok_m & mm == 2 & leap)
		maxd[feb] <- 29
		ok <- which(ok_m & !is.na(dd) & dd >= 1 & dd <= maxd)
		out <- rep(NA_character_, length(yyyy))
		out[which(ok_y)] <- as.character(yyyy[which(ok_y)])
		out[ok] <- sprintf("%04d-%02d-%02d", yyyy[ok], mm[ok], dd[ok])
		out
	}

	f2 <- ff[basename(ff) == "a_general.csv"]
	f1 <- ff[basename(ff) == "c_use_of_package_2.csv"]
	f4 <- ff[basename(ff) == "c_use_of_package_4.csv"]
	f5 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f6 <- ff[basename(ff) == "e_harvest.csv"]
	f7 <- ff[basename(ff) == "b_info_site_2.csv"]

	r2 <- read.csv(f2, na.strings = c("", "NA"))
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	r7 <- read.csv(f7, na.strings = c("", "NA"))

	lat <- r2$gps_latitude
	lon <- r2$gps_longitude
	lat[which(lat == 0)] <- NA
	lon[which(lon == 0)] <- NA
	loc <- carobiner::fix_name(r2$vilage, "title")
	loc[which(loc == "")] <- NA
	d0 <- data.frame(
		trial_id = as.character(r2$farm_id),
		country = "Ghana",
		adm2 = carobiner::fix_name(r2$district, "title"),
		location = loc,
		latitude = lat,
		longitude = lon,
		elevation = r2$gps_altitude,
		farmer_gender = tolower(trimws(r2$gender_of_farmer)),
		geo_from_source = !is.na(lat) & !is.na(lon)
	)

	prev <- tolower(trimws(r7$main_crop_last_season))
	prev <- carobiner::replace_values(prev,
		c("cowpea", "groundnut", "groundnuts", "maize", "soybean", "soyabean", "fallow", "sorghum"),
		c("cowpea", "groundnut", "groundnut", "maize", "soybean", "soybean", "fallow", "sorghum"),
		FALSE)
	known <- c("cowpea", "groundnut", "maize", "soybean", "sorghum")
	prev[which(!prev %in% known)] <- NA
	d7 <- data.frame(trial_id = as.character(r7$farm_id), previous_crop = prev)

	crop <- tolower(trimws(r1$crop_1))
	crop[which(crop == "")] <- NA
	low <- tolower(trimws(r1$mineral_fert_type))
	low[is.na(low)] <- ""
	none <- low %in% c("", "nil", "nill", "no", "none", "n")
	has_tsp <- grepl("tsp", low)
	has_urea <- grepl("urea", low)
	has_k <- grepl("mop|\\bk\\b", low)
	has_s <- grepl("sulph|sulf", low)
	ft <- rep(NA_character_, length(low))
	ft[which(none)] <- "none"
	ft[which(has_tsp & !has_urea & !has_k & !has_s)] <- "TSP"
	ft[which(has_tsp & has_urea & !has_k)] <- "TSP; urea"
	ft[which(has_tsp & has_k & !has_urea)] <- "TSP; KCl"
	ft[which(has_tsp & has_urea & has_k)] <- "TSP; urea; KCl"
	ft[which(has_tsp & has_s & !has_urea & !has_k)] <- "TSP; unknown"
	left <- which(is.na(ft) & low != "")
	ft[left] <- low[left]
	kg <- r1$mineral_fert_amount
	ft[which(!is.na(kg) & kg == 0)] <- "none"
	om <- tolower(trimws(r1$organic_fert_type))
	om[is.na(om)] <- "none"
	om[which(om %in% c("nil", "nill", "no", "none", "cyperdicot"))] <- "none"
	inoc <- toupper(trimws(r1$inoculant_used))
	trt <- trimws(r1$plot_treatment)
	trt[which(trt %in% c("#NAME?", ""))] <- NA
	d1 <- data.frame(
		trial_id = as.character(r1$farm_id),
		plot_id = as.character(r1$plot_no),
		treatment = trt,
		crop = crop,
		variety = trimws(r1$variety_1),
		inoculated = ifelse(inoc == "Y", TRUE, ifelse(inoc == "N", FALSE, NA)),
		OM_type = om,
		OM_kg = r1$organic_fert_amount,
		fertilizer_type = ft,
		fert_kg = kg
	)
	d1$variety[which(d1$variety == "")] <- NA

	sr <- r4$crop_1_spacing_row_to_row
	sp <- r4$crop_1_spacing_plant_to_plant
	sr[which(sr == 0)] <- NA
	sp[which(sp == 0)] <- NA
	d4 <- data.frame(
		trial_id = as.character(r4$farm_id),
		plot_id = as.character(r4$plot_no),
		row_spacing = sr,
		plant_spacing = sp
	)

	area <- r6$crop_1_area_harvested_m2
	y <- r6$crop_1_weight_grain_kg / area * 10000
	y[which(is.na(area) | area <= 0)] <- NA
	uns <- toupper(trimws(r6$crop_1_grain_unshelled))
	part <- ifelse(uns == "Y", "pod", "seed")
	d6 <- data.frame(
		trial_id = as.character(r6$farm_id),
		plot_id = as.character(r6$plot_no),
		plot_area = area,
		yield = y,
		yield_part = part
	)

	r5 <- r5[!duplicated(r5$farm_id), ]
	d5 <- data.frame(
		trial_id = as.character(r5$farm_id),
		planting_date = ymd(r5$date_planting_dd, r5$date_planting_mm, r5$date_planting_yyyy),
		harvest_date = ymd(r5$date_harvest_dd, r5$date_harvest_mm, r5$date_harvest_yyyy)
	)

	d <- merge(d1, d6, by = c("trial_id", "plot_id"), all = TRUE)
	d <- merge(d, d4, by = c("trial_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d0, by = "trial_id", all.x = TRUE)
	d <- merge(d, d5, by = "trial_id", all.x = TRUE)
	d <- merge(d, d7, by = "trial_id", all.x = TRUE)

	rate <- d$fert_kg / d$plot_area * 10000
	d$N_fertilizer <- NA_real_
	d$P_fertilizer <- NA_real_
	d$K_fertilizer <- NA_real_
	none <- which(d$fertilizer_type == "none")
	d$N_fertilizer[none] <- 0
	d$P_fertilizer[none] <- 0
	d$K_fertilizer[none] <- 0
	tsp <- which(d$fertilizer_type == "TSP")
	d$N_fertilizer[tsp] <- 0
	d$K_fertilizer[tsp] <- 0
	d$P_fertilizer[tsp] <- rate[tsp] * 0.1923

	d$OM_used <- !is.na(d$OM_type) & d$OM_type != "none"
	d$OM_amount <- d$OM_kg / d$plot_area * 10000
	d$OM_amount[which(d$OM_type == "none")] <- 0
	d$yield_part[which(is.na(d$yield_part))] <- "seed"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$fert_kg <- NULL
	d$OM_kg <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
