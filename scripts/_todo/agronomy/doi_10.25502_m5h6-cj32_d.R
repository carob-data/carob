# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
N2Africa farm monitoring - Ethiopia, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	weight_grain unit is mixed/ambiguous (~80 rows of hundreds-thousands on 4-8 m2 give yields > 20 t/ha); kept as kg.
	Some GPS points remain outside Ethiopia even after swapping lat > 20 / lon < 20, or are missing (left NA).
	Woreda is stored in adm2 (GADM Ethiopia places woredas at adm3).
"

notes <- "
	N2Africa on-farm legume monitoring in Ethiopia, 2013, with soil analyses (pH, soil_C_total, texture, soil_N_total, Olsen P, cations, CEC, Zn).
	Bush bean -> common bean (variety_type \"bush bean\"); \"Field pea\" -> pea; season \"2013\" omitted (planting_date holds year).
	Harvested area (m2) used for yield and DAP rates (18% N, 20.1% P); swapped lat/lon where lat > 20 and lon < 20; GPS zeros set NA.
	Missing: yield_moisture and irrigated are not reported.
	Not processed: a_family_composition.csv, a_livestock.csv, a_technician.csv, a_inputs.csv, b_conservation_structure.csv, b_info_site_1.csv.
	Not processed: c_use_of_package_2.csv, f_farmer_assessment.csv, g_treatments_*.csv; plot_size text, action_site, household fields, germination, weeding/fert dates.
"

	uri <- "doi:10.25502/m5h6-cj32/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;inoculated",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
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
	f1 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f3 <- ff[basename(ff) == "c_use_of_package_3.csv"]
	f4 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f5 <- ff[basename(ff) == "e_harvest.csv"]
	f7 <- ff[basename(ff) == "b_info_site_2.csv"]
	f8 <- ff[basename(ff) == "h_soil_data.csv"]

	r2 <- read.csv(f2, na.strings = c("", "NA"))
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	r8 <- read.csv(f8, na.strings = c("", "NA"))

	lat <- r2$gps_latitude
	lon <- r2$gps_longitude
	swap <- which(!is.na(lat) & !is.na(lon) & lat > 20 & lon < 20)
	tmp <- lat[swap]
	lat[swap] <- lon[swap]
	lon[swap] <- tmp
	lat[which(lat == 0)] <- NA
	lon[which(lon == 0)] <- NA
	loc <- carobiner::fix_name(r2$vilage, "title")
	loc[which(loc == "")] <- NA
	d0 <- data.frame(
		trial_id = as.character(r2$farm_id),
		country = "Ethiopia",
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
		c("barley", "bread wheat", "common bean", "emmer wheat", "field pea", "finger millet", "maize", "potato", "sesame", "sorghum", "sweet potato", "tef", "teff", "wheat", "faba bean"),
		c("barley", "wheat", "common bean", "wheat", "pea", "finger millet", "maize", "potato", "sesame", "sorghum", "sweetpotato", "teff", "teff", "wheat", "faba bean"),
		FALSE)
	known <- c("barley", "wheat", "common bean", "pea", "finger millet", "maize", "potato", "sesame", "sorghum", "sweetpotato", "teff", "faba bean")
	prev[which(!prev %in% known)] <- NA
	d7 <- data.frame(trial_id = as.character(r7$farm_id), previous_crop = prev)

	area <- r5$area_harvested_m2
	yield <- r5$weight_grain / area * 10000
	yield[which(is.na(area) | area <= 0 | is.na(r5$weight_grain))] <- NA
	part <- ifelse(toupper(trimws(r5$crop_1_grain_unshelled)) == "Y", "pod", "seed")
	d5 <- data.frame(
		trial_id = as.character(r5$farm_id),
		plot_id = as.character(r5$plot_no),
		plot_area = area,
		yield = yield,
		yield_part = part
	)

	raw <- tolower(trimws(r1$crop))
	vtype <- ifelse(raw == "bush bean", "bush bean", NA_character_)
	crop <- raw
	crop[which(crop %in% c("bush bean", "common bean"))] <- "common bean"
	crop[which(crop == "chick pea")] <- "chickpea"
	crop[which(crop == "")] <- NA
	om <- tolower(trimws(r1$org_fertilizer_type))
	om[is.na(om)] <- "none"
	om[which(om == "compost")] <- "compost"
	om[which(om %in% c("manure", "no", "none"))] <- ifelse(om[which(om %in% c("manure", "no", "none"))] == "manure", "farmyard manure", "none")
	ft <- tolower(trimws(r1$min_fertilizer_type))
	ft[is.na(ft)] <- "none"
	ft[which(ft == "dap")] <- "DAP"
	ft[which(ft %in% c("no", "none", "nil"))] <- "none"
	inoc <- toupper(trimws(r1$inoculant_used))
	d1 <- data.frame(
		trial_id = as.character(r1$farm_id),
		plot_id = as.character(r1$plot_no),
		crop = crop,
		variety_type = vtype,
		variety = trimws(r1$variety),
		inoculated = ifelse(inoc == "Y", TRUE, ifelse(inoc == "N", FALSE, NA)),
		OM_type = om,
		OM_kg = as.numeric(r1$org_fertilizer_amount_kg),
		fertilizer_type = ft,
		fert_kg = as.numeric(r1$min_fertiliser_amount_kg)
	)
	d1$variety[which(d1$variety == "")] <- NA

	sp_r <- r3$crop_1_spacing_row_to_row
	sp_p <- r3$crop_1_spacing_plant_to_plant
	sp_r[which(sp_r == 0)] <- NA
	sp_p[which(sp_p == 0)] <- NA
	d3 <- data.frame(
		trial_id = as.character(r3$farm_id),
		plot_id = as.character(r3$plot_no),
		row_spacing = sp_r,
		plant_spacing = sp_p
	)

	r4 <- r4[!duplicated(r4$farm_id), ]
	d4 <- data.frame(
		trial_id = as.character(r4$farm_id),
		planting_date = ymd(r4$date_planting_dd, r4$date_planting_mm, r4$date_planting_yyyy),
		harvest_date = ymd(r4$date_harvest_dd, r4$date_harvest_mm, r4$date_harvest_yyyy)
	)

	d8 <- data.frame(
		trial_id = as.character(r8$farm_id),
		soil_pH = r8$ph,
		soil_C_total = r8$tc.perc,
		soil_sand = r8$sand.perc,
		soil_silt = r8$silt.perc,
		soil_clay = r8$clay.perc,
		soil_N_total = r8$n.perc * 10000,
		soil_P = r8$p_olsen.ppm,
		soil_P_method = ifelse(!is.na(r8$p_olsen.ppm), "Olsen", NA_character_),
		soil_K_exch = r8$k.cmol_per_kg,
		soil_Ca_exch = r8$ca.cmol_per_kg,
		soil_Mg_exch = r8$mg.cmol_per_kg,
		soil_Na_exch = r8$na.cmol_per_kg,
		soil_Zn = r8$zn.ppm,
		soil_CEC = r8$cec.cmol_per_kg
	)

	d <- merge(d1, d5, by = c("trial_id", "plot_id"), all = TRUE)
	d <- merge(d, d3, by = c("trial_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d0, by = "trial_id", all.x = TRUE)
	d <- merge(d, d4, by = "trial_id", all.x = TRUE)
	d <- merge(d, d7, by = "trial_id", all.x = TRUE)
	d <- merge(d, d8, by = "trial_id", all.x = TRUE)

	rate <- d$fert_kg / d$plot_area * 10000
	d$N_fertilizer <- NA_real_
	d$P_fertilizer <- NA_real_
	d$K_fertilizer <- NA_real_
	dap <- which(d$fertilizer_type == "DAP")
	d$N_fertilizer[dap] <- rate[dap] * 0.18
	d$P_fertilizer[dap] <- rate[dap] * 0.201
	d$K_fertilizer[dap] <- 0
	none <- which(d$fertilizer_type == "none")
	d$N_fertilizer[none] <- 0
	d$P_fertilizer[none] <- 0
	d$K_fertilizer[none] <- 0

	d$OM_used <- !is.na(d$OM_type) & d$OM_type != "none"
	d$OM_amount <- d$OM_kg / d$plot_area * 10000
	d$OM_amount[which(d$OM_type == "none")] <- 0
	d$yield_part[is.na(d$yield_part)] <- "seed"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$fert_kg <- NULL
	d$OM_kg <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
