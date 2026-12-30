# R script for "carob"
# license: GPL (>=3)

## REJECTED
# This is a compilation of data in other datasets that have finished scripts (as hdl:11529/10548307)
# crop cuts 2015: 429 of 431 records in hdl:11529/10548143
# crop cuts 2016: 1338 of 1341 records in hdl:11529/10548235; the other three have no household code
# crop cuts 2017: all 1045 records in hdl:11529/10548242
# pigeon pea biomass 2017: all 361 records in hdl:11529/10548236
# soil 2015: all 281 records in hdl:11529/10548219
# soil 2016: all 1151 records in hdl:11529/10548218
# household survey 2016: all 607 households in hdl:11529/10548230 (and hdl:11529/10548039)
# The coordinates are blurred here, but not in the other datasets. The script below was not revised.

carob_script <- function(path) {

"
Tamasa APS Tanzania 2017

Tamasa Agronomy Panel Survey Tanzania 2017
"

issues <- "
	Published EC.S unit is dS/m but values (about 9-320) match uS/cm; soil_EC uses EC.S/1000 as mS/cm.
	Korogwe village Mahenge-Gounguza has Excel autofill latitudes -5/-4/-3; corrected rows use -5.0 (geo_from_source = FALSE).
	Ngorongoro village Losoito-Maaloni (-2.2, 35.5) sits on the Kenya border and may flag as outside Tanzania GADM.
	Three 2017 HHID+QID keys are duplicated in biomass V2; dmy_residue uses the mean of duplicates.
	Five 2017 crop-cut rows lack GPS; filled from other quadrats of the same household.
	One BYS soil_Ca value (29959 mg/kg) exceeds the terminag max and is kept as reported.
	2015 grain yield moisture basis is unlabeled; yield_moisture is left NA for BYS crop cuts.
"

notes <- "
	TAMASA Tanzania APS: 2015 BYS baseline crop cuts, 2016 and 2017 corrected maize crop cuts, 2017 stover biomass, and soil profiles.
	Grain yields labeled @12.5% use yield_moisture = 12.5 (yield_isfresh omitted). 2015 Grain yield (kg/ha) has no moisture label, so yield_moisture is NA.
	Plant stands and cob counts are per 25 m2 quadrat (x400 for per-ha densities). Area by GPS is acres (x 0.4046863 -> ha).
	Soil layers (0-20 and 20-50 cm) go in long. Total N (% by weight) is converted to mg/kg (*10000). EC.S is treated as uS/cm (/1000 -> mS/cm).
	2017 Region/District/Ward are codes; admin/village names are filled from the 2016 soil HHID lookup (525 of 578 households match).
	TZ_TAMASA_APS_2017_Maize_Yield_MetaData_v2 matches the 2016 corrected yields after HHID recoding and is not used.
	Not processed: Community survey (TAMASA_TZ_APS_CS_2016) and household roster (TAMASA_TZ_APS_HH_2016): no crop cuts or focal-plot management.
	Not processed: Uncorrected 2016/2017 crop-cut workbooks, 2017 maize metadata v2 (recoded 2016), and the first PP biomass workbook.
	Not processed: Farmer names, farmer-estimated area, cob subsample weights, shelling factor, and raw grain-moisture columns.
	Not processed: Zone field (agro-ecological zone label, not a GADM unit).
"

	uri <- "hdl:11529/10548308"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;plant_density;cob_density;dmy_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55
	)

	f1 <- ff[basename(ff) == "TZ_TAMASA_APS_2016_Yield_MetaData_11July17 (Blurred).xlsx"]
	f2 <- ff[basename(ff) == "TZ_TAMASA_APS_2017_Yield_MetaData_12-03-18  (Blurred).xlsx"]
	f3 <- ff[basename(ff) == "TZ_TAMASA_BYS_Yield_2015_22June17 (Blurred).xlsx"]
	f4 <- ff[basename(ff) == "TZ_TAMASA_APS_2017_PP_Biomass_Yield_MetaData_V2 (Blurred).xlsx"]
	f5 <- ff[basename(ff) == "TAMASA_TZ_APS_Soil_2016 (Blurred).xlsx"]
	f6 <- ff[basename(ff) == "TAMASA_BYS_Soil_Data_JUN7 (Blurred).xlsx"]

	# r1: corrected 2016 APS maize crop cuts
	r1 <- carobiner::read.excel(f1, sheet="Corrected-Raw-Data", col_types="text")
	# r2: corrected 2017 APS maize crop cuts (admin fields coded)
	r2 <- carobiner::read.excel(f2, sheet="Corrected-Raw-Data", col_types="text")
	# r3: 2015 BYS maize crop cuts
	r3 <- carobiner::read.excel(f3, sheet="Yield Data", col_types="text")
	# r4: 2017 pull-plant stalk biomass (V2)
	r4 <- carobiner::read.excel(f4, sheet="Corrected-Raw-Data", col_types="text")
	# r5: 2016 APS soil profiles (0-20 and 20-50 cm)
	r5 <- carobiner::read.excel(f5, sheet="Data", col_types="text")
	# r6: 2015 BYS soil chemistry (revised)
	r6 <- carobiner::read.excel(f6, sheet="Revised_Data", col_types="text")
	# r7: 2015 BYS soil sheet with FarmID for joining to crop cuts
	r7 <- carobiner::read.excel(f3, sheet="Soil data", col_types="text")

	# Explicit sentinels before as.numeric (no suppressWarnings)
	to_num <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x %in% c("NA", "n/a", "N/A", "na")] <- NA_character_
		as.numeric(x)
	}
	# Drop coded admin tokens (N03, S0802); underscores to spaces; title case
	adm_name <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | tolower(x) %in% c("na", "n/a")] <- NA_character_
		x[!is.na(x) & grepl("^[A-Za-z][0-9]+$", x)] <- NA_character_
		x <- gsub("_", " ", x)
		carobiner::fix_name(x, "title")
	}
	parse_depth <- function(x) {
		z <- gsub("–", "-", gsub(" ", "", as.character(x)))
		p <- strsplit(z, "-", fixed=TRUE)
		top <- rep(NA_real_, length(z))
		bot <- rep(NA_real_, length(z))
		ok <- !is.na(z) & lengths(p) >= 2L
		top[ok] <- as.numeric(vapply(p[ok], function(i) i[[1]], character(1)))
		bot[ok] <- as.numeric(vapply(p[ok], function(i) i[[2]], character(1)))
		list(top=top, bot=bot)
	}

	# d1: 2016 APS crop cuts (drop summary-statistic footer rows)
	k1 <- !is.na(r1$Country) & r1$Country == "Tanzania" & !is.na(r1$HHID) & nzchar(trimws(as.character(r1$HHID)))
	acres1 <- to_num(r1[["Area by GPS"]][k1])
	acres1[!is.na(acres1) & acres1 == 0] <- NA_real_
	lat1 <- to_num(r1$Latitude[k1])
	lon1 <- to_num(r1$Longitude[k1])
	d1 <- data.frame(
		country = "Tanzania",
		adm1 = adm_name(r1$Region[k1]),
		adm2 = adm_name(r1$District[k1]),
		adm3 = adm_name(r1$Ward[k1]),
		location = adm_name(r1$Village[k1]),
		site = adm_name(r1$Hamlet[k1]),
		hhid = trimws(as.character(r1$HHID[k1])),
		hhid_2016 = trimws(as.character(r1$hhid_2016[k1])),
		plot_id = trimws(as.character(r1$QID[k1])),
		planting_date = "2016",
		crop = "maize",
		yield = to_num(r1[["Grain yield (kg/ha@12.5%)"]][k1]),
		yield_part = "grain",
		yield_moisture = 12.5,
		plant_density = to_num(r1[["Plant stands"]][k1]) * 400,
		cob_density = to_num(r1[["Total Number of Cobs"]][k1]) * 400,
		field_size = acres1 * 0.4046863,
		plot_area = 25,
		crop_cut = TRUE,
		elevation = to_num(r1$Altitude[k1]),
		latitude = lat1,
		longitude = lon1,
		geo_from_source = !is.na(lat1) & !is.na(lon1),
		on_farm = TRUE,
		is_survey = TRUE,
		stringsAsFactors = FALSE
	)
	d1$trial_id <- make.unique(paste("APS2016", d1$hhid, d1$plot_id), sep="_")

	# d2: 2017 APS crop cuts
	k2 <- !is.na(r2$Country) & r2$Country == "Tanzania" & !is.na(r2$HHID) & nzchar(trimws(as.character(r2$HHID)))
	acres2 <- to_num(r2[["Area by GPS"]][k2])
	acres2[!is.na(acres2) & acres2 == 0] <- NA_real_
	lat2 <- to_num(r2$Latitude[k2])
	lon2 <- to_num(r2$Longitude[k2])
	d2 <- data.frame(
		country = "Tanzania",
		hhid = trimws(as.character(r2$HHID[k2])),
		plot_id = trimws(as.character(r2$QID[k2])),
		planting_date = "2017",
		crop = "maize",
		yield = to_num(r2[["Grain yield (kg/ha@12.5%)"]][k2]),
		yield_part = "grain",
		yield_moisture = 12.5,
		plant_density = to_num(r2[["Plant stands"]][k2]) * 400,
		cob_density = to_num(r2[["Total Number of Cobs"]][k2]) * 400,
		field_size = acres2 * 0.4046863,
		plot_area = 25,
		crop_cut = TRUE,
		elevation = to_num(r2$Altitude[k2]),
		latitude = lat2,
		longitude = lon2,
		geo_from_source = !is.na(lat2) & !is.na(lon2),
		on_farm = TRUE,
		is_survey = TRUE,
		stringsAsFactors = FALSE
	)
	# Fill missing quadrat GPS from other quadrats of the same household
	hh_gps <- aggregate(cbind(latitude, longitude) ~ hhid, data=d2[!is.na(d2$latitude) & !is.na(d2$longitude), ], FUN=median)
	names(hh_gps)[names(hh_gps) == "latitude"] <- "lat_fill"
	names(hh_gps)[names(hh_gps) == "longitude"] <- "lon_fill"
	d2 <- merge(d2, hh_gps, by="hhid", all.x=TRUE, sort=FALSE)
	miss_gps <- is.na(d2$latitude) | is.na(d2$longitude)
	d2$latitude[miss_gps] <- d2$lat_fill[miss_gps]
	d2$longitude[miss_gps] <- d2$lon_fill[miss_gps]
	d2$geo_from_source[miss_gps & !is.na(d2$latitude) & !is.na(d2$longitude)] <- TRUE
	d2$lat_fill <- NULL
	d2$lon_fill <- NULL
	d2$trial_id <- make.unique(paste("APS2017", d2$hhid, d2$plot_id), sep="_")

	# Average duplicate biomass rows on HHID+QID before merging
	k4 <- !is.na(r4$Country) & r4$Country == "Tanzania" & !is.na(r4$HHID) & nzchar(trimws(as.character(r4$HHID)))
	dbio <- data.frame(
		hhid = trimws(as.character(r4$HHID[k4])),
		plot_id = trimws(as.character(r4$QID[k4])),
		dmy_residue = to_num(r4[["Biomass dry weight (kg/ha)"]][k4]),
		stringsAsFactors = FALSE
	)
	dbio <- dbio[!is.na(dbio$dmy_residue), ]
	dbio <- aggregate(dmy_residue ~ hhid + plot_id, data=dbio, FUN=mean)
	d2 <- merge(d2, dbio, by=c("hhid", "plot_id"), all.x=TRUE, sort=FALSE)

	# d3: 2015 BYS crop cuts
	k3 <- !is.na(r3$Country) & r3$Country == "Tanzania" & !is.na(r3$Farm_ID) & nzchar(trimws(as.character(r3$Farm_ID)))
	lat3 <- to_num(r3$Latitude[k3])
	lon3 <- to_num(r3$Longitude[k3])
	d3 <- data.frame(
		country = "Tanzania",
		adm1 = adm_name(r3$Region[k3]),
		adm2 = adm_name(r3$District[k3]),
		adm3 = adm_name(r3$Ward[k3]),
		location = adm_name(r3$Village[k3]),
		hhid = trimws(as.character(r3$Farm_ID[k3])),
		plot_id = trimws(as.character(r3$Quadrant[k3])),
		planting_date = "2015",
		crop = "maize",
		yield = to_num(r3[["Grain yield (kg/ha)"]][k3]),
		yield_part = "grain",
		plant_density = to_num(r3[["Plant Stands"]][k3]) * 400,
		cob_density = to_num(r3[["Number of Cobs"]][k3]) * 400,
		plot_area = 25,
		crop_cut = TRUE,
		elevation = to_num(r3$Altitude[k3]),
		latitude = lat3,
		longitude = lon3,
		geo_from_source = !is.na(lat3) & !is.na(lon3),
		on_farm = TRUE,
		is_survey = TRUE,
		stringsAsFactors = FALSE
	)
	d3$trial_id <- make.unique(paste("BYS2015", d3$hhid, d3$plot_id), sep="_")

	# Admin lookup for 2017 crop cuts from 2016 soil HHID (panel IDs)
	k5 <- !is.na(r5$Country) & r5$Country == "Tanzania"
	adm_soil <- data.frame(
		hhid = trimws(as.character(r5$HHID[k5])),
		adm1 = adm_name(r5$Region[k5]),
		adm2 = adm_name(r5$District[k5]),
		adm3 = adm_name(r5$Ward[k5]),
		location = adm_name(r5$Village[k5]),
		site = adm_name(r5$Hamlet[k5]),
		stringsAsFactors = FALSE
	)
	adm_soil <- adm_soil[nzchar(adm_soil$hhid), ]
	adm_soil <- adm_soil[!duplicated(adm_soil$hhid), ]
	d2 <- merge(d2, adm_soil, by="hhid", all.x=TRUE, sort=FALSE)

	d <- carobiner::bindr(d1, d2, d3)

	# Prefer village over empty location; drop site when it was promoted
	need_loc <- is.na(d$location) & !is.na(d$site)
	d$location[need_loc] <- d$site[need_loc]
	d$site[need_loc] <- NA_character_

	# Fix Korogwe Mahenge-Gounguza Excel autofill latitudes (-5/-4/-3)
	bad_kor <- which(d$adm2 == "Korogwe" & !is.na(d$location) & grepl("Mahenge", d$location) &
		!is.na(d$latitude) & d$latitude > -4.5)
	d$latitude[bad_kor] <- -5
	d$geo_from_source[bad_kor] <- FALSE

	# Soil long: 2016 APS profiles linked to 2016 crop-cut hhid via hhid_2016 when possible
	ssid5 <- trimws(as.character(r5$SSID[k5]))
	dep5 <- as.character(r5$Depth[k5])
	ok5 <- !is.na(ssid5) & nzchar(ssid5) & !duplicated(paste(ssid5, dep5))
	dp5 <- parse_depth(dep5[ok5])
	map16 <- unique(data.frame(
		hhid_2016 = trimws(as.character(d1$hhid_2016)),
		hhid_cut = d1$hhid,
		stringsAsFactors = FALSE
	))
	map16 <- map16[nzchar(map16$hhid_2016) & !is.na(map16$hhid_2016) & !duplicated(map16$hhid_2016), ]
	s16 <- data.frame(
		soil_hhid = trimws(as.character(r5$HHID[k5][ok5])),
		hhid_2016 = trimws(as.character(r5$hhid_2016[k5][ok5])),
		sample_id = ssid5[ok5],
		depth_top = dp5$top,
		depth_bottom = dp5$bot,
		adm1 = adm_name(r5$Region[k5][ok5]),
		adm2 = adm_name(r5$District[k5][ok5]),
		adm3 = adm_name(r5$Ward[k5][ok5]),
		location = adm_name(r5$Village[k5][ok5]),
		site = adm_name(r5$Hamlet[k5][ok5]),
		latitude = to_num(r5$Latitude[k5][ok5]),
		longitude = to_num(r5$Longitude[k5][ok5]),
		elevation = to_num(r5$Altitude[k5][ok5]),
		soil_C_total = to_num(r5$C[k5][ok5]),
		soil_N_total = to_num(r5[["N"]][k5][ok5]) * 10000,
		soil_pH = to_num(r5$pH[k5][ok5]),
		# EC.S labeled dS/m but values match uS/cm; convert to mS/cm
		soil_EC = to_num(r5[["EC.S"]][k5][ok5]) / 1000,
		soil_P = to_num(r5$P[k5][ok5]),
		soil_P_method = "Mehlich 3",
		soil_K = to_num(r5$K[k5][ok5]),
		soil_Ca = to_num(r5$Ca[k5][ok5]),
		soil_Mg = to_num(r5$Mg[k5][ok5]),
		soil_Na = to_num(r5$Na[k5][ok5]),
		soil_S = to_num(r5$S[k5][ok5]),
		soil_Zn = to_num(r5$Zn[k5][ok5]),
		soil_Mn = to_num(r5$Mn[k5][ok5]),
		soil_Fe = to_num(r5$Fe[k5][ok5]),
		soil_B = to_num(r5$B[k5][ok5]),
		soil_Al = to_num(r5$Al[k5][ok5]),
		stringsAsFactors = FALSE
	)
	s16 <- merge(s16, map16, by="hhid_2016", all.x=TRUE, sort=FALSE)
	s16$hhid <- ifelse(!is.na(s16$hhid_cut) & nzchar(s16$hhid_cut), s16$hhid_cut, s16$soil_hhid)
	s16$hhid[is.na(s16$hhid) | !nzchar(s16$hhid)] <- paste0("SSID_", s16$sample_id[is.na(s16$hhid) | !nzchar(s16$hhid)])

	long16 <- data.frame(
		hhid = s16$hhid,
		sample_id = s16$sample_id,
		depth_top = s16$depth_top,
		depth_bottom = s16$depth_bottom,
		soil_C_total = s16$soil_C_total,
		soil_N_total = s16$soil_N_total,
		soil_pH = s16$soil_pH,
		soil_EC = s16$soil_EC,
		soil_P = s16$soil_P,
		soil_P_method = s16$soil_P_method,
		soil_K = s16$soil_K,
		soil_Ca = s16$soil_Ca,
		soil_Mg = s16$soil_Mg,
		soil_Na = s16$soil_Na,
		soil_S = s16$soil_S,
		soil_Zn = s16$soil_Zn,
		soil_Mn = s16$soil_Mn,
		soil_Fe = s16$soil_Fe,
		soil_B = s16$soil_B,
		soil_Al = s16$soil_Al,
		stringsAsFactors = FALSE
	)

	# Soil-only 2016 households (no matching crop cut): one site row in d
	soil_only_id <- setdiff(unique(long16$hhid), unique(d$hhid))
	site16 <- s16[s16$hhid %in% soil_only_id, c("hhid", "adm1", "adm2", "adm3", "location", "site", "latitude", "longitude", "elevation")]
	site16 <- site16[!duplicated(site16$hhid), ]
	d_so <- data.frame(
		country = "Tanzania",
		adm1 = site16$adm1,
		adm2 = site16$adm2,
		adm3 = site16$adm3,
		location = site16$location,
		site = site16$site,
		hhid = site16$hhid,
		trial_id = paste0("soil2016_", site16$hhid),
		planting_date = "2016",
		crop = "maize",
		elevation = site16$elevation,
		latitude = site16$latitude,
		longitude = site16$longitude,
		geo_from_source = !is.na(site16$latitude) & !is.na(site16$longitude),
		on_farm = TRUE,
		is_survey = TRUE,
		stringsAsFactors = FALSE
	)
	d <- carobiner::bindr(d, d_so)

	# 2015 BYS soil: attach FarmID from the yield-workbook soil sheet
	k6 <- !is.na(r6$Country) & r6$Country == "Tanzania"
	k7 <- !is.na(r7$Country) & r7$Country == "Tanzania"
	farm_map <- data.frame(
		sample_id = trimws(as.character(r7$SSID[k7])),
		hhid = trimws(as.character(r7$FarmID[k7])),
		stringsAsFactors = FALSE
	)
	farm_map <- farm_map[nzchar(farm_map$sample_id), ]
	farm_map <- farm_map[!duplicated(farm_map$sample_id), ]

	ssid6 <- trimws(as.character(r6$SSID[k6]))
	dep6 <- as.character(r6$Depth[k6])
	ok6 <- !is.na(ssid6) & nzchar(ssid6) & !duplicated(paste(ssid6, dep6))
	d6tmp <- data.frame(
		sample_id = ssid6[ok6],
		adm1 = adm_name(r6$Region[k6][ok6]),
		adm2 = adm_name(r6$District[k6][ok6]),
		adm3 = adm_name(r6$Ward[k6][ok6]),
		location = adm_name(r6$Village[k6][ok6]),
		latitude = to_num(r6$Latitude[k6][ok6]),
		longitude = to_num(r6$Longitude[k6][ok6]),
		elevation = to_num(r6$Altitude[k6][ok6]),
		depth = dep6[ok6],
		C = to_num(r6$C[k6][ok6]),
		N = to_num(r6[["N"]][k6][ok6]),
		pH = to_num(r6$pH[k6][ok6]),
		EC = to_num(r6[["EC.S"]][k6][ok6]),
		P = to_num(r6$P[k6][ok6]),
		K = to_num(r6$K[k6][ok6]),
		Ca = to_num(r6$Ca[k6][ok6]),
		Mg = to_num(r6$Mg[k6][ok6]),
		Na = to_num(r6$Na[k6][ok6]),
		S = to_num(r6$S[k6][ok6]),
		Zn = to_num(r6$Zn[k6][ok6]),
		Mn = to_num(r6$Mn[k6][ok6]),
		Fe = to_num(r6$Fe[k6][ok6]),
		B = to_num(r6$B[k6][ok6]),
		Al = to_num(r6$Al[k6][ok6]),
		stringsAsFactors = FALSE
	)
	d6tmp <- merge(d6tmp, farm_map, by="sample_id", all.x=TRUE, sort=FALSE)
	d6tmp$hhid[is.na(d6tmp$hhid) | !nzchar(d6tmp$hhid)] <- paste0("BYS_", d6tmp$sample_id[is.na(d6tmp$hhid) | !nzchar(d6tmp$hhid)])
	dp6 <- parse_depth(d6tmp$depth)

	long15 <- data.frame(
		hhid = d6tmp$hhid,
		sample_id = d6tmp$sample_id,
		depth_top = dp6$top,
		depth_bottom = dp6$bot,
		soil_C_total = d6tmp$C,
		soil_N_total = d6tmp$N * 10000,
		soil_pH = d6tmp$pH,
		soil_EC = d6tmp$EC / 1000,
		soil_P = d6tmp$P,
		soil_P_method = "Mehlich 3",
		soil_K = d6tmp$K,
		soil_Ca = d6tmp$Ca,
		soil_Mg = d6tmp$Mg,
		soil_Na = d6tmp$Na,
		soil_S = d6tmp$S,
		soil_Zn = d6tmp$Zn,
		soil_Mn = d6tmp$Mn,
		soil_Fe = d6tmp$Fe,
		soil_B = d6tmp$B,
		soil_Al = d6tmp$Al,
		stringsAsFactors = FALSE
	)

	bys_only <- setdiff(unique(long15$hhid), unique(d$hhid))
	sg <- unique(d6tmp[d6tmp$hhid %in% bys_only, c("hhid", "adm1", "adm2", "adm3", "location", "latitude", "longitude", "elevation")])
	# Apply same Korogwe autofill fix on soil-only anchors
	bad_kor2 <- which(sg$adm2 == "Korogwe" & !is.na(sg$location) & grepl("Mahenge", sg$location) &
		!is.na(sg$latitude) & sg$latitude > -4.5)
	sg$latitude[bad_kor2] <- -5
	d_bys <- data.frame(
		country = "Tanzania",
		adm1 = sg$adm1,
		adm2 = sg$adm2,
		adm3 = sg$adm3,
		location = sg$location,
		hhid = sg$hhid,
		trial_id = paste0("soilBYS_", sg$hhid),
		planting_date = "2015",
		crop = "maize",
		elevation = sg$elevation,
		latitude = sg$latitude,
		longitude = sg$longitude,
		geo_from_source = !is.na(sg$latitude) & !is.na(sg$longitude),
		on_farm = TRUE,
		is_survey = TRUE,
		stringsAsFactors = FALSE
	)
	d_bys$geo_from_source[bad_kor2] <- FALSE
	d <- carobiner::bindr(d, d_bys)

	long <- carobiner::bindr(long16, long15)
	meas <- c("soil_C_total", "soil_N_total", "soil_pH", "soil_EC", "soil_P", "soil_K",
		"soil_Ca", "soil_Mg", "soil_Na", "soil_S", "soil_Zn", "soil_Mn", "soil_Fe", "soil_B", "soil_Al")
	long <- long[rowSums(!is.na(long[meas])) > 0, ]
	# Keep only long rows whose hhid exists in d
	long <- long[long$hhid %in% d$hhid, ]

	d$hhid_2016 <- NULL
	d$geo_from_source[is.na(d$latitude) | is.na(d$longitude)] <- FALSE
	d$site[is.na(d$location)] <- NA_character_

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
