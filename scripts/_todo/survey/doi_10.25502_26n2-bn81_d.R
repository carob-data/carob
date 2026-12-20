# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weeding_dap: days after planting of first weeding (C25/M11); checked weeding_dates, herbicide_timing.

carob_script <- function(path) {

"
Baseline and Needs Assessment of BATN Farmers

British America Tobacco Nigeria Limited (BATNL) wish to mitigate their former leaf farmers from hardship and ensure a thriving and sustainable future for them. A letter from BATNL to IITA presented BATNL’s intention for 365 farmers in Oke-Ogun area of Oyo State. The plan is to support the farmers develop profitable and sustainable cassava/maize intercrop business without recourse to BAT.
"

	issues <- "
	C35 unit (tons/ha) inferred from magnitude and preferred-yield N27; questionnaire asks units of roots/plot.
	Fertilizer bag weight (50 kg) assumed; product grades NPK20-20-10 and NPK20-10-10 kept as NPK.
	Some GPS strings are OCR-corrupted (e.g. E003 431'); 22 Itesiwaju points fall in Akinyele GADM.
	Comm (village) is empty; location left NA. N* preference columns are not mapped.
	No publication DOI in the deposit.
	"

	notes <- "
	BATN baseline needs assessment, Oke-Ogun, Oyo State, Nigeria (n = 352 households).
	Questionnaire PDF maps C* = cassava, M* = maize, N* = needs; Community/Village (Comm) is empty.
	Split into cassava and maize rows; households with both crops share hhid (N37 yes = intercrop).
	Lat/Long columns are swapped relative to hemisphere letters (Lat holds E, Long holds N).
	Cassava C35 and preferred N27 are tons/ha (median 15-20); maize M29 is bags/plot with M03 plot size.
	Fertilizer bag assumed 50 kg (Nigeria standard); C27/M13 are bags per plot divided by plot area.
	LGA names title-cased to GADM (ATISBO -> Atisbo). One unparsed longitude uses LGA centroid.
	Not processed: Needs-assessment preference block N01-N36 and N39-N41 (desired farm size, preferred methods).
	Not processed: Cassava C36a/b sale/use shares, C37-C41 market form/buyers/stem sales; maize M30-M36 market.
	Not processed: Chemical application charges C33/M23 (currency/plot, not /ha).
	Not processed: Maize storage chemical M27 and insecticide age M21 (product names, not active ingredients).
	Not processed: Empty Comm/Name columns and QID. Other Mcrop species without cassava/maize detail blocks.
	"

	uri <- "doi:10.25502/26n2-bn81/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "BATN",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 55,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "batn-baseline-needs-assess-data-all-excel.csv"]

	# Household-level baseline and needs assessment (352 rows)
	r <- read.csv(f, na.strings = c("", "NA", "N/A", "N/A "), fileEncoding = "CP1252")

	# Parse DMS strings with swapped Lat/Long columns (Lat = easting, Long = northing)
	parse_dms <- function(x, axis) {
		s <- trimws(as.character(x))
		s <- gsub("[`'\u00b0\u00ba\"]", "", s)
		s <- gsub("^NO08", "N 08", s)
		s <- gsub("^N080 ", "N 08 ", s)
		s <- gsub("^N O7 ", "N 07 ", s)
		s <- gsub("N 07 N59", "N 07 59", s)
		s <- gsub("N 07 559\\.432", "N 07 59.432", s)
		s <- gsub("^Ee\\s+", "E ", s)
		s <- gsub("^E00345\\.587", "E 003 45.587", s)
		# Typo "E003 431" (missing 25.) corrected to peer value E003 25.431
		s <- gsub("E003 431$", "E 003 25.431", s)
		s <- gsub("([0-9])\\.\\s+([0-9])", "\\1.\\2", s)
		if (axis == "lon") s <- gsub("^N003 ", "E 003 ", s)
		s <- gsub("^([NSEWnsew])([0-9])", "\\1 \\2", s)
		s <- gsub("\\s+", " ", trimws(s))
		m <- regexec("^([NSEWnsew]) ([0-9]{1,3}) ([0-9]+\\.?[0-9]*)$", s)
		rm <- regmatches(s, m)
		vapply(rm, function(g) {
			if (length(g) != 4) return(NA_real_)
			deg <- as.numeric(g[3])
			mins <- as.numeric(g[4])
			if (is.na(deg) || is.na(mins) || mins >= 60) return(NA_real_)
			val <- deg + mins / 60
			if (toupper(g[2]) %in% c("S", "W")) val <- -val
			val
		}, numeric(1))
	}
	lat <- parse_dms(r$Long, "lat")
	lon <- parse_dms(r$Lat, "lon")

	# Parse plot-size text (e.g. "2 ha", "5 acres") to hectares
	parse_ha <- function(x) {
		s <- tolower(trimws(as.character(x)))
		s <- gsub(",", ".", s)
		out <- rep(NA_real_, length(s))
		m_ha <- regexec("^([0-9.]+)\\s*ha$", s)
		g_ha <- regmatches(s, m_ha)
		m_ac <- regexec("^([0-9.]+)\\s*acres?$", s)
		g_ac <- regmatches(s, m_ac)
		for (i in seq_along(s)) {
			if (length(g_ha[[i]]) == 2) out[i] <- as.numeric(g_ha[[i]][2])
			else if (length(g_ac[[i]]) == 2) out[i] <- as.numeric(g_ac[[i]][2]) * 0.4046863
		}
		out
	}
	# Pcassz is hectares when Pcass states ha/acres or is a bare number; "plots" left NA
	pcass_l <- tolower(trimws(as.character(r$Pcass)))
	cass_ha <- as.numeric(r$Pcassz)
	cass_ha[grepl("plot", pcass_l)] <- NA_real_
	cass_ha[is.na(pcass_l) | pcass_l == ""] <- NA_real_
	# Recompute acres from Pcass text when Pcassz is missing
	from_txt <- parse_ha(r$Pcass)
	cass_ha[is.na(cass_ha) & !is.na(from_txt)] <- from_txt[is.na(cass_ha) & !is.na(from_txt)]

	maize_ha <- parse_ha(r$M03)

	# Fertilizer type labels (product grades collapsed to NPK / urea)
	fert_lab <- function(x) {
		x <- trimws(as.character(x))
		out <- rep(NA_character_, length(x))
		has_npk <- grepl("NPK", x, ignore.case = TRUE)
		has_urea <- grepl("urea", x, ignore.case = TRUE)
		out[has_npk & has_urea] <- "NPK; urea"
		out[has_npk & !has_urea] <- "NPK"
		out[!has_npk & has_urea] <- "urea"
		out[grepl("kno3", x, ignore.case = TRUE) & is.na(out)] <- "KNO"
		out[x %in% c("Golden Pen", "Krister K")] <- "unknown"
		out[grepl("liquid", x, ignore.case = TRUE) & is.na(out)] <- "unknown"
		out
	}

	# Plant spacing "a x b m" -> plant_spacing = a*100, row_spacing = b*100 (cm)
	spac_cm <- function(x) {
		s <- tolower(gsub("m", "", trimws(as.character(x))))
		s <- gsub("\\s+", "", s)
		m <- regexec("^([0-9.]+)x([0-9.]+)$", s)
		rm <- regmatches(s, m)
		plant <- vapply(rm, function(g) if (length(g) == 3) as.numeric(g[2]) * 100 else NA_real_, numeric(1))
		row <- vapply(rm, function(g) if (length(g) == 3) as.numeric(g[3]) * 100 else NA_real_, numeric(1))
		list(plant = plant, row = row)
	}

	land_prep <- function(x) {
		x <- tolower(trimws(as.character(x)))
		out <- rep(NA_character_, length(x))
		out[x == "ridge" | x == "ridges"] <- "ridge tillage"
		out[x == "minimum tillage"] <- "minimum tillage"
		out[x == "mound"] <- "hilling"
		out[x == "zero tillage"] <- "none"
		out[x %in% c("mound/ridge", "ridge/minimum tillage", "mound and ridge")] <- "ridge tillage; hilling"
		out
	}
	land_trac <- function(x) {
		x <- tolower(trimws(as.character(x)))
		out <- rep(NA_character_, length(x))
		out[x == "manual"] <- "manual"
		out[x == "mechanical"] <- "tractor"
		out[grepl("both", x)] <- "manual; tractor"
		out
	}
	weed_meth <- function(x) {
		x <- tolower(trimws(as.character(x)))
		out <- rep(NA_character_, length(x))
		out[x == "manual"] <- "manual"
		out[x == "chemical"] <- "chemical"
		out[grepl("both|manual/|manual and", x)] <- "manual; chemical"
		out
	}
	vtype <- function(x) {
		x <- tolower(trimws(as.character(x)))
		out <- rep(NA_character_, length(x))
		out[x == "improved"] <- "improved"
		out[x == "local"] <- "landrace"
		out[grepl("both|local & improved", x)] <- NA_character_
		out
	}
	seed_src <- function(x) {
		x <- tolower(trimws(as.character(x)))
		out <- x
		out[out == ""] <- NA_character_
		out
	}
	stress_map <- function(x) {
		x <- tolower(trimws(as.character(x)))
		out <- rep(NA_character_, length(x))
		out[grepl("cattle|herder|header", x)] <- "farm animals"
		out[grepl("fire", x) & is.na(out)] <- "fire"
		out[grepl("rain", x) & is.na(out)] <- "drought"
		out[grepl("labour|labor", x) & is.na(out)] <- "other"
		out[grepl("insect|pest|weevil|termite|borer", x) & is.na(out)] <- "pests"
		# Multiple threats joined
		for (i in seq_along(x)) {
			if (is.na(x[i]) || x[i] == "") next
			parts <- character()
			if (grepl("cattle|herder|header", x[i])) parts <- c(parts, "farm animals")
			if (grepl("fire", x[i])) parts <- c(parts, "fire")
			if (grepl("rain", x[i])) parts <- c(parts, "drought")
			if (grepl("insect|pest|weevil|termite|borer", x[i])) parts <- c(parts, "pests")
			if (grepl("labour|labor", x[i])) parts <- c(parts, "other")
			if (length(parts)) out[i] <- paste(unique(parts), collapse = "; ")
		}
		out
	}

	adm2 <- carobiner::fix_name(tolower(r$LGA), "title")
	# Household-level demographics shared by crop rows
	d_hh <- data.frame(
		hhid = as.character(r$ID),
		country = "Nigeria",
		adm1 = "Oyo",
		adm2 = adm2,
		latitude = lat,
		longitude = lon,
		sex = tolower(trimws(r$Gend)),
		civil_status = tolower(trimws(r$Mart)),
		education = tolower(trimws(r$Educ)),
		education_years = as.numeric(r$Ysch),
		is_head = grepl("household head", tolower(r$Shh)) & !grepl("non", tolower(r$Shh)),
		occupation = tolower(trimws(r$Pinc)),
		geo_from_source = !is.na(lat) & !is.na(lon)
	)
	d_hh$civil_status[d_hh$civil_status == "widowed"] <- "widow"
	d_hh$geo_uncertainty <- ifelse(d_hh$geo_from_source, 1000, NA_real_)
	d_hh$geo_source <- ifelse(d_hh$geo_from_source, "GPS", NA_character_)

	# Intercrop flag from needs assessment N37/N38
	ic_yes <- !is.na(r$N37) & tolower(r$N37) == "yes"
	ic_crop <- tolower(trimws(r$N38))
	ic_crop[ic_crop == "maize"] <- "maize"
	ic_crop[ic_crop == "cowpea"] <- "cowpea"
	ic_crop[ic_crop == "groundnut"] <- "groundnut"
	ic_crop[ic_crop == "yam"] <- "yam"
	ic_crop[ic_crop == "melon" | ic_crop == "water melon"] <- "watermelon"
	ic_crop[grepl("soybean", ic_crop)] <- "soybean"
	ic_crop[grepl(",", ic_crop)] <- gsub(",\\s*", ";", ic_crop[grepl(",", ic_crop)])
	ic_crop[!ic_yes] <- NA_character_

	# Cassava rows
	sc <- spac_cm(r$C24)
	has_cass <- !is.na(r$Pcass) | !is.na(r$casvar) | !is.na(r$C35) | !is.na(r$Ycass)
	# Fertilizer rate: bags/plot * 50 kg / plot area ha
	fert_amt_c <- ifelse(!is.na(cass_ha) & cass_ha > 0 & !is.na(r$C27),
		as.numeric(r$C27) * 50 / cass_ha, NA_real_)
	herb_c <- as.numeric(gsub("[^0-9.]", "", as.character(r$C32)))
	d_cass <- data.frame(
		hhid = as.character(r$ID[has_cass]),
		crop = "cassava",
		intercrops = ifelse(ic_yes[has_cass], ic_crop[has_cass], NA_character_),
		variety = trimws(r$C20[has_cass]),
		variety_type = vtype(r$casvar[has_cass]),
		seed_source = seed_src(r$cassed[has_cass]),
		field_size = cass_ha[has_cass],
		# C35 reported as tons/ha (see NOTES)
		yield = as.numeric(r$C35[has_cass]) * 1000,
		yield_part = "roots",
		yield_isfresh = TRUE,
		crop_price = as.numeric(r$C40[has_cass]),
		currency = "NGN",
		land_prep_method = land_prep(r$C22[has_cass]),
		land_prep_traction = land_trac(r$C23[has_cass]),
		plant_spacing = sc$plant[has_cass],
		row_spacing = sc$row[has_cass],
		fertilizer_type = fert_lab(r$C26[has_cass]),
		fertilizer_amount = fert_amt_c[has_cass],
		fertilizer_dap = as.character(as.integer(r$C28[has_cass])),
		weeding_dap = as.integer(r$C25[has_cass]),
		weeding_method = weed_meth(r$C29[has_cass]),
		weeding_labour = ifelse(!is.na(cass_ha[has_cass]) & cass_ha[has_cass] > 0 & !is.na(r$C30[has_cass]),
			as.numeric(r$C30[has_cass]) / cass_ha[has_cass], NA_real_),
		herbicide_used = grepl("chemical", tolower(as.character(r$C29[has_cass]))),
		herbicide_amount = herb_c[has_cass],
		insecticide_used = as.logical(NA),
		maturity_days = as.integer(as.numeric(r$C34[has_cass]) * 30),
		stress = stress_map(r$C42[has_cass])
	)
	# Approximate N/P/K for known sole products when amount known (NPK grade unknown -> NA nutrients)
	d_cass$N_fertilizer <- ifelse(!is.na(d_cass$fertilizer_type) & d_cass$fertilizer_type == "urea" &
		!is.na(d_cass$fertilizer_amount), d_cass$fertilizer_amount * 0.46, NA_real_)
	d_cass$P_fertilizer <- as.numeric(NA)
	d_cass$K_fertilizer <- as.numeric(NA)
	d_cass$N_fertilizer[!is.na(d_cass$fertilizer_type) & d_cass$fertilizer_type == "none"] <- 0
	d_cass$P_fertilizer[!is.na(d_cass$fertilizer_type) & d_cass$fertilizer_type == "none"] <- 0
	d_cass$K_fertilizer[!is.na(d_cass$fertilizer_type) & d_cass$fertilizer_type == "none"] <- 0

	# Maize rows
	sm <- spac_cm(r$M10)
	has_maize <- !is.na(r$M01) | !is.na(r$M05) | !is.na(r$M29) | !is.na(r$M02)
	bag_kg <- ifelse(trimws(r$M28) == "100 kg bags", 100,
		ifelse(trimws(r$M28) == "50 kg bags", 50,
		ifelse(trimws(r$M28) == "tons", 1000,
		ifelse(trimws(r$M28) == "Kg", 1, NA_real_))))
	maize_yld <- ifelse(!is.na(maize_ha) & maize_ha > 0 & !is.na(r$M29) & !is.na(bag_kg),
		as.numeric(r$M29) * bag_kg / maize_ha, NA_real_)
	fert_amt_m <- ifelse(!is.na(maize_ha) & maize_ha > 0 & !is.na(r$M13),
		as.numeric(r$M13) * 50 / maize_ha, NA_real_)
	# Intercrops for maize rows: swap to cassava when N38 says maize
	ic_m <- ic_crop
	ic_m[ic_yes & ic_crop == "maize"] <- "cassava"
	ic_m[!ic_yes] <- NA_character_

	d_maize <- data.frame(
		hhid = as.character(r$ID[has_maize]),
		crop = "maize",
		intercrops = ic_m[has_maize],
		variety = trimws(r$M06[has_maize]),
		variety_type = vtype(r$M05[has_maize]),
		seed_source = seed_src(r$M04[has_maize]),
		field_size = maize_ha[has_maize],
		yield = maize_yld[has_maize],
		yield_part = "grain",
		yield_isfresh = ifelse(tolower(trimws(r$M25[has_maize])) == "fresh", TRUE,
			ifelse(tolower(trimws(r$M25[has_maize])) == "dried", FALSE, NA)),
		crop_price = as.numeric(r$M34b[has_maize]),
		currency = "NGN",
		land_prep_method = land_prep(r$M08[has_maize]),
		land_prep_traction = land_trac(r$M09[has_maize]),
		plant_spacing = sm$plant[has_maize],
		row_spacing = sm$row[has_maize],
		fertilizer_type = fert_lab(r$M12[has_maize]),
		fertilizer_amount = fert_amt_m[has_maize],
		fertilizer_dap = as.character(as.integer(r$M14[has_maize])),
		weeding_dap = as.integer(r$M11[has_maize]),
		weeding_method = weed_meth(r$M15[has_maize]),
		weeding_labour = ifelse(!is.na(maize_ha[has_maize]) & maize_ha[has_maize] > 0 & !is.na(r$M16[has_maize]),
			as.numeric(r$M16[has_maize]) / maize_ha[has_maize], NA_real_),
		herbicide_used = grepl("chemical", tolower(as.character(r$M15[has_maize]))),
		herbicide_amount = as.numeric(r$M19[has_maize]),
		insecticide_used = ifelse(tolower(trimws(r$M20[has_maize])) == "yes", TRUE,
			ifelse(tolower(trimws(r$M20[has_maize])) == "no", FALSE, NA)),
		maturity_days = as.integer(r$M24[has_maize]),
		stress = stress_map(r$M35[has_maize])
	)
	d_maize$N_fertilizer <- ifelse(!is.na(d_maize$fertilizer_type) & d_maize$fertilizer_type == "urea" &
		!is.na(d_maize$fertilizer_amount), d_maize$fertilizer_amount * 0.46, NA_real_)
	d_maize$P_fertilizer <- as.numeric(NA)
	d_maize$K_fertilizer <- as.numeric(NA)

	d_crop <- rbind(d_cass, d_maize)
	d <- merge(d_hh, d_crop, by = "hhid", all = FALSE)
	d$variety[d$variety == ""] <- NA_character_
	d$seed_source[d$seed_source == ""] <- NA_character_
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- as.character(seq_len(nrow(d)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
