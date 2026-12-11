# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Cuendo, Rancho Alcibar (Set 11, Mexico) prints harvest date 1/12/2005 (serial 38364 = 2005-01-12, before planting 2005-04-21) due to DD/MM/YYYY vs MM/DD/YYYY swap; corrected to 2005-12-01 (224 days after planting, consistent with December harvests at Cuendo in sibling 2005 trials).
# Cuendo, Rancho Alcibar (Set 11, 2600 masl, Estado de Mexico) prints 18°17' N, 98°37' W (Puebla/Guerrero border, ~215 km away); corrected to Cuendo, Atlacomulco (19.800 N, -99.946 W, geo_from_source = FALSE).
# Bako (Set 21) and Ambo (Set 22, Ethiopia) both print 8°58' N, 77°52' E (India — digit typo for 37° E) and 2225 masl (Ambo elevation); corrected to Bako Agricultural Research Center (9.117 N, 37.050 E) and Ambo (8.967 N, 37.867 E) with geo_from_source = FALSE.
# Cuendo (Set 11) prints Tot.Irrigation (mm) = "1 800" (1800 mm, unusually high alongside 580 mm rainfall — possibly 180 mm or 1800 m3/ha); kept as 1800 mm.
# Bako (Set 21) has no harvest date; Kitale (Set 30) Agroecological block prints elevation 5944 masl (typo for 1944 masl in -Locations.xls, which is used).

## NEW VARIABLES
# ears_per_plant_: ears per plant (ratio; plot area is absent so cob_density cannot be computed).

## MISSING
# on_farm is not reported; irrigated is only reported for Set 11; K_fertilizer is only reported for Sets 11 and 20.

## NOTES
# Variety means (including the local check at each site) are in the 6 trial workbooks; grain yield (kg/ha) is standardized to 15% moisture per CIMMYT 2005 IMTP protocol (yield_moisture = 15, yield_isfresh = FALSE).
# Entries 1-8 are open-pollinated experimental varieties (variety_type = "OPV"); Entry 9 is LOCAL CHECK-1 (variety_type = NA).
# Fertilizer rates, rainfall, irrigation, soil texture, drought stress, and management flags come from the Agroecological Information block at the bottom of each trial sheet; per CIMMYT 2005 IMTU Form-A, Phosphorus is reported as P2O5 (divided by 2.29) and Potassium as K2O (divided by 1.2051).
# Disease scores are stored in the long table (Smut Carbon -> "smut"; Fusarium -> "fusarium"; Helm. turcicum -> "maize leaf blight"; Common Rust / Southern rust / Puccinia spp -> "rust"; GLS -> "gray leaf spot"; MSV -> "maize streak virus").

## NOT PROCESSED
# 05EVT17HLW-Combined.xls: across-site summary repeating location means.
# Moist (%): harvest grain moisture (%), already used to adjust grain yield to 15% moisture.
# Over Best Check (%): derived from yield.
# Plant Harv (no.) and Plnts Germ. (no.): per-plot plant counts without plot area.
# Agroecological soil pH and organic matter ranges (categorical brackets) and Crop Season (Major/Minor).


carob_script <- function(path) {

"
International Late White Variety Trial - ILWV0513

Summary results and individual trial results from the International Late White Variety - ILWV, (Highland Late Normal and QPM Varieties - EVT17HLW) conducted in 2005.
"

	uri <- "hdl:11529/10595"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Late White Variety Trial - ILWV0513",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;silking_days;plant_height;ear_height;root_lodging;stalk_lodging;aspect;ear_aspect;husk;ears_per_plant_",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 88,
		carob_effort = 0
	)

	dms_piece <- function(x) {
		y <- trimws(gsub("o|°|'", "", as.character(x)))
		y[is.na(y) | y %in% c("", "NA", "- - -", "-")] <- NA_character_
		as.numeric(y)
	}
	excel_date <- function(x) {
		y <- trimws(as.character(x))
		y[is.na(y) | y %in% c("", "NA", "- - -", "-")] <- NA_character_
		as.character(as.Date(as.numeric(y), origin="1899-12-30"))
	}
	clean_str <- function(x) {
		x <- trimws(gsub("\\s+", " ", as.character(x)))
		x[is.na(x) | x == ""] <- NA_character_
		x
	}
	fmt_unit <- function(vals, unit_str) {
		out <- rep(NA_character_, length(vals))
		ok <- !is.na(vals)
		if (grepl("%", unit_str)) out[ok] <- paste0(vals[ok], "%")
		else if (grepl("1-5|1_5", unit_str)) out[ok] <- paste0(vals[ok], " (1-5)")
		else if (grepl("1-9", unit_str)) out[ok] <- paste0(vals[ok], " (1-9)")
		else out[ok] <- as.character(vals[ok])
		out
	}
	agro_labels <- tolower(c(
		"Latitude", "Longitude", "Elevation (masl)", "Nitrogen (Kg/ha)", "Phosphorus  (Kg/ha)", "Potassim  (Kg/ha)", "Set No.",
		"Date Planted", "Date Harvested", "Weather", "Tot.Rainfall (mm)", "Tot.Irrigation (mm)", "Gen.Performance", "Crop Season",
		"Sowing Time", "Disease Prob.", "Insect Prob.", "Weed Prob.", "Nutrient Prob.", "Soil Toxicity",
		"Drought", "Frost", "Insect Ctrl.", "Chem.Weed.Ctrl", "Organic Fert.", "Liming", "Soil Texture", "Org.Matter(%)", "Soil(PH)"
	))
	get_agro <- function(r, start_row, label) {
		sub <- r[start_row:nrow(r), , drop=FALSE]
		for (ri in seq_len(nrow(sub))) {
			rowv <- trimws(as.character(unlist(sub[ri, ])))
			rowv[is.na(rowv)] <- ""
			j <- which(tolower(rowv) == tolower(label))
			if (!length(j)) next
			for (k in seq.int(j[1] + 1L, min(ncol(sub), j[1] + 3L))) {
				val <- rowv[k]
				if (nzchar(val)) {
					if (val %in% c("-", "- - -", "X") || tolower(val) %in% agro_labels) return(NA_character_)
					return(val)
				}
			}
		}
		NA_character_
	}
	agro_num <- function(x) {
		if (is.na(x)) return(NA_real_)
		as.numeric(gsub(" ", "", x))
	}
	map_texture <- function(x) {
		if (is.na(x)) return(NA_character_)
		m <- c(
			"clay loam" = "clay loam",
			"limo arcilloso" = "clay loam",
			"sandy loam" = "sandy loam",
			"limo arenoso" = "sandy loam",
			"clay" = "clay",
			"arcilloso" = "clay"
		)
		unname(m[tolower(trimws(x))])
	}
	map_drought <- function(x) {
		if (is.na(x)) return(list(stress=NA_character_, flag=NA))
		k <- tolower(trimws(x))
		if (k %in% c("not present or negligible", "not present or negligibled", "no presente o insignificante")) return(list(stress="none", flag=FALSE))
		if (k %in% c("slight", "ligero")) return(list(stress="slight", flag=TRUE))
		if (k %in% c("moderate", "moderado")) return(list(stress="moderate", flag=TRUE))
		if (k %in% c("heavy", "severe", "severo")) return(list(stress="severe", flag=TRUE))
		list(stress=NA_character_, flag=NA)
	}
	map_yn <- function(x) {
		if (is.na(x)) return(NA)
		k <- tolower(trimws(x))
		if (k %in% c("yes", "si", "sí")) return(TRUE)
		if (k == "no") return(FALSE)
		NA
	}

	# Read locations workbook
	f1 <- ff[basename(ff) == "05EVT17HLW-Locations.xls"]
	r1 <- carobiner::read.excel(f1, col_names=FALSE, col_types="text", na=c("", "NA", "- - -"))
	c2 <- trimws(as.character(r1[[2]]))
	hdr <- which(c2 == "Country")[1]
	r1 <- r1[seq.int(hdr + 1L, nrow(r1)), ]
	r1 <- r1[!is.na(r1[[4]]) & !r1[[4]] %in% c("Set No."), ]
	lat <- dms_piece(r1[[5]]) + dms_piece(r1[[6]]) / 60
	lon <- dms_piece(r1[[8]]) + dms_piece(r1[[9]]) / 60
	ns <- toupper(trimws(as.character(r1[[7]])))
	we <- toupper(trimws(as.character(r1[[10]])))
	lat[!is.na(ns) & ns == "S"] <- -abs(lat[!is.na(ns) & ns == "S"])
	lon[!is.na(we) & we == "W"] <- -abs(lon[!is.na(we) & we == "W"])

	locs <- data.frame(
		set_no = as.integer(r1[[4]]),
		country = carobiner::fix_name(trimws(as.character(r1[[2]])), "title"),
		location = carobiner::fix_name(trimws(as.character(r1[[3]])), "title"),
		latitude = lat,
		longitude = lon,
		elevation = as.numeric(r1[[11]]),
		planting_date = excel_date(r1[[12]]),
		harvest_date = excel_date(r1[[13]]),
		geo_from_source = !is.na(lat) & !is.na(lon),
		geo_uncertainty = NA_real_,
		geo_source = NA_character_
	)
	# Cuendo, Rancho Alcibar (Set 11): harvest 1/12/2005 is DD/MM/YYYY for 2005-12-01 (planted 2005-04-21); source coords 18°17'N 98°37'W fall in Puebla/Guerrero
	i_cue <- locs$set_no == 11L
	locs$harvest_date[i_cue] <- "2005-12-01"
	locs$latitude[i_cue] <- 19.800
	locs$longitude[i_cue] <- -99.946
	locs$geo_from_source[i_cue] <- FALSE
	locs$geo_uncertainty[i_cue] <- 5000
	locs$geo_source[i_cue] <- "estimate"

	# Bako (Set 21) and Ambo (Set 22): source printed 8°58' N, 77°52' E (India, typo for 37° E)
	i_bako <- locs$set_no == 21L
	locs$latitude[i_bako] <- 9.117
	locs$longitude[i_bako] <- 37.050
	locs$geo_from_source[i_bako] <- FALSE
	locs$geo_uncertainty[i_bako] <- 5000
	locs$geo_source[i_bako] <- "estimate"
	i_ambo <- locs$set_no == 22L
	locs$latitude[i_ambo] <- 8 + 58 / 60
	locs$longitude[i_ambo] <- 37 + 52 / 60
	locs$geo_from_source[i_ambo] <- FALSE
	locs$geo_uncertainty[i_ambo] <- 5000
	locs$geo_source[i_ambo] <- "corrected source typo"

	dis_specs <- rbind(
		c("fusa", "fusarium"),
		c("smut", "smut"),
		c("ear rot", "ear rot"),
		c("\\bgls\\b", "gray leaf spot"),
		c("turcicum", "maize leaf blight"),
		c("common rust|southern rust|puccinia", "rust"),
		c("\\bmsv\\b", "maize streak virus")
	)

	empty_long <- function() {
		data.frame(
			set_no = integer(),
			entry_no = integer(),
			disease = character(),
			disease_incidence = character(),
			disease_severity = character()
		)
	}

	read_trial <- function(f) {
		r <- carobiner::read.excel(f, col_names=FALSE, col_types="text", na=c("", ".", "-", "- - -"))
		set_no <- as.integer(sub("^05EVT17HLW([0-9]+)\\.xls$", "\\1", basename(f), ignore.case=TRUE))
		h1 <- ifelse(is.na(r[5, ]), "", trimws(as.character(unlist(r[5, ]))))
		h2 <- ifelse(is.na(r[6, ]), "", trimws(as.character(unlist(r[6, ]))))
		unit <- ifelse(is.na(r[7, ]), "", trimws(as.character(unlist(r[7, ]))))
		nm <- trimws(paste(h1, h2))

		c2 <- ifelse(is.na(r[[2]]), "", trimws(as.character(r[[2]])))
		i_mean <- which(c2 == "Mean")[1]
		i_chk <- which(c2 == "Checks (Testigos)")[1]
		i_cm <- which(c2 == "Check Means")[1]
		rows <- c(seq.int(9L, i_mean - 1L), seq.int(i_chk + 1L, i_cm - 1L))
		sub <- r[rows, , drop=FALSE]
		n <- nrow(sub)

		find_col <- function(pat) {
			i <- grep(pat, nm, ignore.case=TRUE)
			if (!length(i)) return(NA_integer_)
			i[1]
		}
		pull <- function(i) {
			if (is.na(i)) return(rep(NA_real_, n))
			as.numeric(sub[[i]])
		}
		pull_fmt <- function(i) {
			if (is.na(i)) return(rep(NA_character_, n))
			fmt_unit(as.numeric(sub[[i]]), unit[i])
		}

		i_agro <- which(grepl("Agroecological", ifelse(is.na(r[[1]]), "", r[[1]]), ignore.case=TRUE))[1]
		dr <- map_drought(get_agro(r, i_agro, "Drought"))
		# CIMMYT 2005 Form-A records Phosphorus as P2O5 and Potassium as K2O
		n_fert <- agro_num(get_agro(r, i_agro, "Nitrogen (Kg/ha)"))
		p_fert <- agro_num(get_agro(r, i_agro, "Phosphorus  (Kg/ha)")) / 2.29
		k_fert <- agro_num(get_agro(r, i_agro, "Potassim  (Kg/ha)")) / 1.2051
		rain_mm <- agro_num(get_agro(r, i_agro, "Tot.Rainfall (mm)"))
		irrig_mm <- agro_num(get_agro(r, i_agro, "Tot.Irrigation (mm)"))

		entry_no <- as.integer(sub[[1]])
		vnm <- clean_str(sub[[2]])
		wide <- data.frame(
			set_no = set_no,
			entry_no = entry_no,
			variety_code = as.character(entry_no),
			variety = vnm,
			variety_type = ifelse(entry_no <= 8L, "OPV", NA_character_),
			yield = pull(find_col("Grain Yield")),
			anthesis_days = pull(find_col("Days Pollen")),
			silking_days = pull(find_col("Days Silk")),
			plant_height = pull(find_col("Plnt ht")),
			ear_height = pull(find_col("Ear ht")),
			root_lodging = pull_fmt(find_col("Root Lodg")),
			stalk_lodging = pull_fmt(find_col("Stem Lodg|Stalk Lodg")),
			aspect = pull(find_col("Plant Asp")),
			ear_aspect = pull(find_col("Ear Asp")),
			husk = pull_fmt(find_col("Husk Cover")),
			ears_per_plant_ = pull(find_col("Ears/")),
			N_fertilizer = n_fert,
			P_fertilizer = p_fert,
			K_fertilizer = k_fert,
			rain = rain_mm,
			irrigated = if (!is.na(irrig_mm)) irrig_mm > 0 else NA,
			irrigation_amount = irrig_mm,
			soil_texture = map_texture(get_agro(r, i_agro, "Soil Texture")),
			drought_stress = dr$stress,
			drought = dr$flag,
			insecticide_used = map_yn(get_agro(r, i_agro, "Insect Ctrl.")),
			herbicide_used = map_yn(get_agro(r, i_agro, "Chem.Weed.Ctrl")),
			OM_used = map_yn(get_agro(r, i_agro, "Organic Fert.")),
			lime_used = map_yn(get_agro(r, i_agro, "Liming"))
		)

		long <- empty_long()
		used <- integer()
		for (k in seq_len(nrow(dis_specs))) {
			hits <- setdiff(grep(dis_specs[k, 1], nm, ignore.case=TRUE), used)
			if (!length(hits)) next
			i <- hits[1]
			used <- c(used, i)
			v <- pull(i)
			ok <- !is.na(v)
			if (!any(ok)) next
			is_pct <- grepl("%", unit[i])
			txt <- fmt_unit(v[ok], unit[i])
			piece <- data.frame(
				set_no = set_no,
				entry_no = entry_no[ok],
				disease = dis_specs[k, 2],
				disease_incidence = if (is_pct) txt else NA_character_,
				disease_severity = if (!is_pct) txt else NA_character_
			)
			long <- rbind(long, piece)
		}
		list(wide=wide, long=long)
	}

	f2 <- ff[basename(ff) %in% c(
		"05EVT17HLW11.xls", "05EVT17HLW20.xls", "05EVT17HLW21.xls",
		"05EVT17HLW22.xls", "05EVT17HLW30.xls", "05EVT17HLW31.xls"
	)]
	parts <- lapply(f2, read_trial)
	d <- do.call(rbind, lapply(parts, function(x) x$wide))
	long <- do.call(rbind, lapply(parts, function(x) x$long))

	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$grain_color <- "white"
	d$treatment <- d$variety
	d$yield_part <- "grain"
	# CIMMYT 2005 IMTP grain yield is standardized to 15% moisture
	d$yield_moisture <- 15
	d$yield_isfresh <- FALSE
	d$trial_id <- paste(d$set_no, d$location, sep="_")
	d$is_survey <- FALSE
	d$record_id <- as.integer(seq_len(nrow(d)))

	long <- merge(long, d[, c("set_no", "entry_no", "record_id")], by=c("set_no", "entry_no"))
	long$set_no <- NULL
	long$entry_no <- NULL
	d$set_no <- NULL
	d$entry_no <- NULL

	carobiner::write_files(path, meta, d, long=long)
}
