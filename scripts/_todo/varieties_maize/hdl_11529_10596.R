# R script for "carob"
# license: GPL (>=3)

## ISSUES
# San Jose Iturbide, Gto. (Set 1, Mexico) prints planting_date 2004-04-18 (serial 38095) and harvest_date 2005-10-30 (560 days — 1-year typo for 2005, matching sibling 2005 trial planted 2005-04-20 by the same cooperator); corrected planting_date to 2005-04-18, and assigned San Jose Iturbide coordinates (21.000 N, -100.383 W, geo_from_source = FALSE) because source coordinates are blank.
# Mixquiahuala (Set 16, Mexico) prints 2004-06-08 to 2004-12-13 (both 2004 in a 2005 trial; kept as written).
# Cuendo (Set 10, Estado de Mexico) prints 18°17' N, 98°37' W (Puebla/Guerrero border, ~215 km away); corrected to Cuendo, Atlacomulco (19.800 N, -99.946 W, geo_from_source = FALSE).
# Bako (Sets 23 and 24, Ethiopia) prints 5°51' N, 37°5' E (southern Ethiopia, ~360 km south of Bako ARC); corrected to Bako Agricultural Research Center (9.117 N, 37.050 E, geo_from_source = FALSE).
# Coatlinchan, Edo. Mex (Set 27, Mexico) shares Montecillo's rounded coordinates (19°29' N, 98°53' W) in -Locations.xls; assigned San Miguel Coatlinchan coordinates (19.448 N, -98.873 W, geo_from_source = FALSE).
# Kitale (Set 31, Kenya) is absent from -Locations.xls (no coordinates, elevation, or dates); assigned Kitale coordinates (1.017 N, 35.000 E, geo_from_source = FALSE).
# Mixquiahuala (Set 15, 05CHTHIW15.xls) has no grain-yield column and no planting/harvest dates; El Batan (Set 17) and Bako (Sets 23 and 24) have no harvest date.

## NEW VARIABLES
# ears_per_plant_: ears per plant (ratio; plot area is absent so cob_density cannot be computed).

## MISSING
# on_farm and irrigated are not reported; N_fertilizer, P_fertilizer, K_fertilizer, and rain are only reported for Set 20 (Rancho Guadalupe, Metepec).

## NOTES
# Variety means (including the local check at each site) are in the 13 individual trial workbooks; grain yield (kg/ha) is standardized to 15% moisture per CIMMYT 2005 IMTP protocol (confirmed by "Moisture 15% (Humedad 15%)" comment in 05CHTHIW16.xls; yield_moisture = 15, yield_isfresh = FALSE).
# Entries 1-11 are named by their hybrid pedigrees across all 13 sets (variety_type = "hybrid"); Entry 12 is Local Check (variety_type = NA).
# " (2)" is stripped from Bako (2) (Set 24) in location while trial_id preserves set_no; Bare Tips (%) in Set 23 is stored in husk.
# Fertilizer rates (Set 20: 180 kg N, 90 kg P2O5, 60 kg K2O converted to elemental P and K per CIMMYT 2005 Form-A), rainfall, soil texture, drought stress, and management flags come from the Agroecological Information block at the bottom of each sheet.
# Disease scores are stored in the long table (Smut Carbon -> "smut"; Head Smut -> "head smut"; Fusarium -> "fusarium"; Helm. turcicum -> "maize leaf blight"; Puccinia spp / Southern rust -> "rust"; GLS -> "gray leaf spot"; Sheath Blight -> "sheath blight"; MSV -> "maize streak virus").

## NOT PROCESSED
# 05CHTHIW-Combined.xls: across-site summary repeating location means.
# Moist (%): harvest grain moisture (%), already used to adjust grain yield to 15% moisture.
# Over Best Check (%): derived from yield.
# Plant Harv (no.) and Plnts Germ. (no.): per-plot plant counts without plot area.
# Agroecological soil pH and organic matter ranges (categorical brackets) and Crop Season (Major/Minor).


carob_script <- function(path) {

"
International Intermediate White Hybrid trial - IIWH0514

Summary results and individual trial results from the International Intermediate White Hybrid - IIWH, (Highland Intermediate White Hybrid - CHTHIW) conducted in 2005.
"

	uri <- "hdl:11529/10596"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Intermediate White Hybrid trial - IIWH0514",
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
	f1 <- ff[basename(ff) == "05CHTHIW-Locations.xls"]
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
	loc_name <- sub("\\s*\\(2\\)$", "", trimws(as.character(r1[[3]])))
	loc_name <- carobiner::fix_name(loc_name, "title")
	loc_name[loc_name == "Mixquihuala"] <- "Mixquiahuala"

	locs <- data.frame(
		set_no = as.integer(r1[[4]]),
		country = carobiner::fix_name(trimws(as.character(r1[[2]])), "title"),
		location = loc_name,
		latitude = lat,
		longitude = lon,
		elevation = as.numeric(r1[[11]]),
		planting_date = excel_date(r1[[12]]),
		harvest_date = excel_date(r1[[13]]),
		geo_from_source = !is.na(lat) & !is.na(lon),
		geo_uncertainty = NA_real_,
		geo_source = NA_character_
	)
	# San Jose Iturbide (Set 1): blank coords; planting 2004-04-18 is a 1-year typo for 2005-04-18 (harvest 2005-10-30)
	i_sji <- locs$set_no == 1L
	locs$planting_date[i_sji] <- "2005-04-18"
	locs$latitude[i_sji] <- 21.000
	locs$longitude[i_sji] <- -100.383
	locs$geo_from_source[i_sji] <- FALSE
	locs$geo_uncertainty[i_sji] <- 10000
	locs$geo_source[i_sji] <- "estimate"

	# Cuendo (Set 10): source prints 18°17' N, 98°37' W (Puebla/Guerrero border); Cuendo, Atlacomulco is 19.800 N, -99.946 W
	i_cue <- locs$set_no == 10L
	locs$latitude[i_cue] <- 19.800
	locs$longitude[i_cue] <- -99.946
	locs$geo_from_source[i_cue] <- FALSE
	locs$geo_uncertainty[i_cue] <- 5000
	locs$geo_source[i_cue] <- "estimate"

	# Bako (Sets 23 and 24): source prints 5°51' N, 37°5' E (southern Ethiopia); Bako ARC is 9.117 N, 37.050 E
	i_bako <- locs$set_no %in% c(23L, 24L)
	locs$latitude[i_bako] <- 9.117
	locs$longitude[i_bako] <- 37.050
	locs$geo_from_source[i_bako] <- FALSE
	locs$geo_uncertainty[i_bako] <- 5000
	locs$geo_source[i_bako] <- "estimate"

	# Coatlinchan (Set 27): source duplicates Montecillo coords (19°29' N, 98°53' W); San Miguel Coatlinchan is 19.448 N, -98.873 W
	i_coa <- locs$set_no == 27L
	locs$latitude[i_coa] <- 19.448
	locs$longitude[i_coa] <- -98.873
	locs$geo_from_source[i_coa] <- FALSE
	locs$geo_uncertainty[i_coa] <- 3000
	locs$geo_source[i_coa] <- "estimate"

	# Set 31 (Kitale, Kenya) is absent from -Locations.xls
	locs <- rbind(locs, data.frame(
		set_no = 31L,
		country = "Kenya",
		location = "Kitale",
		latitude = 1.017,
		longitude = 35.000,
		elevation = NA_real_,
		planting_date = NA_character_,
		harvest_date = NA_character_,
		geo_from_source = FALSE,
		geo_uncertainty = 10000,
		geo_source = "estimate"
	))

	# Build entry lookup (entries 1-11 are pedigrees; 12 is Local Check)
	r_ref <- carobiner::read.excel(ff[basename(ff) == "05CHTHIW1.xls"], sheet="Results", col_names=FALSE, col_types="text", na=c("", "NA"))
	ped_map <- data.frame(
		entry_no = c(as.integer(r_ref[[1]][9:19]), 12L),
		variety = c(clean_str(r_ref[[2]][9:19]), "Local Check")
	)

	dis_specs <- rbind(
		c("head smut", "head smut"),
		c("smut", "smut"),
		c("fusa", "fusarium"),
		c("ear rot", "ear rot"),
		c("\\bgls\\b", "gray leaf spot"),
		c("turcicum", "maize leaf blight"),
		c("puccinia|southern rust", "rust"),
		c("sheath blight", "sheath blight"),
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
		id <- sub("-1$", "", sub("\\.xls$", "", basename(f), ignore.case=TRUE))
		set_no <- as.integer(sub("^05CHTHIW", "", id))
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

		entry_no <- as.integer(sub[[1]])
		vnm <- ped_map$variety[match(entry_no, ped_map$entry_no)]
		wide <- data.frame(
			set_no = set_no,
			entry_no = entry_no,
			variety_code = as.character(entry_no),
			variety = vnm,
			variety_pedigree = ifelse(entry_no <= 11L, vnm, NA_character_),
			variety_type = ifelse(entry_no <= 11L, "hybrid", NA_character_),
			yield = pull(find_col("Grain Yield")),
			anthesis_days = pull(find_col("Days Pollen")),
			silking_days = pull(find_col("Days Silk")),
			plant_height = pull(find_col("Plnt ht")),
			ear_height = pull(find_col("Ear ht")),
			root_lodging = pull_fmt(find_col("Root Lodg")),
			stalk_lodging = pull_fmt(find_col("Stem Lodg|Stalk Lodg")),
			aspect = pull(find_col("Plant Asp")),
			ear_aspect = pull(find_col("Ear Asp")),
			husk = pull_fmt(find_col("Husk Cover|Bare Tips")),
			ears_per_plant_ = pull(find_col("Ears/")),
			N_fertilizer = n_fert,
			P_fertilizer = p_fert,
			K_fertilizer = k_fert,
			rain = rain_mm,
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
		"05CHTHIW1.xls", "05CHTHIW8.xls", "05CHTHIW10.xls", "05CHTHIW15.xls",
		"05CHTHIW16.xls", "05CHTHIW17.xls", "05CHTHIW20-1.xls", "05CHTHIW22.xls",
		"05CHTHIW23.xls", "05CHTHIW24.xls", "05CHTHIW27.xls", "05CHTHIW31.xls",
		"05CHTHIW32.xls"
	)]
	parts <- lapply(f2, read_trial)
	d <- do.call(rbind, lapply(parts, function(x) x$wide))
	long <- do.call(rbind, lapply(parts, function(x) x$long))

	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$grain_color <- "white"
	d$treatment <- d$variety
	d$yield_part <- "grain"
	# CIMMYT 2005 IMTP grain yield is standardized to 15% moisture (confirmed by Set 16 comment)
	d$yield_moisture <- ifelse(!is.na(d$yield), 15, NA_real_)
	d$yield_isfresh <- ifelse(!is.na(d$yield), FALSE, NA)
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
