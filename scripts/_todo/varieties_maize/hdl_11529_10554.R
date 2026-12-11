# R script for "carob"
# license: GPL (>=3)

## NOTES
# Individual site results are in the "-1" workbooks (06CHTTW1-1, 8-1, 9-1, 28-1); the matching workbooks without "-1" are empty CIMMYT Fieldbook templates.
# Per the CIMMYT Fieldbook Master sheet formula, GrainYieldTons_FieldWt is adjusted to 12.5% grain moisture (yield_moisture = 12.5, yield_isfresh = FALSE).
# PlotSize and PlantStand_NumPerPlot are available at all 4 sites, allowing computation of plant_density and cob_density (from EPPNo).
# Coordinates, elevation, and planting/harvest dates come from 06CHTTW-Locations.xls, joined on set number.
# Disease observations (ear rot incidence, brown spot, rust, maize streak virus, and southern leaf blight severity) are stored in the long table (brown spot in maize refers to Physoderma maydis).

## ISSUES
# Usmajac, Jalisco coordinates in 06CHTTW-Locations.xls (18°55' N, 105°42' W) fall in the Pacific Ocean and were replaced with Usmajac coordinates (19.875, -103.5987; geo_from_source = FALSE), matching hdl_11529_10542.R.
# Fumesua, Ghana planting date is recorded as 2007-07-04 vs harvest 2007-08-16 (43 days, shorter than the 57-59 day anthesis time); corrected to 2007-04-07 (DD/MM/YYYY vs MM/DD/YYYY swap of 07/04/2007, giving a 131-day cycle consistent with other 2007 Fumesua trials).

## MISSING
# on_farm, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.

## NOT PROCESSED
# 06CHTTW1.xls, 8.xls, 9.xls, 28.xls: empty Fieldbook templates with no observation values.
# 06CHTTW-Combined.xls, 06CHTTW-Grain Yield.xls, 06CHTTW-Dendogram.pdf: across-environment summaries and dendrogram derived from the site results.
# GrainYieldTons_GrainWt (site 9): grain-weight yield reported alongside GrainYieldTons_FieldWt (which is available for all 4 sites).
# GrainMoisturePer: harvest grain moisture (%), already used by CIMMYT to adjust reported yield to 12.5% moisture.
# EarPosition (ratio of ear height to plant height), RankNo, Origin, Collaborator, Management ("Optimal").


carob_script <- function(path) {

"
International Late White Hybrid Trial - ILWH0607

Summary results and individual trial results from the International Late White Hybrid - ILWH, (Elite Tropical Late White Normal and QPM Hybrid Trial - CHTTW) conducted in 2006.
"

	uri <- "hdl:11529/10554"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Late White Hybrid Trial - ILWH0607",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;asi;plant_height;ear_height;plant_density;cob_density;root_lodging;stalk_lodging;husk;aspect;ear_aspect",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	dms_num <- function(x) as.numeric(gsub("o|'|°|º", "", trimws(x)))
	fmt_pct <- function(x) ifelse(is.na(x), NA_character_, paste0(x, "%"))
	fmt_15 <- function(x) ifelse(is.na(x), NA_character_, paste0(x, " (1-5)"))
	coalesce_chr <- function(a, b) ifelse(!is.na(a), a, b)

	f1 <- ff[basename(ff) == "06CHTTW-Locations.xls"]
	r1 <- carobiner::read.excel(f1, col_names=FALSE, col_types="text", na=c("", "- - -", "NA"))
	c2 <- trimws(r1[[2]])
	r1 <- r1[!is.na(c2) & !c2 %in% c("Country", "País", "Pais"), ]

	lat <- dms_num(r1[[5]]) + dms_num(r1[[6]]) / 60
	lon <- dms_num(r1[[8]]) + dms_num(r1[[9]]) / 60
	ns <- toupper(trimws(r1[[7]]))
	we <- toupper(trimws(r1[[10]]))
	lat[ns == "S"] <- -abs(lat[ns == "S"])
	lon[we == "W"] <- -abs(lon[we == "W"])

	cty <- carobiner::fix_name(trimws(r1[[2]]), "title")
	cty[cty == "México"] <- "Mexico"

	loc_raw <- gsub("Veracrúz", "Veracruz", trimws(r1[[3]]), fixed=TRUE)
	parts_loc <- strsplit(loc_raw, ",\\s*")
	loc_name <- vapply(parts_loc, `[`, "", 1)
	adm1 <- vapply(parts_loc, function(z) if (length(z) >= 2) z[2] else NA_character_, "")

	locs <- data.frame(
		set_no = as.integer(r1[[4]]),
		country = cty,
		adm1 = adm1,
		location = loc_name,
		latitude = lat,
		longitude = lon,
		elevation = as.numeric(r1[[11]]),
		planting_date = as.character(as.Date(as.numeric(r1[[12]]), origin="1899-12-30")),
		harvest_date = as.character(as.Date(as.numeric(r1[[13]]), origin="1899-12-30")),
		geo_from_source = TRUE,
		geo_uncertainty = NA_real_,
		geo_source = NA_character_
	)
	# Source coordinates for Usmajac (18°55' N, 105°42' W) fall in the Pacific Ocean
	i_usm <- locs$location == "Usmajac"
	locs$latitude[i_usm] <- 19.875
	locs$longitude[i_usm] <- -103.5987
	locs$geo_from_source[i_usm] <- FALSE
	locs$geo_uncertainty[i_usm] <- 5000
	locs$geo_source[i_usm] <- "Usmajac, Jalisco, Mexico"

	# Fumesua 2007-07-04 is a DD/MM/YYYY swap of 07/04/2007 (7 April 2007 -> harvest 2007-08-16 = 131 d)
	i_fum <- locs$location == "Fumesua"
	locs$planting_date[i_fum] <- "2007-04-07"

	read_trial <- function(f) {
		r2 <- carobiner::read.excel(f, sheet="Results", col_names=FALSE, col_types="text", na=c("", ".", "-", "NA"))
		hdr <- trimws(as.character(unlist(r2[1, ])))
		get_chr <- function(nm) {
			i <- which(hdr == nm)
			if (length(i) == 0) return(rep(NA_character_, nrow(r2)))
			trimws(gsub("\\s+", " ", r2[[i[1]]]))
		}
		get_num <- function(nm) as.numeric(get_chr(nm))

		ent_chr <- get_chr("Entry")
		keep <- !is.na(ent_chr) & ent_chr %in% as.character(1:100)
		r2 <- r2[keep, , drop=FALSE]
		entry <- as.integer(get_chr("Entry"))

		ped <- get_chr("BreedersPedigree1")
		nm <- get_chr("Name")
		com <- coalesce_chr(get_chr("Comments1"), get_chr("Comments"))
		is_check <- !is.na(com) & grepl("check", com, ignore.case=TRUE)

		variety <- ped
		use_nm <- is.na(variety) | (is_check & grepl("^local check", variety, ignore.case=TRUE) & !is.na(nm) & !grepl("^(entry|local check)", nm, ignore.case=TRUE))
		variety[use_nm] <- nm[use_nm]
		ped[grepl("^local check", ped, ignore.case=TRUE)] <- NA_character_

		area <- get_num("PlotSize")
		stand <- get_num("PlantStand_NumPerPlot")
		pdens <- stand * 10000 / area

		data.frame(
			set_no = as.integer(get_chr("Site")),
			trial_id = get_chr("NameOfExperiment"),
			variety_code = as.character(entry),
			variety = variety,
			variety_pedigree = ped,
			variety_type = ifelse(is_check, "local check", "hybrid"),
			grain_color = ifelse(is_check, NA_character_, "white"),
			treatment = variety,
			# Fieldbook Master formula adjusts GrainYieldTons_FieldWt to 12.5% moisture
			yield = get_num("GrainYieldTons_FieldWt") * 1000,
			yield_moisture = 12.5,
			yield_isfresh = FALSE,
			yield_part = "grain",
			anthesis_days = get_num("AnthesisDate"),
			asi = get_num("ASI"),
			plant_height = get_num("PlantHeightCm"),
			ear_height = get_num("EarHeightCm"),
			plot_area = area,
			plant_density = pdens,
			cob_density = pdens * get_num("EPPNo"),
			root_lodging = fmt_pct(get_num("RootLodgingPer")),
			stalk_lodging = fmt_pct(get_num("StemLodgingPer")),
			husk = coalesce_chr(fmt_pct(get_num("BadHuskCoverPer")), fmt_15(get_num("HuskCover1_5"))),
			aspect = get_num("PlantAspect1_5"),
			ear_aspect = get_num("EarAspect1_5"),
			ear_rot = get_num("EarRotTotalPer"),
			brown_spot = get_num("BrownSpot1_5"),
			rust = get_num("CommonRust1_5"),
			streak = get_num("VirusMaizeStreak1_5"),
			south_blight = get_num("LeafBlightMaydis1_5")
		)
	}

	f2 <- ff[basename(ff) %in% c("06CHTTW1-1.xls", "06CHTTW8-1.xls", "06CHTTW9-1.xls", "06CHTTW28-1.xls")]
	d <- do.call(rbind, lapply(f2, read_trial))
	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$is_survey <- FALSE
	d$record_id <- seq_len(nrow(d))

	i_er <- !is.na(d$ear_rot)
	i_bs <- !is.na(d$brown_spot)
	i_ru <- !is.na(d$rust)
	i_st <- !is.na(d$streak)
	i_sb <- !is.na(d$south_blight)
	long <- rbind(
		data.frame(
			record_id = d$record_id[i_er],
			disease = "ear rot",
			disease_incidence = fmt_pct(d$ear_rot[i_er]),
			disease_severity = NA_character_
		),
		data.frame(
			record_id = d$record_id[i_bs],
			disease = "brown spot",
			disease_incidence = NA_character_,
			disease_severity = fmt_15(d$brown_spot[i_bs])
		),
		data.frame(
			record_id = d$record_id[i_ru],
			disease = "rust",
			disease_incidence = NA_character_,
			disease_severity = fmt_15(d$rust[i_ru])
		),
		data.frame(
			record_id = d$record_id[i_st],
			disease = "maize streak virus",
			disease_incidence = NA_character_,
			disease_severity = fmt_15(d$streak[i_st])
		),
		data.frame(
			record_id = d$record_id[i_sb],
			disease = "southern leaf blight",
			disease_incidence = NA_character_,
			disease_severity = fmt_15(d$south_blight[i_sb])
		)
	)
	d[c("set_no", "ear_rot", "brown_spot", "rust", "streak", "south_blight")] <- NULL

	carobiner::write_files(path, meta, d, long=long)
}
