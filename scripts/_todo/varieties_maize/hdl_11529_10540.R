# R script for "carob"
# license: GPL (>=3)

## NOTES
# Individual site results are in the "-1" workbooks (07CHTTY6-1, 7-1, 13-1, 14-1, 17-1, 18-1, 20-1, 36-1, 45-1); the matching workbooks without "-1" are empty CIMMYT Fieldbook templates.
# Per the CIMMYT Fieldbook Master sheet formula, GrainYieldTons_FieldWt is adjusted to 12.5% grain moisture (yield_moisture = 12.5, yield_isfresh = FALSE).
# Coordinates, elevation, and planting/harvest dates come from 07CHTTY-Locations.xls, joined on set number (site 45 lists harvest date 5-Septiembre-2007 in 07CHTTY45-1.xls vs 2007-09-15 in Locations.xls).
# La Vizcaina, Colombia (site 14, collaborator C. Peluha) lacks coordinates in Locations.xls and was georeferenced to Campo Experimental Palmar de La Vizcaina, Barrancabermeja, Santander (6.9869, -73.7056; geo_from_source = FALSE).
# Ear rot incidence (8 sites), gray leaf spot severity (site 6), and corn stunt incidence (site 45) are stored in the long table.

## ISSUES
# La Vizcaina (Colombia) had no coordinates or elevation in 07CHTTY-Locations.xls; coordinates were georeferenced offline to Palmar de La Vizcaina, Santander (geo_from_source = FALSE, geo_uncertainty = 5000 m).

## NEW VARIABLES
# ears_per_plant_: number of ears per plant (EPPNo; ears/plant).

## MISSING
# on_farm, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.

## NOT PROCESSED
# 07CHTTY6.xls, 7.xls, 13.xls, 14.xls, 17.xls, 18.xls, 20.xls, 36.xls, 45.xls: empty Fieldbook templates with no observation values.
# 07CHTTY-Combined.xls, 07CHTTY-Grain Yield.xls, 07CHTTY-Dendogram.pdf: across-environment summaries and dendrogram derived from the site results.
# GrainYieldTons_GrainWt (sites 7 and 36): grain-weight yield reported alongside GrainYieldTons_FieldWt (which is available for all 9 sites).
# GrainMoisturePer: harvest grain moisture (%), already used by CIMMYT to adjust reported yield to 12.5% moisture.
# EarPosition (ratio of ear height to plant height), RankNo, SelectionIndex, StockID, BreedersPedigree2, Origin, Collaborator, Management ("Optimal"), MegaEnv.


carob_script <- function(path) {

"
International Late Yellow Hybrid Trial - ILYH0704

Summary results and individual trial results from the International Late Yellow Hybrid - ILYH, (Elite Tropical Late Yellow Normal and QPM Hybrid Trial - CHTTY) conducted in 2007.
"

	uri <- "hdl:11529/10540"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Late Yellow Hybrid Trial - ILYH0704",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;asi;plant_height;ear_height;plant_density;ears_per_plant_;root_lodging;stalk_lodging;husk;grain_texture;aspect;ear_aspect",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 88,
		carob_effort = 0
	)

	dms_num <- function(x) as.numeric(gsub("o|'", "", trimws(x)))
	fmt_pct <- function(x) ifelse(is.na(x), NA_character_, paste0(x, "%"))
	fmt_15 <- function(x) ifelse(is.na(x), NA_character_, paste0(x, " (1-5)"))
	coalesce_chr <- function(a, b) ifelse(!is.na(a), a, b)

	f1 <- ff[basename(ff) == "07CHTTY-Locations.xls"]
	r1 <- carobiner::read.excel(f1, col_names=FALSE, col_types="text", na=c("", "- - -", "NA"))
	c2 <- trimws(r1[[2]])
	r1 <- r1[!is.na(c2) & !c2 %in% c("Country", "País", "Pais"), ]

	lat <- dms_num(r1[[5]]) + dms_num(r1[[6]]) / 60
	lon <- dms_num(r1[[8]]) + dms_num(r1[[9]]) / 60
	ns <- toupper(trimws(r1[[7]]))
	we <- toupper(trimws(r1[[10]]))
	lat[which(ns == "S")] <- -abs(lat[which(ns == "S")])
	lon[which(we == "W")] <- -abs(lon[which(we == "W")])

	locs <- data.frame(
		set_no = as.integer(r1[[4]]),
		country = carobiner::fix_name(trimws(r1[[2]]), "title"),
		adm1 = NA_character_,
		adm2 = NA_character_,
		location = trimws(r1[[3]]),
		latitude = lat,
		longitude = lon,
		elevation = as.numeric(r1[[11]]),
		planting_date = as.character(as.Date(as.numeric(r1[[12]]), origin="1899-12-30")),
		harvest_date = as.character(as.Date(as.numeric(r1[[13]]), origin="1899-12-30")),
		geo_from_source = !is.na(lat) & !is.na(lon),
		geo_uncertainty = NA_real_,
		geo_source = NA_character_
	)
	# Georeference La Vizcaina, Colombia (FENALCE/Cenipalma site, Barrancabermeja, Santander)
	i_vz <- locs$set_no == 14
	locs$adm1[i_vz] <- "Santander"
	locs$adm2[i_vz] <- "Barrancabermeja"
	locs$location[i_vz] <- "La Vizcaína"
	locs$latitude[i_vz] <- 6.9869
	locs$longitude[i_vz] <- -73.7056
	locs$geo_from_source[i_vz] <- FALSE
	locs$geo_uncertainty[i_vz] <- 5000
	locs$geo_source[i_vz] <- "Palmar de La Vizcaina, Barrancabermeja, Santander, Colombia"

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

		data.frame(
			set_no = as.integer(get_chr("Site")),
			trial_id = get_chr("NameOfExperiment"),
			variety_code = as.character(entry),
			variety = variety,
			variety_pedigree = ped,
			variety_type = ifelse(is_check, "local check", "hybrid"),
			grain_color = ifelse(is_check, NA_character_, "yellow"),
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
			plant_density = stand * 10000 / area,
			ears_per_plant_ = get_num("EPPNo"),
			root_lodging = coalesce_chr(fmt_pct(get_num("RootLodgingPer")), fmt_15(get_num("RootLodging1_5"))),
			stalk_lodging = coalesce_chr(fmt_pct(get_num("StemLodgingPer")), fmt_15(get_num("StemLodging1_5"))),
			husk = coalesce_chr(fmt_pct(get_num("BadHuskCoverPer")), fmt_15(get_num("BadHuskCover1_5"))),
			grain_texture = fmt_15(get_num("GrainTexture1_5")),
			aspect = get_num("PlantAspect1_5"),
			ear_aspect = get_num("EarAspect1_5"),
			ear_rot = get_num("EarRotTotalPer"),
			gray_leaf = get_num("GrayLeafSpot1_5"),
			corn_stunt = get_num("CornStuntPer")
		)
	}

	f2 <- ff[basename(ff) %in% c(
		"07CHTTY6-1.xls", "07CHTTY7-1.xls", "07CHTTY13-1.xls", "07CHTTY14-1.xls",
		"07CHTTY17-1.xls", "07CHTTY18-1.xls", "07CHTTY20-1.xls", "07CHTTY36-1.xls",
		"07CHTTY45-1.xls"
	)]
	d <- do.call(rbind, lapply(f2, read_trial))
	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$is_survey <- FALSE
	d$record_id <- seq_len(nrow(d))

	i_er <- !is.na(d$ear_rot)
	i_gl <- !is.na(d$gray_leaf)
	i_cs <- !is.na(d$corn_stunt)
	long <- rbind(
		data.frame(
			record_id = d$record_id[i_er],
			disease = "ear rot",
			disease_incidence = fmt_pct(d$ear_rot[i_er]),
			disease_severity = NA_character_
		),
		data.frame(
			record_id = d$record_id[i_gl],
			disease = "gray leaf spot",
			disease_incidence = NA_character_,
			disease_severity = fmt_15(d$gray_leaf[i_gl])
		),
		data.frame(
			record_id = d$record_id[i_cs],
			disease = "corn stunt",
			disease_incidence = fmt_pct(d$corn_stunt[i_cs]),
			disease_severity = NA_character_
		)
	)
	d[c("set_no", "ear_rot", "gray_leaf", "corn_stunt")] <- NULL

	carobiner::write_files(path, meta, d, long=long)
}
