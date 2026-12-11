# R script for "carob"
# license: GPL (>=3)

## NOTES
# Individual site results are in the "-1" workbooks (09CHTHLY7-1, 8-1, 9-1, 10-1, 11-1, 16-1, 33-1, 34-1); the matching workbooks without "-1" are empty CIMMYT Fieldbook templates.
# Per the CIMMYT Fieldbook Master sheet formula, GrainYieldTons_FieldWt is adjusted to 12.5% grain moisture (yield_moisture = 12.5, yield_isfresh = FALSE).
# Coordinates, elevation, and planting/harvest dates come from 09CHTHLY-Locations.xls, joined on set number (09CHTHLY10-1.xls lists harvest date 2009-11-18 vs 2009-11-28 in Locations.xls).
# Ear rot incidence (EarRotTotalPer, 4 sites) and severity (EarRotAsp1_5, site 34) are stored in the long table.
# Lattice-adjusted ear_aspect means in the source can dip slightly below 1.0 (min 0.987 on the 1-5 scale) and are kept as published.

## ISSUES
# Un San County (sites 33 and 34, collaborator Song Gyol Ju) is labeled "South Korea" in the source, but its coordinates (39°25' N, 126°8' E) and name match Unsan County, South Pyongan Province, North Korea; country was corrected to "North Korea" keeping source coordinates, and its reported elevation (2240 m, identical to Coatlinchan, Mexico) may be a copy-paste error in Locations.xls.
# 09CHTHLY-Grain Yield.xls reports adjusted means that differ slightly from GrainYieldTons_FieldWt in the site workbooks (e.g. Coatlinchan entry 5 is 8500 kg/ha vs 8124.5 kg/ha).

## NEW VARIABLES
# ears_per_plant_: number of ears per plant (EPPNo; ears/plant).

## MISSING
# on_farm, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.

## NOT PROCESSED
# 09CHTHLY7.xls, 8.xls, 9.xls, 10.xls, 11.xls, 16.xls, 33.xls, 34.xls: empty Fieldbook templates with no observation values.
# 09CHTHLY-Combined.xls, 09CHTHLY-Grain Yield.xls, 09CHTHLY-Dendogram.pdf: across-environment summaries and dendrogram derived from the site results.
# GrainYieldTons_GrainWt (sites 33 and 34): identical to GrainYieldTons_FieldWt.
# GrainMoisturePer: harvest grain moisture (%), already used by CIMMYT to adjust reported yield to 12.5% moisture.
# EarPosition (ratio of ear height to plant height), RankNo, SelectionIndex, StockID, Origin, Collaborator, Management ("Optimal"), MegaEnv.


carob_script <- function(path) {

"
International Late Yellow Hybrid Trial - ILYH0951

Summary results and individual trial results from the International Late Yellow Hybrid - ILYH, (Highland Three Way Crosses Hybrids Late Yellow - CHTHLY) conducted in 2009.
"

	uri <- "hdl:11529/10525"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Late Yellow Hybrid Trial - ILYH0951",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;plant_density;ears_per_plant_;root_lodging;husk;aspect;ear_aspect",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 88,
		carob_effort = 0
	)

	dms_num <- function(x) as.numeric(gsub("o|'", "", trimws(x)))
	fmt_pct <- function(x) ifelse(is.na(x), NA_character_, paste0(x, "%"))
	fmt_15 <- function(x) ifelse(is.na(x), NA_character_, paste0(x, " (1-5)"))

	f1 <- ff[basename(ff) == "09CHTHLY-Locations.xls"]
	r1 <- carobiner::read.excel(f1, col_names=FALSE, col_types="text", na=c("", "- - -", "NA"))
	c2 <- trimws(r1[[2]])
	r1 <- r1[!is.na(c2) & !c2 %in% c("Country", "País", "Pais"), ]

	lat <- dms_num(r1[[5]]) + dms_num(r1[[6]]) / 60
	lon <- dms_num(r1[[8]]) + dms_num(r1[[9]]) / 60
	ns <- toupper(trimws(r1[[7]]))
	we <- toupper(trimws(r1[[10]]))
	lat[ns == "S"] <- -abs(lat[ns == "S"])
	lon[we == "W"] <- -abs(lon[we == "W"])

	loc_raw <- trimws(r1[[3]])
	parts_loc <- strsplit(loc_raw, ",\\s*")
	loc_name <- carobiner::fix_name(vapply(parts_loc, `[`, "", 1), "title")
	adm1 <- vapply(parts_loc, function(z) if (length(z) >= 2) z[2] else NA_character_, "")
	adm1 <- carobiner::fix_name(adm1, "title")
	adm1[adm1 == "Edo. De Mexico"] <- "México"

	cty <- carobiner::fix_name(trimws(r1[[2]]), "title")
	# Source labels Un San County as South Korea, but coords (39°25' N, 126°8' E) and name are Unsan County, North Korea
	i_kp <- loc_name == "Un San County"
	cty[i_kp] <- "North Korea"
	loc_name[i_kp] <- "Unsan County"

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
		geo_from_source = TRUE
	)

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
		com <- get_chr("Comments1")
		is_check <- !is.na(com) & grepl("check", com, ignore.case=TRUE)

		# Keep named local checks (e.g. H-66, H-70) from Name when BreedersPedigree1 is generic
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
			variety_type = ifelse(is_check, "local check", "three-way cross hybrid"),
			grain_color = ifelse(is_check, NA_character_, "yellow"),
			treatment = variety,
			# Fieldbook Master formula adjusts GrainYieldTons_FieldWt to 12.5% moisture
			yield = get_num("GrainYieldTons_FieldWt") * 1000,
			yield_moisture = 12.5,
			yield_isfresh = FALSE,
			yield_part = "grain",
			anthesis_days = get_num("AnthesisDate"),
			silking_days = get_num("DaysToSilk"),
			asi = get_num("ASI"),
			plant_height = get_num("PlantHeightCm"),
			ear_height = get_num("EarHeightCm"),
			plot_area = area,
			plant_density = stand * 10000 / area,
			ears_per_plant_ = get_num("EPPNo"),
			root_lodging = fmt_pct(get_num("RootLodgingPer")),
			husk = fmt_15(get_num("huskcover1_5")),
			aspect = get_num("PlantAspect1_5"),
			ear_aspect = get_num("EarAspect1_5"),
			ear_rot_per = get_num("EarRotTotalPer"),
			ear_rot_15 = get_num("EarRotAsp1_5")
		)
	}

	f2 <- ff[basename(ff) %in% c(
		"09CHTHLY7-1.xls", "09CHTHLY8-1.xls", "09CHTHLY9-1.xls", "09CHTHLY10-1.xls",
		"09CHTHLY11-1.xls", "09CHTHLY16-1.xls", "09CHTHLY33-1.xls", "09CHTHLY34-1.xls"
	)]
	d <- do.call(rbind, lapply(f2, read_trial))
	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$is_survey <- FALSE
	d$record_id <- seq_len(nrow(d))

	i_er_per <- !is.na(d$ear_rot_per)
	i_er_15 <- !is.na(d$ear_rot_15)
	long <- rbind(
		data.frame(
			record_id = d$record_id[i_er_per],
			disease = "ear rot",
			disease_incidence = fmt_pct(d$ear_rot_per[i_er_per]),
			disease_severity = NA_character_
		),
		data.frame(
			record_id = d$record_id[i_er_15],
			disease = "ear rot",
			disease_incidence = NA_character_,
			disease_severity = fmt_15(d$ear_rot_15[i_er_15])
		)
	)
	d[c("set_no", "ear_rot_per", "ear_rot_15")] <- NULL

	carobiner::write_files(path, meta, d, long=long)
}
