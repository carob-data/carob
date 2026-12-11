# R script for "carob"
# license: GPL (>=3)

## MISSING
# on_farm, irrigated, N_fertilizer, P_fertilizer, K_fertilizer are not reported in the dataset.

## NOTES
# Variety means are in the "-1.xls" workbooks; GrainYieldTons_FieldWt (t/ha) is standardized to 12.5% grain moisture in the CIMMYT Fieldbook Master formula (yield_moisture = 12.5, yield_isfresh = FALSE).
# Plot area (PlotSize, m2) and PlantStand_NumPerPlot allow computing plant_density and cob_density (from EPPNo).
# Coordinates, elevation, and planting/harvest dates come from 06CHTHIWY-Locations.xls.
# Disease scores (Fusarium1_5, EarRotTotalPer) are stored in the long table.

## NOT PROCESSED
# 06CHTHIWY8.xls, 06CHTHIWY20.xls, 06CHTHIWY21.xls: empty fieldbook templates without plot observations.
# 06CHTHIWY-Combined.xls and 06CHTHIWY-Grain Yield.xls: across-site summaries repeating location means.
# GrainMoisturePer: harvest grain moisture (%), already used by CIMMYT to adjust reported yield to 12.5% moisture.
# EarPosition: derived ratio (ear_height / plant_height); RankNo: derived from yield; Origin: CIMMYT nursery seed-lot codes; MegaEnv ("Drought" on Set 8 while Management = "Optimal"): mega-environment classification.


carob_script <- function(path) {

"
International Intermediate Both Hybrid Trial - IIBH0652

Summary results and individual trial results from the International Intermediate Both Hybrid - IIBH, (Highland by Subtropical Intersynthetic Non-conventional Hybrids - CHTHIWY) conducted in 2006.
"

	uri <- "hdl:11529/10569"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Intermediate Both Hybrid Trial - IIBH0652",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;asi;plant_height;ear_height;plant_density;cob_density;root_lodging;stalk_lodging;aspect;ear_aspect;husk",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	dms_piece <- function(z) {
		z <- trimws(gsub("o|'|°|º", "", as.character(z)))
		z[z %in% c("", "NA")] <- NA_character_
		as.numeric(z)
	}

	f1 <- ff[basename(ff) == "06CHTHIWY-Locations.xls"]
	r1 <- carobiner::read.excel(f1, col_names=FALSE, col_types="text", na=c("", "NA"))
	c2 <- trimws(as.character(r1[[2]]))
	keep <- !is.na(c2) & nzchar(c2) & !c2 %in% c("Country", "País", "Pais")
	r1 <- r1[keep, ]
	lat <- dms_piece(r1[[5]]) + dms_piece(r1[[6]]) / 60
	lon <- dms_piece(r1[[8]]) + dms_piece(r1[[9]]) / 60
	ns <- toupper(trimws(as.character(r1[[7]])))
	we <- toupper(trimws(as.character(r1[[10]])))
	lat[ns == "S"] <- -abs(lat[ns == "S"])
	lon[we == "W"] <- -abs(lon[we == "W"])
	country <- carobiner::fix_name(trimws(as.character(r1[[2]])), "title")
	country[country == "México"] <- "Mexico"

	locs <- data.frame(
		set_no = as.integer(r1[[4]]),
		country = country,
		location = gsub("México", "Mexico", trimws(as.character(r1[[3]])), fixed=TRUE),
		latitude = lat,
		longitude = lon,
		elevation = as.numeric(r1[[11]]),
		planting_date = as.character(as.Date(as.numeric(r1[[12]]), origin="1899-12-30")),
		harvest_date = as.character(as.Date(as.numeric(r1[[13]]), origin="1899-12-30")),
		geo_from_source = TRUE
	)

	read_means <- function(f) {
		r <- carobiner::read.excel(f, col_names=FALSE, col_types="text", na=c("", "NA"))
		hdr <- trimws(as.character(unlist(r[1, ])))
		ent <- trimws(as.character(r[[2]]))
		mean_r <- which(ent == "Mean")[1]
		rows <- seq.int(23L, mean_r - 1L)
		rows <- rows[!is.na(ent[rows]) & nzchar(ent[rows])]
		sub <- r[rows, , drop=FALSE]
		n <- nrow(sub)
		get_col <- function(nm) {
			i <- which(hdr == nm)
			if (!length(i)) return(rep(NA_character_, n))
			trimws(as.character(sub[[i[1]]]))
		}
		get_num <- function(nm) as.numeric(get_col(nm))
		fmt <- function(x, suffix) {
			out <- rep(NA_character_, length(x))
			ok <- !is.na(x)
			out[ok] <- paste0(x[ok], suffix)
			out
		}
		set_no <- as.integer(sub("^06CHTHIWY([0-9]+)-1\\.xls$", "\\1", basename(f), ignore.case=TRUE))
		vcode <- get_col("Entry")
		ped <- get_col("BreedersPedigree1")
		is_chk <- vcode == "8"
		parea <- get_num("PlotSize")
		pdens <- 10000 * get_num("PlantStand_NumPerPlot") / parea
		epp <- get_num("EPPNo")

		wide <- data.frame(
			set_no = set_no,
			variety_code = vcode,
			variety = ped,
			variety_pedigree = ifelse(is_chk, NA_character_, ped),
			variety_type = ifelse(is_chk, NA_character_, "hybrid"),
			plot_area = parea,
			plant_density = pdens,
			cob_density = pdens * epp,
			yield = get_num("GrainYieldTons_FieldWt") * 1000,
			anthesis_days = get_num("AnthesisDate"),
			asi = get_num("ASI"),
			plant_height = get_num("PlantHeightCm"),
			ear_height = get_num("EarHeightCm"),
			root_lodging = fmt(get_num("RootLodgingPer"), "%"),
			stalk_lodging = fmt(get_num("StemLodgingPer"), "%"),
			aspect = get_num("PlantAspect1_5"),
			ear_aspect = get_num("EarAspect1_5"),
			husk = fmt(get_num("BadHuskCoverPer"), "%")
		)

		add_dis <- function(long, vals, dis, is_pct) {
			ok <- !is.na(vals)
			if (!any(ok)) return(long)
			piece <- data.frame(
				set_no = wide$set_no[ok],
				variety_code = wide$variety_code[ok],
				disease = dis,
				disease_incidence = if (is_pct) paste0(vals[ok], "%") else NA_character_,
				disease_severity = if (!is_pct) paste0(vals[ok], " (1-5)") else NA_character_
			)
			rbind(long, piece)
		}
		long <- data.frame(
			set_no = integer(),
			variety_code = character(),
			disease = character(),
			disease_incidence = character(),
			disease_severity = character()
		)
		long <- add_dis(long, get_num("EarRotTotalPer"), "ear rot", TRUE)
		long <- add_dis(long, get_num("Fusarium1_5"), "fusarium", FALSE)
		list(wide=wide, long=long)
	}

	f2 <- ff[basename(ff) %in% c(
		"06CHTHIWY8-1.xls",
		"06CHTHIWY20-1.xls",
		"06CHTHIWY21-1.xls"
	)]
	parts <- lapply(f2, read_means)
	d <- do.call(rbind, lapply(parts, function(p) p$wide))
	long <- do.call(rbind, lapply(parts, function(p) p$long))

	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$treatment <- d$variety
	d$yield_part <- "grain"
	# CIMMYT 2006 Fieldbook Master formula standardizes GrainYieldTons_FieldWt to 12.5% moisture
	d$yield_moisture <- 12.5
	d$yield_isfresh <- FALSE
	d$trial_id <- paste(d$set_no, d$location, sep="_")
	d$is_survey <- FALSE
	d$record_id <- as.integer(seq_len(nrow(d)))

	long <- merge(long, d[, c("set_no", "variety_code", "record_id")], by=c("set_no", "variety_code"))
	long$set_no <- NULL
	long$variety_code <- NULL
	d$set_no <- NULL

	carobiner::write_files(path, meta, d, long=long)
}
