# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Set 34 location disagrees between 06EVT16A-Locations.xls ("Iguala, Guerrero", 18.35 N, -99.5167 W, 750 masl) and 06EVT16A34-1.xls ("irapuato Gto.", collaborator A. Tiessen, Managed Low Nitrogen); kept -Locations.xls geography pending verification.
# Set 29 (R&D Pachora) planting date is 2006-06-11 in 06EVT16A-Locations.xls vs 2006-07-11 in 06EVT16A29-1.xls; kept -Locations.xls.
# India sites R&D Wadadhe and R&D (Pachora) print 20°83' N, 75°34' E (invalid 83' minutes); corrected to Wadadhe/Jalgaon (20.83 N, 75.5667 E) and Pachora (20.6673 N, 75.3531 E).
# Bako (Ethiopia, collaborator Dr. Dagne Wegari, 1650 masl) prints 5°51' N, 37°5' E (southern Ethiopia); corrected to Bako National Maize Research Center (9.10 N, 37.15 E).
# Xocoyucan harvest date is 2008-11-28 (serial 39780) in 06EVT16A-Locations.xls but "28-Noviembre-2006" in 06EVT16A20-1.xls; used 2006-11-28.
# Bako (Set 18) has no harvest date.

## MISSING
# on_farm, irrigated, N_fertilizer, P_fertilizer, K_fertilizer are not reported in the dataset.

## NOTES
# Variety means are in the "-1.xls" workbooks; GrainYieldTons_FieldWt (t/ha) is standardized to 12.5% grain moisture in the CIMMYT Fieldbook Master formula (yield_moisture = 12.5, yield_isfresh = FALSE).
# Plot area (PlotSize, m2) and PlantStand_NumPerPlot allow computing plant_density and cob_density (from EPPNo).
# One alpha-lattice adjusted entry mean for aspect (0.9521 at R&D Wadadhe) falls slightly below 1 on the 1-5 scale and is kept as reported.
# EndospermHardness1_5 (1-5) is stored in grain_texture; disease scores are stored in the long table.
# Site 34 Management is "Managed Low Nitrogen", recorded as stress = "nitrogen deficiency".

## NOT PROCESSED
# 06EVT16A9.xls, 16, 18, 19, 20, 29, 34: empty fieldbook templates without plot observations.
# 06EVT16A-Combined.xls, 06EVT16A-Grain Yield.xls, 06EVT16A-Dendogram.pdf: across-site summaries repeating location means.
# GrainYieldTons_GrainWt (Sets 9 and 29 only): redundant with GrainYieldTons_FieldWt used consistently across all 7 sites.
# GrainMoisturePer: harvest grain moisture (%), already used by CIMMYT to adjust reported yield to 12.5% moisture.
# EarPosition: derived ratio (ear_height / plant_height); RankNo: derived from yield; Origin: CIMMYT nursery seed-lot codes.


carob_script <- function(path) {

"
International Intermediate Yellow Variety Trial - IIYV0632

Summary results and individual trial results from the International Intermediate Yellow Variety - IIYV, (Subtropical Intermediate Yellow Normal and QPM Varieties - EVT16A) conducted in 2006.
"

	uri <- "hdl:11529/10566"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Intermediate Yellow Variety Trial - IIYV0632",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;asi;plant_height;ear_height;plant_density;cob_density;root_lodging;stalk_lodging;aspect;ear_aspect;husk;grain_texture",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	dms_piece <- function(z) {
		z <- trimws(gsub("o|'|°", "", as.character(z)))
		z[z %in% c("", "NA")] <- NA_character_
		as.numeric(z)
	}

	f1 <- ff[basename(ff) == "06EVT16A-Locations.xls"]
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

	loc_name <- carobiner::fix_name(trimws(as.character(r1[[3]])), "title")
	loc_name <- gsub("R&d", "R&D", loc_name, fixed=TRUE)

	locs <- data.frame(
		set_no = as.integer(r1[[4]]),
		country = country,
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
	# Source printed 20°83' N (invalid minutes; decimal 20.83° split as d/m) for Wadadhe and Pachora
	i_wad <- locs$set_no == 9L
	locs$latitude[i_wad] <- 20.83
	locs$geo_from_source[i_wad] <- FALSE
	locs$geo_uncertainty[i_wad] <- 15000
	locs$geo_source[i_wad] <- "corrected source typo"

	i_pac <- locs$set_no == 29L
	locs$latitude[i_pac] <- 20.6673
	locs$longitude[i_pac] <- 75.3531
	locs$geo_from_source[i_pac] <- FALSE
	locs$geo_uncertainty[i_pac] <- 5000
	locs$geo_source[i_pac] <- "Google Maps"

	# Bako (Dr. Dagne Wegari, 1650 masl) printed 5°51' N, 37°5' E; Bako National Maize Research Center is 9°06' N, 37°09' E
	i_bak <- locs$set_no == 18L
	locs$latitude[i_bak] <- 9.10
	locs$longitude[i_bak] <- 37.15
	locs$geo_from_source[i_bak] <- FALSE
	locs$geo_uncertainty[i_bak] <- 5000
	locs$geo_source[i_bak] <- "literature"

	# 06EVT16A20-1.xls records HarvestDate as "28-Noviembre-2006"; -Locations.xls has 2-year typo serial 39780 (2008-11-28)
	locs$harvest_date[locs$set_no == 20L] <- "2006-11-28"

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
		set_no <- as.integer(sub("^06EVT16A([0-9]+)-1\\.xls$", "\\1", basename(f), ignore.case=TRUE))
		parea <- get_num("PlotSize")
		pstand <- get_num("PlantStand_NumPerPlot")
		pdens <- 10000 * pstand / parea
		epp <- get_num("EPPNo")
		husk_pct <- fmt(get_num("BadHuskCoverPer"), "%")
		husk_15a <- fmt(get_num("BadHuskCoverper1_5"), " (1-5)")
		husk_15b <- fmt(get_num("BadHuskCover1_5Scl"), " (1-5)")
		husk <- ifelse(!is.na(husk_pct), husk_pct, ifelse(!is.na(husk_15a), husk_15a, husk_15b))
		mgmt <- get_col("Management")

		wide <- data.frame(
			set_no = set_no,
			variety_code = get_col("Entry"),
			variety = get_col("BreedersPedigree1"),
			stress = ifelse(mgmt == "Managed Low Nitrogen", "nitrogen deficiency", NA_character_),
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
			husk = husk,
			grain_texture = fmt(get_num("EndospermHardness1_5"), " (1-5)")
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
		long <- add_dis(long, get_num("EarRotAsp1_5"), "ear rot", FALSE)
		long <- add_dis(long, get_num("GrayLeafSpot1_5"), "gray leaf spot", FALSE)
		long <- add_dis(long, get_num("CommonRust1_5"), "rust", FALSE)
		long <- add_dis(long, get_num("LeafBlightMaydis1_5"), "southern leaf blight", FALSE)
		list(wide=wide, long=long)
	}

	f2 <- ff[basename(ff) %in% c(
		"06EVT16A9-1.xls",
		"06EVT16A16-1.xls",
		"06EVT16A18-1.xls",
		"06EVT16A19-1.xls",
		"06EVT16A20-1.xls",
		"06EVT16A29-1.xls",
		"06EVT16A34-1.xls"
	)]
	parts <- lapply(f2, read_means)
	d <- do.call(rbind, lapply(parts, function(p) p$wide))
	long <- do.call(rbind, lapply(parts, function(p) p$long))

	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$grain_color <- "yellow"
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
