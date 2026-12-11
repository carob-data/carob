# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Agua Fria (Set 14, 05CHTSY14.xls) has agronomic and disease/pest scores but no grain yield ("Without Grain Yield" in -Locations.xls).
# Godhra (Set 27, India) prints 22°45' N, 77°40' E (Madhya Pradesh, ~415 km east of Godhra — digit typo for 73° E); corrected to Main Maize Research Station, Godhra, Gujarat (22.77 N, 73.62 E, geo_from_source = FALSE).
# Mixquiahuala (Set 17) has no planting or harvest dates; El Batan (Set 18) has no harvest date.

## NEW VARIABLES
# ears_per_plant_: ears per plant (ratio; plot area is absent so cob_density cannot be computed).

## MISSING
# on_farm, irrigated, N_fertilizer, P_fertilizer, K_fertilizer are not reported in the dataset.

## NOTES
# Variety means (including the 2 local checks per site) are in the 7 standard Results workbooks plus secondary-trait screening data in 05CHTSY14.xls (Set 14, without grain yield); grain yield (kg/ha) is standardized to 15% moisture per CIMMYT 2005 IMTP protocol (confirmed by "Moisture 15% (Humedad 15%)" comment in 05CHTSY17.xls; yield_moisture = 15, yield_isfresh = FALSE).
# Entries 1-14 are named by their hybrid pedigrees across all 8 sets; entries 15-16 are Local Check-1 and Local Check-2 in standard sets and CML 492 x CML 491 (Af Resistant Check) from two seed lots in Set 14.
# Giza (Set 20) records both Husk Cover (1-5) and Husk Cover (%), combined in husk as "<score> (1-5); <pct>%".
# Disease and pest scores are stored in the long table (Fusarium moniliforme mapped to "fusarium"; Pyrausta nubilalis mapped to "stem borer"; mEarRotStenoc1_5 in Set 14 mapped to "stenocarpella ear rot").
# Site-level soil texture (Si-L mapped to silty loam), drought stress, and management flags come from the Agroecological Information block at the bottom of each standard Results sheet.

## NOT PROCESSED
# 05CHTSY-Combined.xls (and duplicate 05CHTSY-Combined sheet in 05CHTSY-Locations.xls): across-site summary repeating location means.
# Moist (%): harvest grain moisture (%), already used to adjust grain yield to 15% moisture.
# Over Best Check (%): derived from yield; mEarPosition (Set 14): derived from ear_height / plant_height.
# Plant Harv (no.), Plnts Germ. (no.), mPlantStand_NumPerPlot (Set 14): per-plot plant counts without plot area.
# Origen codes (Set 14): CIMMYT nursery seed-lot identifiers.
# Agroecological soil pH and organic matter ranges (categorical brackets) and Crop Season (Major/Minor).


carob_script <- function(path) {

"
International Intermediate Yellow Hybrid Trial - IIYH0512

Summary results and individual trial results from the International Intermediate Yellow Hybrid - IIYH, (Subtropical Intermediate Yellow Normal and QPM Hybrid Trial - CHTSY) conducted in 2005.
"

	uri <- "hdl:11529/10594"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Intermediate Yellow Hybrid Trial - IIYH0512",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;aspect;ear_aspect;husk;grain_texture;ears_per_plant_",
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
		if (grepl("%|Per$", unit_str)) out[ok] <- paste0(vals[ok], "%")
		else if (grepl("1-5|1_5", unit_str)) out[ok] <- paste0(vals[ok], " (1-5)")
		else if (grepl("1-9", unit_str)) out[ok] <- paste0(vals[ok], " (1-9)")
		else out[ok] <- as.character(vals[ok])
		out
	}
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
					if (val %in% c("-", "- - -")) return(NA_character_)
					return(val)
				}
			}
		}
		NA_character_
	}
	map_texture <- function(x) {
		if (is.na(x)) return(NA_character_)
		m <- c(
			"clay loam" = "clay loam",
			"limo arcilloso" = "clay loam",
			"sandy loam" = "sandy loam",
			"limo arenoso" = "sandy loam",
			"si-l" = "silty loam",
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
	f1 <- ff[basename(ff) == "05CHTSY-Locations.xls"]
	r1 <- carobiner::read.excel(f1, sheet="05CHTSY-Location", col_names=FALSE, col_types="text", na=c("", "NA", "- - -"))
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
	loc_name <- carobiner::fix_name(trimws(as.character(r1[[3]])), "title")
	loc_name[loc_name == "Kolhapur (maharashira)"] <- "Kolhapur (Maharashtra)"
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
	# Godhra (Set 27, Gujarat): source prints 77°40' E (Madhya Pradesh); Main Maize Research Station, Godhra is 22.77 N, 73.62 E
	i_god <- locs$set_no == 27L
	locs$latitude[i_god] <- 22.77
	locs$longitude[i_god] <- 73.62
	locs$geo_from_source[i_god] <- FALSE
	locs$geo_uncertainty[i_god] <- 5000
	locs$geo_source[i_god] <- "corrected source typo"

	# Build entry lookup (entries 1-14 are pedigrees; 15-16 are Local Check-1 / Local Check-2 in standard sets)
	r_ref <- carobiner::read.excel(ff[basename(ff) == "05CHTSY11.xls"], sheet="Results", col_names=FALSE, col_types="text", na=c("", "NA"))
	ped_map <- data.frame(
		entry_no = c(as.integer(r_ref[[1]][9:22]), 15L, 16L),
		variety = c(clean_str(r_ref[[2]][9:22]), "Local Check-1", "Local Check-2")
	)

	dis_specs <- rbind(
		c("head smut", "head smut", "disease"),
		c("smut", "smut", "disease"),
		c("fusa", "fusarium", "disease"),
		c("earrotstenoc", "stenocarpella ear rot", "disease"),
		c("ear rot|earrotasp", "ear rot", "disease"),
		c("bipolaris", "southern leaf blight", "disease"),
		c("rhizoc", "rhizoctonia", "disease"),
		c("turcicum", "maize leaf blight", "disease"),
		c("tarspot", "tar spot", "disease"),
		c("aspergillus", "aspergillus flavus", "disease"),
		c("pyrausta|stem borer|\\bborer\\b", "stem borer", "pest"),
		c("weevil", "maize weevil", "pest")
	)

	empty_long <- function() {
		data.frame(
			set_no = integer(),
			entry_no = integer(),
			disease = character(),
			disease_incidence = character(),
			disease_severity = character(),
			pest_species = character(),
			pest_severity = character()
		)
	}

	read_std <- function(f) {
		r <- carobiner::read.excel(f, sheet="Results", col_names=FALSE, col_types="text", na=c("", ".", "-", "- - -"))
		set_no <- as.integer(sub("^05CHTSY([0-9]+)\\.xls$", "\\1", basename(f), ignore.case=TRUE))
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

		# Set 20 (Giza) reports Husk Cover in both (1-5) and (%) columns
		ihusk <- grep("Husk Cover", nm, ignore.case=TRUE)
		if (length(ihusk) == 0L) {
			husk_val <- rep(NA_character_, n)
		} else if (length(ihusk) == 1L) {
			husk_val <- pull_fmt(ihusk[1])
		} else {
			a <- pull_fmt(ihusk[1])
			b <- pull_fmt(ihusk[2])
			husk_val <- ifelse(!is.na(a) & !is.na(b), paste(a, b, sep="; "), ifelse(!is.na(a), a, b))
		}

		i_agro <- which(grepl("Agroecological", ifelse(is.na(r[[1]]), "", r[[1]]), ignore.case=TRUE))[1]
		dr <- map_drought(get_agro(r, i_agro, "Drought"))

		entry_no <- as.integer(sub[[1]])
		vnm <- ped_map$variety[match(entry_no, ped_map$entry_no)]
		wide <- data.frame(
			set_no = set_no,
			entry_no = entry_no,
			variety_code = as.character(entry_no),
			variety = vnm,
			variety_pedigree = ifelse(entry_no <= 14L, vnm, NA_character_),
			variety_type = ifelse(entry_no <= 14L, "hybrid", NA_character_),
			yield = pull(find_col("Grain Yield")),
			anthesis_days = pull(find_col("Days Pollen")),
			silking_days = pull(find_col("Days Silk")),
			asi = rep(NA_real_, n),
			plant_height = pull(find_col("Plnt ht")),
			ear_height = pull(find_col("Ear ht")),
			root_lodging = pull_fmt(find_col("Root Lodg")),
			stalk_lodging = pull_fmt(find_col("Stem Lodg|Stalk Lodg")),
			aspect = pull(find_col("Plant Asp")),
			ear_aspect = pull(find_col("Ear Asp")),
			husk = husk_val,
			grain_texture = rep(NA_character_, n),
			ears_per_plant_ = pull(find_col("Ears/")),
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
				disease = if (dis_specs[k, 3] == "disease") dis_specs[k, 2] else NA_character_,
				disease_incidence = if (dis_specs[k, 3] == "disease" && is_pct) txt else NA_character_,
				disease_severity = if (dis_specs[k, 3] == "disease" && !is_pct) txt else NA_character_,
				pest_species = if (dis_specs[k, 3] == "pest") dis_specs[k, 2] else NA_character_,
				pest_severity = if (dis_specs[k, 3] == "pest") txt else NA_character_
			)
			long <- rbind(long, piece)
		}
		list(wide=wide, long=long)
	}

	read_set14 <- function(f) {
		r <- carobiner::read.excel(f, sheet="Results", col_names=FALSE, col_types="text", na=c("", ".", "-", "- - -"))
		hdr <- ifelse(is.na(r[1, ]), "", trimws(as.character(unlist(r[1, ]))))
		c1 <- ifelse(is.na(r[[1]]), "", trimws(as.character(r[[1]])))
		i_mean <- which(c1 == "Mean")[1]
		rows <- seq.int(2L, i_mean - 1L)
		rows <- rows[nzchar(c1[rows])]
		sub <- r[rows, , drop=FALSE]
		n <- nrow(sub)
		find_col <- function(pat) {
			i <- grep(pat, hdr, ignore.case=TRUE)
			if (!length(i)) return(NA_integer_)
			i[1]
		}
		pull <- function(i) as.numeric(sub[[i]])
		pull_fmt <- function(i) fmt_unit(as.numeric(sub[[i]]), hdr[i])

		entry_no <- as.integer(sub[[1]])
		ped <- clean_str(sub[[2]])
		wide <- data.frame(
			set_no = 14L,
			entry_no = entry_no,
			variety_code = as.character(entry_no),
			variety = ped,
			variety_pedigree = ped,
			variety_type = "hybrid",
			yield = rep(NA_real_, n),
			anthesis_days = pull(find_col("mAnthesisDate")),
			silking_days = pull(find_col("mDaysToSilk")),
			asi = pull(find_col("mASI")),
			plant_height = pull(find_col("mPlantHeightCm")),
			ear_height = pull(find_col("mEarHeightCm")),
			root_lodging = pull_fmt(find_col("mRootLodgingPer")),
			stalk_lodging = pull_fmt(find_col("mStemLodgingPer")),
			aspect = pull(find_col("mPlantAspect1_5")),
			ear_aspect = pull(find_col("mEarAspect1_5")),
			husk = pull_fmt(find_col("mBadHuskCoverPer")),
			grain_texture = pull_fmt(find_col("mGrainTexture1_5")),
			ears_per_plant_ = pull(find_col("mEPPNo")),
			soil_texture = NA_character_,
			drought_stress = NA_character_,
			drought = NA,
			insecticide_used = NA,
			herbicide_used = NA,
			OM_used = NA,
			lime_used = NA
		)
		long <- empty_long()
		used <- integer()
		for (k in seq_len(nrow(dis_specs))) {
			hits <- setdiff(grep(dis_specs[k, 1], hdr, ignore.case=TRUE), used)
			if (!length(hits)) next
			i <- hits[1]
			used <- c(used, i)
			v <- pull(i)
			ok <- !is.na(v)
			if (!any(ok)) next
			is_pct <- grepl("%|Per$", hdr[i])
			txt <- fmt_unit(v[ok], hdr[i])
			piece <- data.frame(
				set_no = 14L,
				entry_no = entry_no[ok],
				disease = if (dis_specs[k, 3] == "disease") dis_specs[k, 2] else NA_character_,
				disease_incidence = if (dis_specs[k, 3] == "disease" && is_pct) txt else NA_character_,
				disease_severity = if (dis_specs[k, 3] == "disease" && !is_pct) txt else NA_character_,
				pest_species = if (dis_specs[k, 3] == "pest") dis_specs[k, 2] else NA_character_,
				pest_severity = if (dis_specs[k, 3] == "pest") txt else NA_character_
			)
			long <- rbind(long, piece)
		}
		list(wide=wide, long=long)
	}

	std_files <- ff[basename(ff) %in% c(
		"05CHTSY11.xls", "05CHTSY17.xls", "05CHTSY18.xls",
		"05CHTSY20.xls", "05CHTSY23.xls", "05CHTSY26.xls", "05CHTSY27.xls"
	)]
	parts <- c(lapply(std_files, read_std), list(read_set14(ff[basename(ff) == "05CHTSY14.xls"])))
	d <- do.call(rbind, lapply(parts, function(x) x$wide))
	long <- do.call(rbind, lapply(parts, function(x) x$long))

	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$grain_color <- "yellow"
	d$treatment <- d$variety
	d$yield_part <- "grain"
	# CIMMYT 2005 IMTP grain yield is standardized to 15% moisture (confirmed by Set 17 comment)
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
