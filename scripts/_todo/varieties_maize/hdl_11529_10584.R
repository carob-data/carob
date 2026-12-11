# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Celaya, Gto. (Set 1, Mexico) has no coordinates or elevation in -Locations.xls; assigned Celaya centroid (20.523 N, -100.816 W, geo_from_source = FALSE).
# Celaya, Gto. (2) (Set 6, Mexico) prints 31°7' N, 30°48' W (Atlantic Ocean; matches Giza, Egypt 31°7' N, 30°48' E, 300 masl from 05CHTSY) and has no grain yield or harvest date; its 2005-03-20 planting date, ~55 d flowering, and A. flavus/tar spot/weevil traits resemble CIMMYT's Agua Fria screening nursery, but location is kept as Celaya, Gto. with Celaya coordinates and elevation set to NA.
# Nueva Concepcion-Escuintla (Set 7, Guatemala) is absent from -Locations.xls (no coordinates, elevation, or dates); assigned Nueva Concepcion centroid (14.200 N, -91.300 W, geo_from_source = FALSE).

## NEW VARIABLES
# ears_per_plant_: ears per plant (ratio; plot area is absent so cob_density cannot be computed).
# disease values "root rot" (Rotten Root 1-5, Set 15) and "virus" (Virus %, Set 7): not yet in terminag values_disease.csv.

## MISSING
# on_farm, irrigated, N_fertilizer, P_fertilizer, K_fertilizer are not reported in the dataset.

## NOTES
# Variety means (including the 3 local checks per site) are in the 6 standard Results workbooks plus secondary-trait screening data in 05TTWSCWL6.xls (Set 6, without grain yield); grain yield (kg/ha) is standardized to 15% moisture per CIMMYT 2005 IMTP protocol (yield_moisture = 15, yield_isfresh = FALSE).
# Hybrid codes (CMT/CMS/CMTQ/CMSQ) for entries 1-27 come from the standard Results sheets and pedigrees from 05TTWSCWL6.xls, harmonized across all 7 sets by entry number; Set 6 checks (entries 28-30) keep their named resistant/susceptible check pedigrees while standard sets use Local Check-1 to Local Check-3.
# " (2)" is stripped from Celaya, Gto. (2) (Set 6) in location while trial_id preserves set_no.
# Endo. Hard (1-5, Set 8) and Text (1-5, Set 6) are stored in grain_texture; Ear Asp. is on a 1-9 scale in Set 13 and 1-5 in other sets.
# Disease and pest scores are stored in the long table (Fluorescence in Set 6 is stenocarpella ear rot per matching 2005 CIMMYT screening coding; FAW in Set 15 is Spodoptera frugiperda per sheet comment).
# Site-level soil texture, drought stress, and management flags come from the Agroecological Information block at the bottom of each standard Results sheet.

## NOT PROCESSED
# 05TTWSCWL-Combined.xls: across-site summary repeating location means.
# Moist (%): harvest grain moisture (%), already used to adjust grain yield to 15% moisture.
# Over Best Check (%): derived from yield; E/P Hght ratio (Set 6): derived from ear_height / plant_height.
# Plant Harv (no.), Plnts Germ. (no.), # Plts hvst (Set 6): per-plot plant counts without plot area.
# Origin codes (Set 6): CIMMYT nursery seed-lot identifiers.
# Agroecological soil pH and organic matter ranges (categorical brackets) and Crop Season (Major/Minor).


carob_script <- function(path) {

"
International Late White Hybrid Trial - ILWH0507

Summary results and individual trial results from the International Late White Hybrid - ILWH, (Advanced Tropical Three-Way and Single Crosses White Normal and QPM Late - TTWSCWL) conducted in 2005.
"

	uri <- "hdl:11529/10584"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Late White Hybrid Trial - ILWH0507",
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
		if (grepl("%", unit_str)) out[ok] <- paste0(vals[ok], "%")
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
	f1 <- ff[basename(ff) == "05TTWSCWL-Locations.xls"]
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
	loc_name <- gsub("Gto\\.", "Gto.", loc_name)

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
	# Celaya, Gto. (Set 1 has blank coords; Set 6 prints Atlantic Ocean 31°7'N 30°48'W and 300 masl copied from Giza)
	i_cel <- locs$set_no %in% c(1L, 6L)
	locs$latitude[i_cel] <- 20.523
	locs$longitude[i_cel] <- -100.816
	locs$elevation[locs$set_no == 6L] <- NA_real_
	locs$geo_from_source[i_cel] <- FALSE
	locs$geo_uncertainty[i_cel] <- 10000
	locs$geo_source[i_cel] <- "estimate"

	# Set 7 (Nueva Concepcion-Escuintla, Guatemala) is absent from -Locations.xls
	locs <- rbind(locs, data.frame(
		set_no = 7L,
		country = "Guatemala",
		location = "Nueva Concepcion-Escuintla",
		latitude = 14.200,
		longitude = -91.300,
		elevation = NA_real_,
		planting_date = NA_character_,
		harvest_date = NA_character_,
		geo_from_source = FALSE,
		geo_uncertainty = 10000,
		geo_source = "estimate"
	))

	# Build hybrid code and pedigree lookup across standard sheets (entries 1-27) and 05TTWSCWL6.xls
	r_ref <- carobiner::read.excel(ff[basename(ff) == "05TTWSCWL1.xls"], sheet="Results", col_names=FALSE, col_types="text", na=c("", "NA"))
	code_map <- data.frame(
		entry_no = c(as.integer(r_ref[[1]][9:35]), 28L, 29L, 30L),
		hybrid_name = c(clean_str(r_ref[[2]][9:35]), "Local Check-1", "Local Check-2", "Local Check-3")
	)
	r_s6 <- carobiner::read.excel(ff[basename(ff) == "05TTWSCWL6.xls"], sheet="Results", col_names=FALSE, col_types="text", na=c("", "NA"))
	c1_s6 <- ifelse(is.na(r_s6[[1]]), "", trimws(as.character(r_s6[[1]])))
	i_m6 <- which(c1_s6 == "Mean")[1]
	rows_s6 <- seq.int(2L, i_m6 - 1L)
	rows_s6 <- rows_s6[nzchar(c1_s6[rows_s6])]
	ped_map <- data.frame(
		entry_no = as.integer(r_s6[[1]][rows_s6]),
		pedigree = clean_str(r_s6[[2]][rows_s6])
	)

	dis_specs <- rbind(
		c("fusa", "fusarium", "disease"),
		c("smut", "smut", "disease"),
		c("southern rust", "rust", "disease"),
		c("ear rot", "ear rot", "disease"),
		c("fluores", "stenocarpella ear rot", "disease"),
		c("bipolaris", "southern leaf blight", "disease"),
		c("rotten root", "root rot", "disease"),
		c("stunt", "corn stunt", "disease"),
		c("leaf diseases", "leaf diseases", "disease"),
		c("virus", "virus", "disease"),
		c("tar spot", "tar spot", "disease"),
		c("a\\. flav", "aspergillus flavus", "disease"),
		c("faw", "Spodoptera frugiperda", "pest"),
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
		set_no <- as.integer(sub("^05TTWSCWL([0-9]+)\\.xls$", "\\1", basename(f), ignore.case=TRUE))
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

		entry_no <- as.integer(sub[[1]])
		wide <- data.frame(
			set_no = set_no,
			entry_no = entry_no,
			variety_code = as.character(entry_no),
			variety = code_map$hybrid_name[match(entry_no, code_map$entry_no)],
			variety_pedigree = ifelse(entry_no <= 27L, ped_map$pedigree[match(entry_no, ped_map$entry_no)], NA_character_),
			variety_type = ifelse(entry_no <= 27L, "hybrid", NA_character_),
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
			husk = pull_fmt(find_col("Husk Cover")),
			grain_texture = pull_fmt(find_col("Endo\\. Hard")),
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

	read_set6 <- function(f) {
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
		var_nm <- ifelse(entry_no <= 27L, code_map$hybrid_name[match(entry_no, code_map$entry_no)], ped)
		wide <- data.frame(
			set_no = 6L,
			entry_no = entry_no,
			variety_code = as.character(entry_no),
			variety = var_nm,
			variety_pedigree = ped,
			variety_type = "hybrid",
			yield = rep(NA_real_, n),
			anthesis_days = pull(find_col("Days Flwr\\.\\s*Male")),
			silking_days = pull(find_col("Days Flwr\\.\\s*Fem")),
			asi = pull(find_col("^ASI$")),
			plant_height = pull(find_col("Plt\\. Hght")),
			ear_height = pull(find_col("Ear Hght")),
			root_lodging = pull_fmt(find_col("Rt Ldg")),
			stalk_lodging = pull_fmt(find_col("Stlk Ldg")),
			aspect = pull(find_col("Plt\\. Asp")),
			ear_aspect = pull(find_col("Ear Asp")),
			husk = pull_fmt(find_col("Bad Husk")),
			grain_texture = pull_fmt(find_col("^Text")),
			ears_per_plant_ = pull(find_col("Ears/")),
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
			is_pct <- grepl("%", hdr[i])
			txt <- fmt_unit(v[ok], hdr[i])
			piece <- data.frame(
				set_no = 6L,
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
		"05TTWSCWL1.xls", "05TTWSCWL7.xls", "05TTWSCWL8.xls",
		"05TTWSCWL13.xls", "05TTWSCWL15.xls", "05TTWSCWL16.xls"
	)]
	parts <- c(lapply(std_files, read_std), list(read_set6(ff[basename(ff) == "05TTWSCWL6.xls"])))
	d <- do.call(rbind, lapply(parts, function(x) x$wide))
	long <- do.call(rbind, lapply(parts, function(x) x$long))

	d <- merge(d, locs, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$grain_color <- "white"
	d$treatment <- d$variety
	d$yield_part <- "grain"
	# CIMMYT 2005 IMTP grain yield is standardized to 15% moisture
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
