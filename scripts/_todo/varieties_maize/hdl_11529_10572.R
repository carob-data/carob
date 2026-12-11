# R script for "carob"
# license: GPL (>=3)

## ISSUES
# El Aguila, Pejibaye (Set 5, Costa Rica, 730 masl) prints 9°49' N, 84°42' W (Gulf of Nicoya / ocean); corrected to El Aguila, Pejibaye, Perez Zeledon (9.1231 N, -83.5266 W).
# El Parque, Los Chiles (Set 8, Costa Rica, 380 masl) has blank minutes (9° N, 84° W); assigned Los Chiles, Perez Zeledon (9.36 N, -83.68 W).
# Kabacan, Cotabato (Sets 9 and 10, Philippines) prints 7°6' N, 114°50' E (South China Sea — 1-digit typo for 124°50' E); corrected to 124.8333 E.
# Agua Fria Set 6 (05CHTTW6-1.xls) has agronomic and disease/pest scores but no grain yield ("Without Grain Yield" in -Locations.xls).
# Veracruz, Pejibaye (Set 7) and El Parque, Los Chiles (Set 8) have no planting or harvest dates; Samaru (Set 20) has no harvest date.
# Las Guacamayas (Set 27, Venezuela) dates span 281 days (2005-07-04 to 2006-04-11), unusually long for lowland maize; kept as written.

## NEW VARIABLES
# ears_per_plant_: ears per plant (ratio; plot area is absent so cob_density cannot be computed).
# disease value "downy mildew": DMP (Peronosclerospora spp., Set 32) not yet in terminag values_disease.csv.

## MISSING
# irrigated, N_fertilizer, P_fertilizer, K_fertilizer are not reported in the dataset (on_farm is NA except Set 5 where the cooperator is explicitly listed as a farmer).

## NOTES
# Variety means (including the 3 local checks per site) are in the "-1.xls" workbooks; grain yield (kg/ha) is standardized to 15% grain moisture per CIMMYT IMTP protocol (confirmed by "Moisture 15%" comment in 05CHTTW20-1.xls and Fieldbook check; yield_moisture = 15, yield_isfresh = FALSE).
# Hybrid pedigrees for entries 1-33 come from the Master sheet of 05CHTTW5.xls.
# Kabacan, Cotabato (2) (Set 10) is the second season at Kabacan, Cotabato; " (2)" is stripped from location while trial_id preserves set_no.
# Endo. Hard (1-5) and Text (1-5) are stored in grain_texture; disease and pest scores are stored in the long table (Fluorescence in Set 6 is Stenocarpella ear rot per matching 2005 CHTTY8 coding).
# Site-level soil texture, drought stress, and management flags come from the Agroecological Information block at the bottom of each standard Results sheet (Forma-A confirms Spanish "Limo Arcilloso" = clay loam).

## NOT PROCESSED
# 05CHTTW-Combined.xls: across-site summary repeating location means.
# Non-"-1" fieldbook workbooks (05CHTTW5.xls..38.xls): blank templates (Form-A/Forma-A also blank), except 05CHTTW27.xls and 05CHTTW38.xls which contain plot-level Fieldbook (2) sheets lacking plot area whose lattice-adjusted entry means are already in 05CHTTW27-1.xls and 05CHTTW38-1.xls.
# Moist (%): harvest grain moisture (%), already used to adjust grain yield to 15% moisture.
# Over Best Check (%): derived from yield; E/P Hght ratio: derived from ear_height / plant_height.
# Plant Harv (no.), Plnts Germ. (no.), # Plts hvst: per-plot plant counts without plot area.
# Health Plant and Health Mz (1-5, Set 19): general health ratings without trait definition.
# Agroecological soil pH and organic matter ranges (categorical brackets) and Crop Season (Major/Minor).


carob_script <- function(path) {

"
International Late White Hybrid Trial - ILWH0505

Summary results and individual trial results from the International Late White Hybrid - ILWH, (Elite Tropical Late White Normal and QPM Hybrid Trial - CHTTW) conducted in 2005.
"

	uri <- "hdl:11529/10572"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Late White Hybrid Trial - ILWH0505",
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
			"arcilloso" = "clay",
			"sandy" = "sand",
			"arenoso" = "sand"
		)
		unname(m[tolower(trimws(x))])
	}
	map_drought <- function(x) {
		if (is.na(x)) return(list(stress=NA_character_, flag=NA))
		k <- tolower(trimws(x))
		if (k %in% c("not present or negligible", "no presente o insignificante")) return(list(stress="none", flag=FALSE))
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
	f1 <- ff[basename(ff) == "05CHTTW-Locations.xls"]
	r1 <- carobiner::read.excel(f1, col_names=FALSE, col_types="text", na=c("", "NA", "- - -"))
	c2 <- trimws(as.character(r1[[2]]))
	hdr <- which(c2 == "Country")[1]
	r1 <- r1[seq.int(hdr + 1L, nrow(r1)), ]
	r1 <- r1[!is.na(r1[[4]]) & !r1[[4]] %in% c("Set No."), ]
	lat_d <- dms_piece(r1[[5]])
	lat_m <- dms_piece(r1[[6]])
	lon_d <- dms_piece(r1[[8]])
	lon_m <- dms_piece(r1[[9]])
	lat <- lat_d + lat_m / 60
	lon <- lon_d + lon_m / 60
	ns <- toupper(trimws(as.character(r1[[7]])))
	we <- toupper(trimws(as.character(r1[[10]])))
	lat[!is.na(ns) & ns == "S"] <- -abs(lat[!is.na(ns) & ns == "S"])
	lon[!is.na(we) & we == "W"] <- -abs(lon[!is.na(we) & we == "W"])
	country <- carobiner::fix_name(trimws(as.character(r1[[2]])), "title")
	country[country == "Philipines"] <- "Philippines"
	country[country == "México"] <- "Mexico"
	loc_name <- sub("\\s*\\(2\\)$", "", trimws(as.character(r1[[3]])))
	loc_name <- carobiner::fix_name(loc_name, "title")
	loc_name <- gsub("(portuguesa)", "(Portuguesa)", loc_name, fixed=TRUE)

	sites <- data.frame(
		set_no = as.integer(r1[[4]]),
		country = country,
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
	# El Aguila, Pejibaye (Costa Rica, 730 masl): 9°49' N, 84°42' W falls in Gulf of Nicoya; Pejibaye (Perez Zeledon) is 9.1231 N, -83.5266 W
	i_agu <- sites$set_no == 5L
	sites$latitude[i_agu] <- 9.1231
	sites$longitude[i_agu] <- -83.5266
	sites$geo_from_source[i_agu] <- FALSE
	sites$geo_uncertainty[i_agu] <- 5000
	sites$geo_source[i_agu] <- "Mapcarta"

	# El Parque, Los Chiles (Costa Rica, 380 masl): minutes blank in source; Los Chiles, Perez Zeledon
	i_chi <- sites$set_no == 8L
	sites$latitude[i_chi] <- 9.36
	sites$longitude[i_chi] <- -83.68
	sites$geo_from_source[i_chi] <- FALSE
	sites$geo_uncertainty[i_chi] <- 10000
	sites$geo_source[i_chi] <- "estimate"

	# Kabacan, Cotabato (Philippines): printed 114°50' E (South China Sea) instead of 124°50' E
	i_kab <- sites$set_no %in% c(9L, 10L)
	sites$longitude[i_kab] <- 124 + 50 / 60
	sites$geo_from_source[i_kab] <- FALSE
	sites$geo_uncertainty[i_kab] <- 5000
	sites$geo_source[i_kab] <- "corrected source typo"

	# Read Master hybrid/pedigree lookup from 05CHTTW5.xls
	fm <- ff[basename(ff) == "05CHTTW5.xls"]
	rm <- carobiner::read.excel(fm, sheet="Master", col_names=FALSE, col_types="text", na=c("", "NA"))
	rm <- rm[8:43, ]
	ped_map <- data.frame(
		entry_no = as.integer(rm[[1]]),
		master_variety = clean_str(rm[[2]]),
		master_pedigree = clean_str(rm[[3]])
	)

	dis_specs <- rbind(
		c("bipolaris", "southern leaf blight", "disease"),
		c("fusa", "fusarium", "disease"),
		c("smut", "smut", "disease"),
		c("ear rot", "ear rot", "disease"),
		c("fluores", "stenocarpella ear rot", "disease"),
		c("southern rust", "rust", "disease"),
		c("\\bgls\\b", "gray leaf spot", "disease"),
		c("\\bmsv\\b", "maize streak virus", "disease"),
		c("sheath blight", "sheath blight", "disease"),
		c("sclerop", "sclerospora macrospora", "disease"),
		c("stunt", "corn stunt", "disease"),
		c("tar\\s*spot", "tar spot", "disease"),
		c("flav", "aspergillus flavus", "disease"),
		c("leaf diseases", "leaf diseases", "disease"),
		c("\\bdmp\\b", "downy mildew", "disease"),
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
		set_no <- as.integer(sub("^05CHTTW([0-9]+)-1\\.xls$", "\\1", basename(f), ignore.case=TRUE))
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

		find_col <- function(pat, exclude=NULL) {
			i <- grep(pat, nm, ignore.case=TRUE)
			if (!is.null(exclude) && length(i)) i <- i[!grepl(exclude, nm[i], ignore.case=TRUE)]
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
		coop <- paste(na.omit(as.character(unlist(r[2, ]))), collapse=" ")

		entry_no <- as.integer(sub[[1]])
		wide <- data.frame(
			set_no = set_no,
			entry_no = entry_no,
			variety_code = as.character(entry_no),
			variety = NA_character_,
			variety_pedigree = NA_character_,
			variety_type = ifelse(entry_no <= 33L, "hybrid", NA_character_),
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
			lime_used = map_yn(get_agro(r, i_agro, "Liming")),
			on_farm = if (grepl("Agricultor", coop, ignore.case=TRUE)) TRUE else NA
		)
		idx <- match(wide$entry_no, ped_map$entry_no)
		wide$variety <- ped_map$master_variety[idx]
		wide$variety_pedigree <- ped_map$master_pedigree[idx]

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
		wide <- data.frame(
			set_no = 6L,
			entry_no = entry_no,
			variety_code = as.character(entry_no),
			variety = clean_str(sub[[2]]),
			variety_pedigree = clean_str(sub[[3]]),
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
			lime_used = NA,
			on_farm = NA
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
		"05CHTTW5-1.xls", "05CHTTW7-1.xls", "05CHTTW8-1.xls", "05CHTTW9-1.xls",
		"05CHTTW10-1.xls", "05CHTTW18-1.xls", "05CHTTW19-1.xls", "05CHTTW20-1.xls",
		"05CHTTW23-1.xls", "05CHTTW24-1.xls", "05CHTTW25-1.xls", "05CHTTW26-1.xls",
		"05CHTTW27-1.xls", "05CHTTW28-1.xls", "05CHTTW32-1.xls", "05CHTTW38-1.xls"
	)]
	parts <- c(lapply(std_files, read_std), list(read_set6(ff[basename(ff) == "05CHTTW6-1.xls"])))
	d <- do.call(rbind, lapply(parts, function(x) x$wide))
	long <- do.call(rbind, lapply(parts, function(x) x$long))

	d <- merge(d, sites, by="set_no", all.x=TRUE)
	d$crop <- "maize"
	d$grain_color <- "white"
	d$treatment <- d$variety
	d$yield_part <- "grain"
	# CIMMYT 2005 IMTP grain yield is adjusted to 15% moisture (confirmed by Set 20 comment and Fieldbook check)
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
