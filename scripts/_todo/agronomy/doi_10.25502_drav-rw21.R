# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# marketable_root_density: marketable cassava roots per ha.
# damaged_root_density: damaged cassava roots per ha.
# weed_control: total visual weed control efficacy (%).
# weed_control_broadleaf: broadleaf visual weed control efficacy (%).
# weed_control_grass: grass visual weed control efficacy (%).
# weed_control_sedge: sedge visual weed control efficacy (%).
# weed_dmy_broadleaf: broadleaf weed dry biomass (kg/ha).
# weed_dmy_grass: grass weed dry biomass (kg/ha).
# weed_dmy_sedge: sedge weed dry biomass (kg/ha).
# sprout_density: cassava sprouts (plants/ha) at that DAP.
# maize_density: maize plants/ha at that DAP.


carob_script <- function(path) {

"
Evaluation of foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide for post-emergence weed control in cassava (Bayer_trials_on_Monsoon)

Monsoon Active [foramsulfuron-sodium + thiecarbazone-methyl + cyprosulfamide ] was evaluated for post-emergence weed control cassava and cassava/maize intercrop for three years at six different sites across five States [Benue, Ogun, Osun, Oyo, and the Rivers States] in Nigeria. Monsoon was compared with Paraquat, a toxic herbicide already marked for de-registration in Nigeria. The evaluation included manual hoe weeding treatments. All post-emergence herbicides treatments in the assessment were applied under the canopy with a backpack spray fitted with a sprayhood. In 2020, a treatment where Monsoon was used under cassava canopy without a sprayhood was included in the assessment. All the trials were set up in a randomized complete block design and replicated four times. Cassava was monitored for injury. Treatment efficacy was assessed visually and from weed dry matter. Cassava and maize population at crop harvest and yield were assessed. The result showed that Monsoon was superior to Paraquat and manual hoe weeding in reducing weed pressure at most sites. Monsoon provided excellent control of major cassava weeds at all the sites. Monsoon did not affect crop stand negatively or depress cassava yield in both monocrop and intercropped plots. No crop injury was observed when Monsoon was applied under cassava canopy with or without a sprayhood at 7 to 8 weeks after planting cassava, indicating that Monsoon is suitable for post-emergence weed control in cassava and a potential replacement for Paraquat.
"

issues <- "
	No treatment legend in deposit, so herbicide treatments cannot be assigned to codes 1-8 (herbicide_product omitted).
	Some observation dates parse to January 2020 (m/d/y column) despite 8-15 WAP; kept as parsed.
"

notes <- "
	2020 on-station Bayer Monsoon trials (IITA, Ijaye, Ago-Owu, Onne; cassava harvested 2021); supersedes rejected duplicate doi:10.25502/4kkc-7m70/d (which lacks cassava harvest files).
	Cassava harvest from cassava-harvest-monocrop.csv (includes intercrop rows); maize Gyieldtha -> kg/ha with Perc_mc; fwy_stems up to 25.5 t/ha kept.
	Onne lacks cassava harvest and Ago-Owu lacks intercrop maize harvest; net plot area from NetPltm2 (19.2 m2).
	Weed efficacy (%), weed dry biomass (g/m2 x10 -> kg/ha; total mapped to weed_biomass), sprout/maize stands, and species densities stored in long (DAP = WAP * 7).
	Station coordinates assigned for IITA, Ijaye, Ago-Owu, and Onne (geo_from_source = FALSE, geo_uncertainty = 2000 m; CKAN coverage point unused).
	Missing: Crop injury, fertilizer, variety, irrigated, planting_date, and raw coordinates are not reported.
	Not processed: cassava-harvest-intercrop.csv (duplicates intercrop rows in monocrop file); TrtNo, Id/ID, BdRtWttha, per-plot counts/weights (per-ha used).
	Not processed: Row sprout counts, quadrat counts, maize subsample weights/StGraintha/GrainsMC, dictionary.
"

	uri <- "doi:10.25502/drav-rw21"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "PJ-NA2910",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "treatment",
		response_vars = "yield;fwy_stems;plant_density",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	readf <- function(bn) {
		f <- ff[basename(ff) == bn]
		read.csv(f, na.strings = c("", " ", "NA", "na"), check.names = FALSE)
	}
	colv <- function(r, nms) {
		nm <- nms[nms %in% names(r)]
		if (length(nm) == 0) return(rep(NA, nrow(r)))
		r[[nm[1]]]
	}
	num <- function(x) {
		x <- trimws(as.character(x))
		x[x == ""] <- NA
		as.numeric(x)
	}
	norm_loc <- function(x) {
		k <- gsub("[^a-z]", "", tolower(as.character(x)))
		ifelse(k %in% c("iita", "iitaibadan"), "IITA",
			ifelse(k == "agoowu", "Ago-Owu",
			ifelse(k == "onne", "Onne",
			ifelse(k == "ijaye", "Ijaye", trimws(as.character(x))))))
	}
	norm_sys <- function(x) {
		k <- gsub("[^a-z]", "", tolower(as.character(x)))
		ifelse(k %in% c("monocrop", "cassava"), "monocrop",
			ifelse(k %in% c("intercrop", "intecrop", "cassmaizentecrop", "cassavamaize"), "intercrop", NA_character_))
	}
	adm_of <- function(loc) {
		ifelse(loc %in% c("IITA", "Ijaye"), "Oyo", ifelse(loc == "Ago-Owu", "Osun", ifelse(loc == "Onne", "Rivers", NA_character_)))
	}
	geo <- data.frame(
		location = c("IITA", "Ijaye", "Ago-Owu", "Onne"),
		latitude = c(7.4918, 7.6280, 7.2619, 4.7200),
		longitude = c(3.9087, 3.8290, 4.2701, 7.1765)
	)
	parse_dates <- function(x) {
		x <- trimws(as.character(x))
		x[is.na(x) | x == ""] <- NA
		parts <- strsplit(x, "/", fixed = TRUE)
		kind <- rep(NA_character_, length(x))
		aa <- bb <- yy <- rep(NA_integer_, length(x))
		for (i in seq_along(parts)) {
			if (is.na(x[i]) || length(parts[[i]]) != 3) next
			aa[i] <- as.integer(parts[[i]][1])
			bb[i] <- as.integer(parts[[i]][2])
			yy[i] <- as.integer(parts[[i]][3])
			if (is.na(aa[i]) || is.na(bb[i]) || is.na(yy[i])) next
			if (aa[i] > 12) kind[i] <- "dmy"
			else if (bb[i] > 12) kind[i] <- "mdy"
			else kind[i] <- "amb"
		}
		known <- unique(kind[kind %in% c("dmy", "mdy")])
		fmt <- if (length(known) == 1) known else NA_character_
		out <- rep(NA_character_, length(x))
		for (i in seq_along(parts)) {
			k <- kind[i]
			if (is.na(k)) next
			if (k == "amb") k <- fmt
			if (is.na(k) || is.na(aa[i])) next
			if (k == "dmy") out[i] <- sprintf("%04d-%02d-%02d", yy[i], bb[i], aa[i])
			if (k == "mdy") out[i] <- sprintf("%04d-%02d-%02d", yy[i], aa[i], bb[i])
		}
		out
	}
	keys_of <- function(r) {
		data.frame(
			location = norm_loc(colv(r, "Loc")),
			system = norm_sys(colv(r, "CropSystem")),
			plot_id = trimws(as.character(colv(r, c("PlotNo", "Plot")))),
			rep = as.integer(num(colv(r, "Rep"))),
			treatment = trimws(as.character(colv(r, c("TRT", "Trt", "TrT"))))
		)
	}

	obs_names <- c("sproutweed-controlefficacy_mono.csv", "sproutweedcontrolefficacyinter.csv",
		"weedbiomass_mono.csv", "weedbiomass_inter.csv", "weeddensity_mono.csv", "weeddensity_inter.csv",
		"maizeexterbishment.csv", "maizeharvest.csv")
	key_list <- lapply(obs_names, function(bn) keys_of(readf(bn)))
	if (any(basename(ff) == "cassava-harvest-monocrop.csv")) {
		cas <- readf("cassava-harvest-monocrop.csv")
		kcas <- keys_of(cas)
		kcas$yield <- num(cas$TRtYldtha) * 1000
		kcas$yield_marketable <- num(cas$OkRtWttha) * 1000
		kcas$fwy_stems <- num(cas$StmWttha) * 1000
		kcas$plant_density <- num(cas$NoPltha)
		kcas$stem_density <- num(cas$NoStemha)
		kcas$marketable_root_density <- num(cas$NoOkRtha)
		kcas$damaged_root_density <- num(cas$NoBdRtha)
		kcas$plot_area <- num(cas$NetPltm2)
		kcas$harvest_date <- parse_dates(cas$HarvestDate)
		key_list <- c(list(kcas), key_list)
	} else {
		kcas <- NULL
	}
	mz <- readf("maizeharvest.csv")
	kmz <- keys_of(mz)
	kmz$mz_yield <- num(mz$Gyieldtha) * 1000
	kmz$mz_moisture <- num(mz$Perc_mc)
	kmz$mz_density <- num(mz$Mstandha)
	kmz$mz_residue <- num(mz$StvYldtha) * 1000
	kmz$mz_harvest <- parse_dates(colv(mz, c("HarvestDate", "Date")))

	allk <- do.call(rbind, lapply(key_list, function(k) k[, c("location", "system", "plot_id", "rep", "treatment")]))
	allk <- allk[!is.na(allk$plot_id) & allk$plot_id != "" & !is.na(allk$system) & !is.na(allk$location), ]
	allk <- allk[order(is.na(allk$treatment), is.na(allk$rep)), ]
	allk <- allk[!duplicated(allk[, c("location", "system", "plot_id")]), ]

	if (is.null(kcas)) {
		yld <- data.frame(location = character(), system = character(), plot_id = character(),
			yield = numeric(), yield_marketable = numeric(), fwy_stems = numeric(),
			plant_density = numeric(), stem_density = numeric(), marketable_root_density = numeric(),
			damaged_root_density = numeric(), plot_area = numeric(), harvest_date = character()
		)
	} else {
		yld <- kcas[!is.na(kcas$plot_id) & kcas$plot_id != "",
			c("location", "system", "plot_id", "yield", "yield_marketable", "fwy_stems", "plant_density",
				"stem_density", "marketable_root_density", "damaged_root_density", "plot_area", "harvest_date")]
	}
	mzv <- kmz[!is.na(kmz$plot_id) & kmz$plot_id != "",
		c("location", "system", "plot_id", "mz_yield", "mz_moisture", "mz_density", "mz_residue", "mz_harvest")]
	d <- merge(allk, yld, by = c("location", "system", "plot_id"), all.x = TRUE)
	d <- merge(d, mzv, by = c("location", "system", "plot_id"), all.x = TRUE)
	d$rep <- as.integer(d$rep)
	d$plot_key <- paste(d$location, d$system, d$plot_id, sep = "|")
	d$adm1 <- adm_of(d$location)
	gi <- match(d$location, geo$location)
	d$latitude <- geo$latitude[gi]
	d$longitude <- geo$longitude[gi]
	d$country <- "Nigeria"
	d$crop <- "cassava"
	d$intercropped <- d$system == "intercrop"
	d$intercrops <- ifelse(d$system == "intercrop", "maize", "none")
	d$yield_part <- "roots"
	d$yield_isfresh <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"

	inter <- d$system == "intercrop"
	mzrows <- d[inter, ]
	mzrows$crop <- "maize"
	mzrows$intercrops <- "cassava"
	mzrows$yield <- mzrows$mz_yield
	mzrows$yield_part <- "grain"
	mzrows$yield_isfresh <- FALSE
	mzrows$yield_moisture <- mzrows$mz_moisture
	mzrows$plant_density <- mzrows$mz_density
	mzrows$dmy_residue <- mzrows$mz_residue
	mzrows$fwy_stems <- NA_real_
	mzrows$stem_density <- NA_real_
	mzrows$yield_marketable <- NA_real_
	mzrows$marketable_root_density <- NA_real_
	mzrows$damaged_root_density <- NA_real_
	mzrows$harvest_date <- mzrows$mz_harvest
	d$yield_moisture <- NA_real_
	d$dmy_residue <- NA_real_
	d <- rbind(d, mzrows)
	d$mz_yield <- d$mz_moisture <- d$mz_density <- d$mz_residue <- d$mz_harvest <- NULL
	d$location <- carobiner::fix_name(d$location, "title")
	d$adm1 <- carobiner::fix_name(d$adm1, "title")
	d$trial_id <- paste(d$location, d$system, "2020", sep = "_")
	d$system <- NULL
	d$record_id <- as.integer(seq_len(nrow(d)))
	for (nm in c("yield_marketable", "fwy_stems", "stem_density", "marketable_root_density", "damaged_root_density", "plot_area", "dmy_residue")) {
		if (nm %in% names(d) && all(is.na(d[[nm]]))) d[[nm]] <- NULL
	}

	meas_row <- function(r, sprout, maize) {
		k <- keys_of(r)
		ok <- !is.na(k$plot_id) & k$plot_id != "" & !is.na(k$system)
		wap <- num(colv(r, "WAP"))
		data.frame(
			plot_key = paste(k$location, k$system, k$plot_id, sep = "|")[ok],
			DAP = as.integer(wap * 7)[ok],
			date = parse_dates(colv(r, c("Date", "HarvestDate")))[ok],
			weed_control = if (sprout) num(colv(r, "WCRTotal"))[ok] else rep(NA_real_, sum(ok)),
			weed_control_broadleaf = if (sprout) num(colv(r, "WCRBL"))[ok] else rep(NA_real_, sum(ok)),
			weed_control_grass = if (sprout) num(colv(r, "WCRGR"))[ok] else rep(NA_real_, sum(ok)),
			weed_control_sedge = if (sprout) num(colv(r, "WCRSG"))[ok] else rep(NA_real_, sum(ok)),
			sprout_density = if (sprout) num(colv(r, "CaSprtha"))[ok] else rep(NA_real_, sum(ok)),
			maize_density = if (maize) num(colv(r, "MzCntha"))[ok] else rep(NA_real_, sum(ok)),
			weed_dmy_broadleaf = if (!sprout && !maize) num(colv(r, "BLBiogm2"))[ok] * 10 else rep(NA_real_, sum(ok)),
			weed_dmy_grass = if (!sprout && !maize) num(colv(r, "GrBiogm2"))[ok] * 10 else rep(NA_real_, sum(ok)),
			weed_dmy_sedge = if (!sprout && !maize) num(colv(r, "SgBiogm2"))[ok] * 10 else rep(NA_real_, sum(ok)),
			weed_biomass = if (!sprout && !maize) num(colv(r, "TBiogm2"))[ok] * 10 else rep(NA_real_, sum(ok))
		)
	}
	blocks <- list(
		meas_row(readf("sproutweed-controlefficacy_mono.csv"), TRUE, FALSE),
		meas_row(readf("sproutweedcontrolefficacyinter.csv"), TRUE, FALSE),
		meas_row(readf("maizeexterbishment.csv"), FALSE, TRUE),
		meas_row(readf("weedbiomass_mono.csv"), FALSE, FALSE),
		meas_row(readf("weedbiomass_inter.csv"), FALSE, FALSE)
	)
	plot_long <- blocks[[1]]
	for (i in 2:length(blocks)) {
		b <- blocks[[i]]
		plot_long <- merge(plot_long, b, by = c("plot_key", "DAP"), all = TRUE, suffixes = c("", ".b"))
		if ("date.b" %in% names(plot_long)) {
			plot_long$date <- ifelse(is.na(plot_long$date) | plot_long$date == "", plot_long$date.b, plot_long$date)
			plot_long$date.b <- NULL
		}
		bnms <- names(plot_long)[grepl("\\.b$", names(plot_long))]
		for (nm in bnms) {
			base <- sub("\\.b$", "", nm)
			plot_long[[base]] <- ifelse(is.na(plot_long[[base]]), plot_long[[nm]], plot_long[[base]])
			plot_long[[nm]] <- NULL
		}
	}

	sp_pieces <- list()
	for (bn in c("weeddensity_mono.csv", "weeddensity_inter.csv")) {
		r <- readf(bn)
		k <- keys_of(r)
		ok <- !is.na(k$plot_id) & k$plot_id != "" & !is.na(k$system) & !is.na(num(colv(r, "Denm2")))
		sp_pieces[[bn]] <- data.frame(
			plot_key = paste(k$location, k$system, k$plot_id, sep = "|")[ok],
			DAP = as.integer(num(colv(r, "WAP")) * 7)[ok],
			date = parse_dates(colv(r, c("Date", "HarvestDate")))[ok],
			weed_species = as.character(colv(r, "SpeciesCode"))[ok],
			weed_density = num(colv(r, "Denm2"))[ok] * 10000
		)
	}
	sp <- do.call(rbind, sp_pieces)
	dlong <- carobiner::bindr(plot_long, sp)
	mcols <- c("weed_control", "weed_control_broadleaf", "weed_control_grass", "weed_control_sedge",
		"sprout_density", "maize_density", "weed_dmy_broadleaf", "weed_dmy_grass", "weed_dmy_sedge", "weed_biomass", "weed_density")
	dlong <- dlong[rowSums(!is.na(dlong[, mcols])) > 0, ]
	cas_key <- d[d$crop == "cassava", c("plot_key", "record_id")]
	dlong <- merge(dlong, cas_key, by = "plot_key", all.x = TRUE)
	dlong$plot_key <- NULL
	d$plot_key <- NULL

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
