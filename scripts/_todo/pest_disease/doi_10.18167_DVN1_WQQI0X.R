# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trap_crop: perimeter trap crop treatment ("none" or "erianthus")
# cropping_season: multi-year sugarcane cropping season (e.g. "2014/2015")
# damaged_stalks: number of stalks with borer leaf damage
# stalks_observed: number of stalks observed per plot
# stalk_id: individual stalk identifier within plot (1-100)
# internodes: total number of internodes on the sampled stalk
# bored_internodes: number of stem-borer damaged internodes on the stalk
# bored_stalk: logical indicator whether the stalk was bored
# whips: cumulated number of smut whips per plot
# rating_0, rating_1, rating_2, rating_3, rating_4, rating_5: stalk counts per class
# rating_5_side_shoots: stalks with rating 5 and side shoots

## NEW VALUES
# crop: erianthus (Erianthus arundinaceus, clone 28NG7)
# pest_species: Chilo sacchariphagus
# disease: gumming, leaf scald

carob_script <- function(path) {

"
Raw data for Nibouche et al. 2019 Crop Protection Erianthus arundinaceus as a trap crop for the sugarcane stem borer Chilo sacchariphagus: field validation and disease risk assessment

The aim of this study was to determine the efficiency of using Erianthus arundinaceus as a trap crop to control Chilo sacchariphagus in sugarcane in commercial field conditions and to assess the susceptibility of Erianthus arundinaceus to three major sugarcane diseases: smut, leaf-scald and gumming. The raw data presented here were collected in Reunion (1) in a three-year field trial and (2) in three on-station trials.
"

	issues <- "
	Exact farm/station coordinates absent; La Mare station used (author should refine).
	Leaf-scald variable docx copies gumming wording; mapped to disease = leaf scald.
	Gumming/leaf-scald observation years absent from CSVs; smut has cropping season.
	Leaf damage and stalk damage are on-farm PTC; disease screens are on-station.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer,
	Missing: K_fertilizer, planting_date, harvest_date.
	Nibouche et al. 2019 (Crop Protection 124: 104877), Réunion. Stalk-level and
	repeated disease assessments are in long; plot-level summaries in d.
	"

	uri <- "doi:10.18167/DVN1/WQQI0X"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.cropro.2019.104877",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "trap_crop;treatment",
		response_vars = "pest_severity;disease_incidence;bored_internodes;whips",
		carob_LLM = "Gemini 4 Neon",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 90,
		carob_effort = 0
	)

	parse_date <- function(x) {
		mon <- c(
			january="01", february="02", march="03", april="04",
			may="05", june="06", july="07", august="08",
			september="09", october="10", november="11", december="12"
		)
		parts <- strsplit(trimws(as.character(x)), "\\s+")
		vapply(parts, function(z) {
			if (length(z) != 3) return(NA_character_)
			m <- unname(mon[tolower(z[2])])
			if (is.na(m)) return(NA_character_)
			sprintf("%s-%s-%02d", z[3], m, as.integer(z[1]))
		}, character(1))
	}

	## 1. Leaf damage (on-farm PTC validation, 2016) — plot rows + dated long
	f1 <- ff[basename(ff) == "Raw_data_for_Nibouche_et_al._2019_Crop_Protection_leaf_damage.csv"]
	r1 <- read.csv(f1, check.names=FALSE)
	r1$modality <- trimws(r1$modality)
	r1$plot_key <- paste(trimws(r1$Rep), r1$modality, sep = "_")
	u1 <- r1[!duplicated(r1$plot_key), ]
	d1 <- data.frame(
		record_id = seq_len(nrow(u1)),
		trial_id = "leaf_damage",
		treatment = u1$modality,
		crop = ifelse(grepl("erianthus", tolower(u1$modality)), "erianthus", "sugarcane"),
		variety = ifelse(grepl("erianthus", tolower(u1$modality)), "28NG7", NA_character_),
		trap_crop = ifelse(grepl("control", tolower(u1$modality)), "none", "erianthus"),
		rep = match(trimws(u1$Rep), LETTERS),
		plot_id = u1$plot_key,
		stress = "pests",
		borer_trial = TRUE,
		pest_species = "Chilo sacchariphagus",
		on_farm = TRUE
	)
	k1 <- match(r1$plot_key, u1$plot_key)
	long1 <- data.frame(
		record_id = d1$record_id[k1],
		trial_id = "leaf_damage",
		date = parse_date(r1$date),
		pest_severity = as.character(round(100 * as.numeric(r1$FA) / as.numeric(r1$nb_stalks), 1)),
		severity_scale = "%",
		damaged_stalks = as.integer(r1$FA),
		stalks_observed = as.integer(r1$nb_stalks)
	)

	## 2. Stalk damage — plot rows + stalk-level long
	f2 <- ff[basename(ff) == "Raw_data_for_Nibouche_et_al._2019_Crop_Protection_stalk_damage.csv"]
	r2 <- read.csv(f2, check.names=FALSE)
	r2$plot_key <- paste(as.integer(r2$year), trimws(as.character(r2$plot)), sep = "_")
	u2 <- r2[!duplicated(r2$plot_key), ]
	d2 <- data.frame(
		record_id = max(d1$record_id) + seq_len(nrow(u2)),
		trial_id = paste0("stalk_damage_", as.integer(u2$year)),
		treatment = trimws(u2$modality),
		crop = "sugarcane",
		trap_crop = ifelse(tolower(trimws(u2$modality)) == "control", "none", "erianthus"),
		rep = match(trimws(u2$replication), LETTERS),
		plot_id = trimws(as.character(u2$plot)),
		date = as.character(as.integer(u2$year)),
		stress = "pests",
		borer_trial = TRUE,
		pest_species = "Chilo sacchariphagus",
		on_farm = TRUE
	)
	k2 <- match(r2$plot_key, u2$plot_key)
	long2 <- data.frame(
		record_id = d2$record_id[k2],
		trial_id = d2$trial_id[k2],
		date = as.character(as.integer(r2$year)),
		stalk_id = as.integer(r2$stalk),
		internodes = as.integer(r2$internodes),
		bored_internodes = as.integer(r2$bored_inter),
		bored_stalk = as.logical(r2$bored_stalk),
		pest_severity = as.character(round(100 * as.numeric(r2$bored_inter) / as.numeric(r2$internodes), 1)),
		severity_scale = "%"
	)

	## 3-4. Gumming / leaf scald — one plot row; repeated assessments in long
	read_disease_ratings <- function(file, trial, dis_name, id0) {
		r <- read.csv(file, check.names=FALSE)
		cv <- trimws(as.character(r$cultivar))
		r$plot_id <- trimws(as.character(r$elementary_plot))
		u <- r[!duplicated(r$plot_id), ]
		n_plots <- nrow(u)
		out <- data.frame(
			record_id = id0 + seq_len(n_plots),
			trial_id = trial,
			treatment = trimws(as.character(u$cultivar)),
			crop = ifelse(trimws(as.character(u$cultivar)) == "28NG7", "erianthus", "sugarcane"),
			variety = trimws(as.character(u$cultivar)),
			trap_crop = "none",
			rep = as.integer(u$block),
			plot_id = u$plot_id,
			stress = "disease",
			disease = dis_name,
			on_farm = FALSE
		)
		ord <- ave(seq_len(nrow(r)), r$plot_id, FUN = seq_along)
		rcols <- grep("^rating_", names(r), value=TRUE)
		tot <- rowSums(r[, rcols, drop=FALSE], na.rm=TRUE)
		symp <- tot - as.numeric(r$rating_0)
		k <- match(r$plot_id, u$plot_id)
		lng <- data.frame(
			record_id = out$record_id[k],
			trial_id = trial,
			order = as.integer(ord),
			disease_incidence = as.character(round(100 * symp / tot, 2)),
			severity_scale = "0-5"
		)
		for (rc in rcols) {
			lng[[rc]] <- as.integer(r[[rc]])
		}
		list(d = out, long = lng)
	}

	f3 <- ff[basename(ff) == "Raw_data_for_Nibouche_et al._2019_Crop_Protection_gumming.csv"]
	f4 <- ff[basename(ff) == "Raw_data_for_Nibouche_et_al._2019_Crop_Protection_leaf_scald.csv"]
	g3 <- read_disease_ratings(f3, "gumming", "gumming", max(d2$record_id))
	g4 <- read_disease_ratings(f4, "leaf_scald", "leaf scald", max(g3$d$record_id))

	## 5. Smut (one assessment per plot x cropping season)
	f5 <- ff[basename(ff) == "Raw_data_for_Nibouche_et_al._2019_Crop_Protection_smut.csv"]
	r5 <- read.csv(f5, check.names=FALSE)
	cv5 <- trimws(as.character(r5$cultivar))
	d5 <- data.frame(
		record_id = max(g4$d$record_id) + seq_len(nrow(r5)),
		trial_id = "smut",
		treatment = cv5,
		crop = ifelse(cv5 == "28NG7", "erianthus", "sugarcane"),
		variety = cv5,
		trap_crop = "none",
		rep = as.integer(r5$block),
		plot_id = paste(cv5, as.integer(r5$block), trimws(as.character(r5$year)), sep = "_"),
		cropping_season = trimws(as.character(r5$year)),
		date = substr(trimws(as.character(r5$year)), 1, 4),
		stress = "disease",
		disease = "smut",
		whips = as.integer(r5$whips),
		on_farm = FALSE
	)

	d <- carobiner::bindr(d1, d2, g3$d, g4$d, d5)
	long <- carobiner::bindr(long1, long2, g3$long, g4$long)

	d$country <- "Réunion"
	# CIRAD La Mare station (on-station screens); also applied to on-farm PTC as approx.
	d$location <- "Sainte-Marie"
	d$site <- "Station expérimentale de La Mare"
	d$latitude <- -20.896
	d$longitude <- 55.533
	d$geo_uncertainty <- ifelse(d$on_farm, 30000, 2000)
	d$geo_source <- "SOERE PRO / CIRAD La Mare, Sainte-Marie (on-farm sites approximate)"
	d$geo_from_source <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
