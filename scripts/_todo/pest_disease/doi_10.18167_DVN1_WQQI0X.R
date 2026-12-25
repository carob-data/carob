# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trap_crop: perimeter trap crop species grown around the field ("none" or "erianthus")
# damaged_stalks: number of stalks with stem-borer leaf damage
# bored_stalks: number of stalks bored by the stem borer
# stalks_observed: number of stalks observed for stem borer damage
# stalks_rated: number of stalks rated for disease severity
# stalk_id: stalk identifier within the plot (1-100)
# internodes: number of internodes of the observed stalk
# bored_internodes: number of stem-borer bored internodes of the observed stalk
# bored_stalk: was the observed stalk bored?
# whips: cumulated number of smut whips per plot
# rating_0, rating_1, rating_2, rating_3, rating_4, rating_5: number of stalks rated 0
#   (no symptoms) to 5 (most severe) on the 0-5 disease severity scale
# rating_5_side_shoots: number of stalks rated 5 that developed side shoots

## NEW VALUES
# crop: erianthus (Erianthus arundinaceus)
# pathogen: Sporisorium scitamineum, Xanthomonas albilineans,
#   Xanthomonas axonopodis pv. vasculorum

carob_script <- function(path) {

"
Raw data for Nibouche et al. 2019 Crop Protection Erianthus arundinaceus as a trap crop for the sugarcane stem borer Chilo sacchariphagus: field validation and disease risk assessment

The aim of this study was to determine the efficiency of using Erianthus arundinaceus as a trap crop to control Chilo sacchariphagus in sugarcane in commercial field conditions and to assess the susceptibility of Erianthus arundinaceus to three major sugarcane diseases: smut, leaf-scald and gumming. The raw data presented here were collected in Reunion (1) in a three-year field trial and (2) in three on-station trials.
"

issues <- "
	The publication is paywalled, so the fields of the on-farm trial (its Table 1), the
	station of the three disease screening trials, the plot sizes and the dates of the
	gumming and leaf scald assessments could not be read. Coordinates are those of the
	centre of Réunion (30 km); the author should replace them.
	The gumming and the leaf scald file each have two undated assessments per plot; they
	are rows 1 and 2 of the long table for each plot.
	Replication B has two trap-cropped fields (B2 and B3 in the stalk damage file) and
	two leaf damage observations per modality, but the leaf damage file does not say
	which field each observation belongs to, so these records share a plot_id.
	Replication D has no leaf damage observation on the erianthus perimeter.
"

notes <- "
	Missing: yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer,
	Missing: K_fertilizer, planting_date, harvest_date, plot_area.
	Nibouche et al. 2019 (Crop Protection 124: 104877), Réunion. Two kinds of trial are
	kept apart by trial_id: an on-farm validation of an erianthus perimeter trap crop
	(leaf damage in 2016 and stalk damage in 2014-2016, replications A-F, which are the
	same fields) and three on-station cultivar screens for smut, leaf scald and gumming
	in which erianthus clone 28NG7 is one of the entries.
	Leaf damage is the percentage of observed stalks with borer leaf damage. Stalk
	damage is given per stalk in long (100 stalks per plot) and summarized per plot in d
	as the percentage of bored internodes and the number of bored stalks.
	For gumming and leaf scald, the counts of stalks per severity class are kept in long
	and are summarized there as the percentage of stalks with symptoms
	(disease_incidence) and the mean severity class (disease_severity, scale 0-5).
	The variable description of leaf scald repeats the wording of the gumming file
	('stalks exhibiting gumming symptoms'); the file is treated as leaf scald.
	The cultivars differ between the three screens (8 x 7 blocks for smut and gumming,
	6 x 9 blocks for leaf scald), so they are three separate trials.
	Smut is the cumulated number of whips per plot (whips); the plot size is not given,
	so it cannot be expressed per unit area, and there is no stalk count to turn it
	into an incidence.
	Not processed: nothing.
"

	uri <- "doi:10.18167/DVN1/WQQI0X"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.cropro.2019.104877",
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "treatment;trap_crop",
		response_vars = "pest_severity;disease_incidence;disease_severity;whips",
		carob_LLM = "Claude Opus 5.6",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Raw_data_for_Nibouche_et_al._2019_Crop_Protection_leaf_damage.csv"]
	f2 <- ff[basename(ff) == "Raw_data_for_Nibouche_et_al._2019_Crop_Protection_stalk_damage.csv"]
	f3 <- ff[basename(ff) == "Raw_data_for_Nibouche_et al._2019_Crop_Protection_gumming.csv"]
	f4 <- ff[basename(ff) == "Raw_data_for_Nibouche_et_al._2019_Crop_Protection_leaf_scald.csv"]
	f5 <- ff[basename(ff) == "Raw_data_for_Nibouche_et_al._2019_Crop_Protection_smut.csv"]

	## leaf damage caused by young borer larvae, on-farm, 2016
	r1 <- read.csv(f1)
	## one bored stalk per stalk, on-farm, 2014-2016
	r2 <- read.csv(f2)
	## number of stalks per gumming severity class, on-station cultivar screen
	r3 <- read.csv(f3)
	## number of stalks per leaf scald severity class, on-station cultivar screen
	r4 <- read.csv(f4)
	## number of smut whips per plot, on-station cultivar screen
	r5 <- read.csv(f5)

	## 1. Leaf damage: one record per field and observation date
	mod1 <- trimws(r1$modality)
	d1 <- data.frame(
		record_id = seq_len(nrow(r1)),
		trial_id = "leaf_damage_2016",
		date = carobiner::parse_dates(r1$date),
		treatment = mod1,
		crop = ifelse(grepl("erianthus", mod1), "erianthus", "sugarcane"),
		variety = ifelse(grepl("erianthus", mod1), "28NG7", NA),
		trap_crop = ifelse(mod1 == "sugarcane control", "none", "erianthus"),
		rep = match(trimws(r1$Rep), LETTERS),
		plot_id = paste(trimws(r1$Rep), mod1, sep="_"),
		damaged_stalks = r1$FA,
		stalks_observed = r1$nb_stalks,
		pest_severity = as.character(round(100 * r1$FA / r1$nb_stalks, 1)),
		severity_scale = "0-100% of stalks with leaf damage",
		on_farm = TRUE
	)

	## 2. Stalk damage: one record per field and year, one long row per stalk
	key2 <- paste(r2$year, trimws(r2$plot), sep="_")
	i2 <- !duplicated(key2)
	d2 <- data.frame(
		record_id = max(d1$record_id) + seq_len(sum(i2)),
		trial_id = paste0("stalk_damage_", r2$year[i2]),
		date = as.character(r2$year[i2]),
		treatment = trimws(r2$modality[i2]),
		crop = "sugarcane",
		trap_crop = ifelse(trimws(r2$modality[i2]) == "control", "none", "erianthus"),
		rep = match(trimws(r2$replication[i2]), LETTERS),
		plot_id = trimws(r2$plot[i2]),
		stalks_observed = as.integer(table(key2)[key2[i2]]),
		bored_stalks = as.integer(tapply(r2$bored_stalk, key2, sum)[key2[i2]]),
		on_farm = TRUE
	)
	d2$pest_severity <- as.character(round(100 * tapply(r2$bored_inter, key2, sum)[key2[i2]] /
		tapply(r2$internodes, key2, sum)[key2[i2]], 1))
	d2$severity_scale <- "0-100% of bored internodes"
	long2 <- data.frame(
		record_id = d2$record_id[match(key2, key2[i2])],
		trial_id = paste0("stalk_damage_", r2$year),
		stalk_id = r2$stalk,
		internodes = r2$internodes,
		bored_internodes = r2$bored_inter,
		bored_stalk = as.logical(r2$bored_stalk)
	)

	## 3. Gumming: one record per plot, one long row per assessment
	n3 <- rowSums(r3[, paste0("rating_", 0:5)])
	i3 <- !duplicated(r3$elementary_plot)
	d3 <- data.frame(
		record_id = max(d2$record_id) + seq_len(sum(i3)),
		trial_id = "gumming",
		treatment = r3$cultivar[i3],
		variety = r3$cultivar[i3],
		crop = ifelse(r3$cultivar[i3] == "28NG7", "erianthus", "sugarcane"),
		rep = r3$block[i3],
		block_id = as.character(r3$block[i3]),
		plot_id = r3$elementary_plot[i3],
		trap_crop = "none",
		disease = "gumming",
		pathogen = "Xanthomonas axonopodis pv. vasculorum",
		severity_scale = "0-5",
		on_farm = FALSE
	)
	long3 <- data.frame(
		record_id = d3$record_id[match(r3$elementary_plot, d3$plot_id)],
		trial_id = "gumming",
		order = ave(seq_len(nrow(r3)), r3$elementary_plot, FUN=seq_along),
		stalks_rated = n3,
		disease_incidence = as.character(round(100 * (n3 - r3$rating_0) / n3, 1)),
		disease_severity = as.character(round(as.vector(as.matrix(r3[, paste0("rating_", 0:5)]) %*% (0:5)) / n3, 2)),
		rating_0 = r3$rating_0,
		rating_1 = r3$rating_1,
		rating_2 = r3$rating_2,
		rating_3 = r3$rating_3,
		rating_4 = r3$rating_4,
		rating_5 = r3$rating_5
	)

	## 4. Leaf scald: one record per plot, one long row per assessment
	n4 <- rowSums(r4[, paste0("rating_", 0:5)])
	i4 <- !duplicated(r4$elementary_plot)
	d4 <- data.frame(
		record_id = max(d3$record_id) + seq_len(sum(i4)),
		trial_id = "leaf_scald",
		treatment = r4$cultivar[i4],
		variety = r4$cultivar[i4],
		crop = ifelse(r4$cultivar[i4] == "28NG7", "erianthus", "sugarcane"),
		rep = r4$block[i4],
		block_id = as.character(r4$block[i4]),
		plot_id = r4$elementary_plot[i4],
		trap_crop = "none",
		disease = "leaf scald",
		pathogen = "Xanthomonas albilineans",
		severity_scale = "0-5",
		on_farm = FALSE
	)
	long4 <- data.frame(
		record_id = d4$record_id[match(r4$elementary_plot, d4$plot_id)],
		trial_id = "leaf_scald",
		order = ave(seq_len(nrow(r4)), r4$elementary_plot, FUN=seq_along),
		stalks_rated = n4,
		disease_incidence = as.character(round(100 * (n4 - r4$rating_0) / n4, 1)),
		disease_severity = as.character(round(as.vector(as.matrix(r4[, paste0("rating_", 0:5)]) %*% (0:5)) / n4, 2)),
		rating_0 = r4$rating_0,
		rating_1 = r4$rating_1,
		rating_2 = r4$rating_2,
		rating_3 = r4$rating_3,
		rating_4 = r4$rating_4,
		rating_5 = r4$rating_5,
		rating_5_side_shoots = r4$rating_5_side_shoots
	)

	## 5. Smut: one record per plot and cropping season
	d5 <- data.frame(
		record_id = max(d4$record_id) + seq_len(nrow(r5)),
		trial_id = paste0("smut_", sub("/", "-", r5$year)),
		date = substr(r5$year, 1, 4),
		treatment = r5$cultivar,
		variety = r5$cultivar,
		crop = ifelse(r5$cultivar == "28NG7", "erianthus", "sugarcane"),
		rep = r5$block,
		block_id = as.character(r5$block),
		plot_id = paste(r5$cultivar, r5$block, sep="-"),
		trap_crop = "none",
		disease = "smut",
		pathogen = "Sporisorium scitamineum",
		whips = r5$whips,
		on_farm = FALSE
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5)
	long <- carobiner::bindr(long2, long3, long4)

	d$stress <- ifelse(is.na(d$disease), "pests", "disease")
	d$borer_trial <- is.na(d$disease)
	d$pest_species <- ifelse(is.na(d$disease), "Chilo sacchariphagus", NA)
	d$country <- "Réunion"
	## the fields and the station are not identified; centre of Réunion
	d$latitude <- -21.12
	d$longitude <- 55.53
	d$geo_uncertainty <- 30000
	d$geo_source <- "centre of Réunion island"
	d$geo_from_source <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
