# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper: Badu-Apraku et al. 2020, Agronomy 10:1188, doi:10.3390/agronomy10081188; data = its 4 Striga-free environments.
# Companion of doi:10.25502/1sat-7451/d (Striga-infested trials of the same 54 hybrids); same mapping.
# 54 early hybrids of three breeding periods; 9 x 6 lattice, 3 reps; Abuja 2017 and 2018, Ina (Benin) 2017, Mokwa 2019.
# data_dictionary.csv is the codebook (copied from the infested set: lists Striga columns not in the data); used for comments only.

## ISSUES
# 7 records in 3 groups (same entry and site, other reps) have all 22 traits identical: copies; all 7 set NA (original unknown), rows kept.
# Number of rows per plot not stated; per-ha values assume 2 rows x 4 m x 0.75 m (6 m2). Check.
# YIELD/FWT factor differs by site (Abuja 2017 x1.3, Ina x2 of the others): harvest area or computation differs; kept.
# Plants harvested exceed plant stand on 80 plots (Abuja 2018: 50, Ina: 28); kept as reported.
# Paper's period 2 and 3 yield means equal the data's ERA 3 and 2 means (swapped); data kept.
# ASI sign lost on 8 plots (silking before anthesis); kept as reported.
# Paper's fertilizer text contradicts itself (60-60-60 + 60 N, or 30-30-30 as NPK 15-15-15 at 25 DAP); fertilizer left NA.
# Paper analysis section says three Striga-free environments, but data and Tables 1-2 have four; data kept.
# Ina coordinates in the paper are invalid (2 deg 62 min E, 9 deg 30 min N); OpenStreetMap point used; elevation 119 m kept but doubtful.
# Planting and harvest dates not reported (year only); on_farm and irrigated not stated; left NA.

## NEW VARIABLES
# variety_development_year: year the hybrid was developed (checked: variety_release_year = release, not development)
# ear_plant: ears per plant (ears / plants harvested), ratio (checked: cob_density = per ha; ear_aspect)
# grain_moisture: grain moisture at harvest, % (checked: yield_moisture = moisture of the reported yield, storage_moisture)

## NOT PROCESSED
# FWT (field weight of ears per plot): used to compute YIELD (80% shelling, 15% moisture; paper).
# PL_HARV, RL, SL (counts per plot): recoverable from cob_density / ear_plant and the lodging percentages.
# RL_TRANS, SL_TRANS: sqrt(x+1) transformations of the lodging percentages.
# ERA and YR_RATING: breeding period and rank of the development year, both derived from the second YEAR column.


carob_script <- function(path) {

"
Evaluation of early maize hybrids under Striga non-infested conditions in West Africa between 2017 and 2019

Stress Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/3022-7b68"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CSIR;INRAB",
		publication = "doi:10.3390/agronomy10081188",
		project = "Stress Tolerant Maize for Africa (STMA)",
		design = "9 x 6 lattice, 3 replicates; plots 4 m long, rows 0.75 m apart",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;ear_plant;cob_density;plant_density;disease_incidence",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-07",
		carob_completion = 95,
		carob_effort = 0.25,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "striga-free_dataset.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; 4 environments (TRIAL x LOC), 54 entries x 3 reps each; second YEAR column (read as YEAR.1) is the development year

	## d1: plots, from r1
	site <- c(ABUN="Abuja", INAUN="Ina", MOOPT="Mokwa")[r1$LOC]     # Abuja 2017 and 2018, Ina 2017, Mokwa 2019 (paper)
	ped <- trimws(r1$PEDIGREE)
	vtype <- ifelse(grepl("Pop", ped), "top-cross hybrid",
		ifelse(grepl("^\\(.*\\) x \\(", ped), "double-cross hybrid",
		ifelse(grepl("\\(", ped), "three-way cross hybrid", "single-cross hybrid")))
	parea <- 2 * 4 * 0.75                                            # m2; 4 m rows 0.75 m apart (paper); 2 rows assumed: max stand 44 = 2 rows x 11 hills x 2 plants
	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = paste(r1$TRIAL, r1$LOC, sep="_"),
		location = site,
		planting_date = as.character(r1$YEAR),                       # year only
		rep = as.integer(r1$REP),
		block_id = as.character(r1$BLOCK),
		plot_id = paste(r1$TRIAL, r1$LOC, r1$PLOT, sep="_"),
		variety_code = as.character(r1$ENTRY),                       # entry number (codebook: ENTRY, genotypes)
		variety = ped,
		variety_pedigree = ped,
		variety_type = vtype,                                        # from the pedigree: population x line = top cross
		variety_development_year = as.integer(r1$YEAR.1),            # codebook: YEAR_DEV, year of development of the hybrids
		yield = r1$YIELD,                                            # kg/ha, from ear weight at 80% shelling, at 15% moisture (paper)
		plant_density = r1$PLST / parea * 10000,                     # plant stand per plot (codebook)
		cob_density = r1$E_HARV / parea * 10000,                     # ears harvested per plot (codebook)
		ear_plant = r1$EPP,                                          # ears / plants harvested (codebook)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis
		silking_days = r1$DYSK,                                      # days to 50% silking
		asi = r1$ASI,                                                # as reported; equals |DYSK - POLLEN| on 8 plots with negative difference
		plant_height = r1$PLHT,                                      # cm, to first tassel branch, mean of 10 plants (codebook)
		ear_height = r1$EHT,                                         # cm, to upper ear node, mean of 10 plants (codebook)
		root_lodging = r1$RL_PERC,                                   # % of harvested plants leaning > 30 degrees (RL / PL_HARV * 100)
		stalk_lodging = r1$SL_PERC,                                  # % of harvested plants broken at or below the ear (SL / PL_HARV * 100)
		husk = r1$HUSK,                                              # 1 = husks tight and extended beyond the ear tip, 9 = ear tips exposed (codebook)
		aspect = r1$PLASP,                                           # plant aspect, 1 = excellent, 9 = extremely poor phenotypic appeal (codebook); Striga-free trials only (paper)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		disease_incidence = 100 * r1$E_ROT / r1$E_HARV,              # % of harvested ears with rot (codebook: E_ROT, number of ears with rot)
		grain_moisture = r1$MOIST                                    # % at harvest (codebook)
	)
	# records whose 22 measured values all equal another plot's (same entry and site, other rep): copies; all blanked, as the original is unknown
	traits <- c("YIELD", "PLST", "POLLEN", "DYSK", "ASI", "PLHT", "EHT", "RL", "RL_PERC", "RL_TRANS", "SL", "SL_PERC", "SL_TRANS", "HUSK", "PLASP", "PL_HARV", "E_HARV", "EASP", "E_ROT", "MOIST", "FWT", "EPP")
	tkey <- apply(r1[, traits], 1, paste, collapse="_")
	copied <- duplicated(tkey) | duplicated(tkey, fromLast=TRUE)
	measured <- c("yield", "plant_density", "cob_density", "ear_plant", "anthesis_days", "silking_days", "asi", "plant_height", "ear_height", "root_lodging", "stalk_lodging", "husk", "aspect", "ear_aspect", "disease_incidence", "grain_moisture")
	d1[copied, measured] <- NA
	d1$root_lodging <- as.character(d1$root_lodging)                 # terminag type is character
	d1$stalk_lodging <- as.character(d1$stalk_lodging)
	d1$husk <- as.character(d1$husk)
	d1$disease_incidence <- as.character(d1$disease_incidence)
	d1$disease <- "ear rot"
	d1$treatment <- d1$variety
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                          # adjusted to 150 g/kg moisture (paper)
	d1$yield_isfresh <- FALSE
	d1$on_farm <- NA                                                 # not stated in the paper
	d1$is_survey <- FALSE
	d1$irrigated <- NA                                               # not stated in the paper
	d1$striga_trial <- TRUE                                          # non-infested environments of a Striga resistance study (paper)
	d1$striga_infected <- FALSE                                      # trials conducted under Striga-free conditions (paper)
	d1$plot_length <- 4                                              # paper
	d1$row_spacing <- 75                                             # 0.75 m between rows (paper)
	d1$plant_spacing <- 40                                           # 0.4 m within rows (paper)
	# paper: "60 kg/ha each of N, P and K at planting, topdressing with 60 kg/ha N at 4 WAP, with the exception of
	# Striga-free plots which received 30 kg/ha each of N, P and K as NPK 15-15-15 at 25 DAP": unclear which applies
	d1$N_fertilizer <- as.numeric(NA)
	d1$P_fertilizer <- as.numeric(NA)
	d1$K_fertilizer <- as.numeric(NA)
	d1$herbicide_used <- TRUE                                        # "herbicides supplemented with manual weeding" in the non-infested plots (paper)
	d1$weeding_done <- TRUE
	d1$weeding_method <- "manual"
	d1$harvest_date <- as.character(NA)                              # not reported

	## site coordinates and elevation from the paper (degrees and minutes); adm1, adm2 from GADM 4.1 for these points
	# Ina: paper gives 9 deg 30 min N, 2 deg 62 min E (invalid); OpenStreetMap point for Ina village (carobiner::geocode), inside Bembereke commune
	geo <- data.frame(
		location = c("Mokwa", "Abuja", "Ina"),
		country = c("Nigeria", "Nigeria", "Benin"),
		adm1 = c("Niger", "Federal Capital Territory", "Borgou"),
		adm2 = c("Mokwa", "Bwari", "Bembèrèkè"),
		longitude = c(5 + 4/60, 7 + 20/60, 2.7265),
		latitude = c(9 + 18/60, 9 + 16/60, 9.9668),
		elevation = c(457, 300, 119),                                # m (paper)
		geo_from_source = c(TRUE, TRUE, FALSE),
		geo_uncertainty = c(NA, NA, 5000),                           # Ina: research station near the village, location not given
		geo_source = c(NA, NA, "OpenStreetMap, Ina village")
	)

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	carobiner::write_files(path, meta, d)
}
