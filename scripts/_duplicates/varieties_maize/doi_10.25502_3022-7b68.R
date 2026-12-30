# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# All 648 records are also in doi:10.25502/8r04-qa29/d, with the same yields. That dataset has more trials.

## NOTES
# Paper: Badu-Apraku et al. 2020, Agronomy 10:1188, doi:10.3390/agronomy10081188; data = its 4 Striga-free environments.
# Companion of doi:10.25502/1sat-7451/d (Striga-infested trials of the same 54 hybrids); same mapping.
# 54 early hybrids of three breeding periods; 9 x 6 lattice, 3 reps; Abuja 2017 and 2018, Ina (Benin) 2017, Mokwa 2019.
# data_dictionary.csv is the codebook (copied from the infested set: lists Striga columns not in the data); used for comments only.
# Planting and harvest dates not reported (year only); on_farm and irrigated not stated; left NA.

## ISSUES
# Number of rows per plot not stated (4 m long, 0.75 m apart); plant and ear counts per plot not converted to per ha.
# Paper's fertilizer text contradicts itself (60-60-60 + 60 N, or 30-30-30 as NPK 15-15-15 at 25 DAP); fertilizer left NA.
# Paper analysis section says three Striga-free environments, but data and Tables 1-2 have four; data kept.
# Ina coordinates in the paper are invalid (2 deg 62 min E, 9 deg 30 min N); OpenStreetMap point used; elevation 119 m kept but doubtful.

## NOT PROCESSED
# FWT, MOIST (field weight of ears and harvest grain moisture per plot): yield is given in YIELD at 15% moisture.
# PLST, PL_HARV, E_HARV (counts per plot): plot area not stated, not converted to per ha. RL, SL: given as % in root_lodging and stalk_lodging.
# RL_TRANS, SL_TRANS: sqrt(x+1) transformations of the lodging percentages.
# ERA and YR_RATING: breeding period and rank of the development year, both derived from the second YEAR column.


carob_script <- function(path) {

"
Evaluation of early maize hybrids under Striga non-infested conditions in West Africa between 2017 and 2019

Stress Tolerant Maize for Africa for Improved Livelihoods
"

notes <- "
	duplicate_of: all 648 records are also in doi:10.25502/8r04-qa29/d, with the same yields. That dataset has more trials.
"

	uri <- "doi:10.25502/3022-7b68"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CSIR;INRAB",
		publication = "doi:10.3390/agronomy10081188",
		related_to = "overlaps:doi_10.25502_8r04-qa29_d",
		project = "Stress Tolerant Maize for Africa (STMA)",
		design = "9 x 6 lattice, 3 replicates; plots 4 m long, rows 0.75 m apart",
		data_type = "experiment",
		treatment_vars = "variety_pedigree",
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;ears_plant;disease_incidence",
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
	# location name from the LOC code (Abuja 2017 and 2018, Ina 2017, Mokwa 2019; paper)
	site <- c(ABUN="Abuja", INAUN="Ina", MOOPT="Mokwa")[r1$LOC]

	# pedigree without leading and trailing spaces, used as variety
	ped <- trimws(r1$PEDIGREE)

	# variety type from the pedigree (population x line = top cross)
	vtype <- ifelse(grepl("Pop", ped), "top-cross hybrid",
		ifelse(grepl("^\\(.*\\) x \\(", ped), "double-cross hybrid",
		ifelse(grepl("\\(", ped), "three-way cross hybrid", "single-cross hybrid")))

	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = paste(r1$TRIAL, r1$LOC, sep="_"),
		location = site,
		planting_date = as.character(r1$YEAR),                       # year only
		rep = as.integer(r1$REP),
		block_id = as.character(r1$BLOCK),
		plot_id = paste(r1$TRIAL, r1$LOC, r1$PLOT, sep="_"),
		variety_code = as.character(r1$ENTRY),                       # entry number (codebook: ENTRY, genotypes)
		#variety = ped,
		variety_pedigree = ped,
		variety_type = vtype,                                        # from the pedigree: population x line = top cross
		variety_release_year = as.integer(r1$YEAR.1),                # codebook: YEAR_DEV, year of development of the hybrids
		yield = r1$YIELD,                                            # kg/ha, from ear weight at 80% shelling, at 15% moisture (paper)
		ears_plant = r1$EPP,                                         # ears / plants harvested (codebook)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis
		silking_days = r1$DYSK,                                      # days to 50% silking
		asi = r1$ASI,                                                # anthesis-silking interval, days (codebook)
		plant_height = r1$PLHT,                                      # cm, to first tassel branch, mean of 10 plants (codebook)
		ear_height = r1$EHT,                                         # cm, to upper ear node, mean of 10 plants (codebook)
		root_lodging = as.character(r1$RL_PERC),                                   # % of harvested plants leaning > 30 degrees (codebook)
		stalk_lodging = as.character(r1$SL_PERC),                                  # % of harvested plants broken at or below the ear (codebook)
		husk = as.character(r1$HUSK),                                              # 1 = husks tight and extended beyond the ear tip, 9 = ear tips exposed (codebook)
		aspect = r1$PLASP,                                           # plant aspect, 1 = excellent, 9 = extremely poor phenotypic appeal (codebook); Striga-free trials only (paper)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		disease_incidence = as.character(100 * r1$E_ROT / r1$E_HARV) # % of harvested ears with rot (codebook: E_ROT, number of ears with rot)
	)
	
	d1$disease <- "ear rot"
	d1$treatment <- d1$variety_pedigree
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                          # adjusted to 150 g/kg moisture (paper)
	d1$on_farm <- NA                                                 # not stated in the paper
	d1$is_survey <- FALSE
	d1$irrigated <- NA                                               # not stated in the paper
	d1$striga_trial <- TRUE                                          # non-infested environments of a Striga resistance study (paper)
	d1$striga_infected <- FALSE                                      # trials conducted under Striga-free conditions (paper)
	d1$plot_length <- 4                                              # paper
	d1$row_spacing <- 75                                             # 0.75 m between rows (paper)
	d1$plant_spacing <- 40                                           # 0.4 m within rows (paper)
	# paper: "60 kg/ha each of N, P and K at planting, topdressing with 60 kg/ha N at 4 WAP, with the exception of
	# Striga-free plots which received 30 kg/ha each of N, P and K as NPK 15-15-15 at 25 DAP": contradictory, left NA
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

	# the same trials; found by location, year, variety, replicate and yield
	d$duplicate_of <- "doi_10.25502_8r04-qa29_d"

	carobiner::write_files(path, meta, d, notes=notes)
}
