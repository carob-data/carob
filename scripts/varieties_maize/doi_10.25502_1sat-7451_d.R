# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (found by search): Badu-Apraku et al. 2020, Agronomy 10:1188, doi:10.3390/agronomy10081188; data = its 7 Striga-infested environments.
# 54 early hybrids of three breeding periods; 9 x 6 lattice, 3 reps; Abuja and Mokwa 2017-2018, Mokwa 2019, Ina (Benin) and Nyankpala (Ghana) 2017.
# Striga damage ratings at 8 and 10 WAP are in the long table; the paper's Striga-free trials are not in this dataset.
# striga_infested_dictionary.csv is the codebook; used for comments only. Striga is treated as a weed (weed_severity, weed species).
# Fertilizer at about 21-24 DAP (paper); planting and harvest dates not reported (year only); on_farm and irrigated not stated.

## ISSUES
# Number of rows per plot not stated (4 m long, 0.75 m apart); plant, ear and Striga counts per plot not converted to per ha.
# Supplementary Table S1 pairs entries with other pedigrees than the data; data pedigrees used.
# Paper: 30 kg/ha "each of N, P and K", elements or oxides unclear; P and K left NA.
# Ina coordinates in the paper are invalid (2 deg 62 min E, 9 deg 30 min N); OpenStreetMap point used; elevation 119 m kept but doubtful.

## NOT PROCESSED
# FWT, MOIST (field weight of ears and harvest grain moisture per plot): yield is given in YIELD at 15% moisture.
# PLST, PL_HARV, E_HARV, CO1, CO2 (counts per plot): plot area not stated, not converted to per ha. RL, SL: given as % in root_lodging and stalk_lodging.
# RL_TRANS, SL_TRANS, STRC0_1, STRC0_2: transformations of lodging % (sqrt(x+1)) and Striga counts (ln(x+1)).
# ERA and Yr_rating: breeding period and rank of the development year, both derived from Year_Dev.
# Ethylene soil treatment 2 weeks before planting and infestation with ~5000 Striga seeds per hill (paper): no terminag term.


carob_script <- function(path) {

"
Evaluation of early maize hybrids under Striga infested conditions in West Africa between 2017 and 2019

Stress Tolerant Maize for Africa for Improved Livelihoods
"

notes <- "
	duplicate_of: all 1134 records are also in doi:10.25502/8r04-qa29/d, with the same yields. That dataset has more trials.
"

	uri <- "doi:10.25502/1sat-7451/d"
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
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;ear_aspect;ears_plant;disease_incidence;weed_severity",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-07",
		carob_completion = 95,
		carob_effort = 0.5,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "striga-infested_dataset.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; 7 environments (TRIAL x LOC), 54 entries x 3 reps each

	## d1: plots, from r1
	# location name from the LOC code (Ina and Nyankpala tested in 2017 only, paper)
	site <- c(AB_STR="Abuja", MO_STR="Mokwa", MOSTR="Mokwa", IA_STR="Ina", NY_STR="Nyankpala")[r1$LOC]

	# pedigree without leading and trailing spaces, used as variety
	ped <- trimws(r1$Pedigree)

	# variety type from the pedigree (population x line = top cross)
	vtype <- ifelse(grepl("Pop", ped), "top-cross hybrid",
		ifelse(grepl("^\\(.*\\) x \\(", ped), "double-cross hybrid",
		ifelse(grepl("\\(", ped), "three-way cross hybrid", "single-cross hybrid")))

	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = paste(r1$TRIAL, r1$LOC, sep="_"),
		location = site,
		planting_date = as.character(r1$YEAR),                       # year only; paper: June to October at Mokwa and Abuja
		rep = as.integer(r1$REP),
		block_id = as.character(r1$BLOCK),
		plot_id = paste(r1$TRIAL, r1$LOC, r1$PLOT, sep="_"),
		variety_code = as.character(r1$ENTRY),                       # entry number (codebook: ENTRY, genotypes)
		#variety = ped,
		variety_pedigree = ped,
		variety_type = vtype,                                        # from the pedigree: population x line = top cross
		variety_release_year = as.integer(r1$Year_Dev),              # codebook: year of development of the hybrids
		yield = r1$YIELD,                                            # kg/ha, from ear weight at 80% shelling, at 15% moisture (paper)
		ears_plant = r1$EPP,                                         # ears / plants harvested (codebook)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis
		silking_days = r1$DYSK,                                      # days to 50% silking
		asi = r1$ASI,                                                # anthesis-silking interval, days (codebook)
		plant_height = r1$PLHT,                                      # cm, to first tassel branch, mean of 10 plants (codebook)
		ear_height = r1$EHT,                                         # cm, to upper ear node, mean of 10 plants (codebook)
		root_lodging = r1$RL_PERC,                                   # % of harvested plants leaning > 30 degrees (codebook)
		stalk_lodging = r1$SLPERCT,                                  # % of harvested plants broken at or below the ear (codebook)
		husk = r1$HUSK,                                              # 1 = husks tight and extended beyond the ear tip, 9 = ear tips exposed (codebook)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		disease_incidence = 100 * r1$E_ROT / r1$E_HARV               # % of harvested ears with rot (codebook: E_ROT, number of ears with rot)
	)
	d1$root_lodging <- as.character(d1$root_lodging)                 # terminag type is character
	d1$stalk_lodging <- as.character(d1$stalk_lodging)
	d1$husk <- as.character(d1$husk)
	d1$disease_incidence <- as.character(d1$disease_incidence)
	d1$disease <- "ear rot"
	d1$treatment <- d1$variety_pedigree
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                          # adjusted to 150 g/kg moisture (paper)
	d1$on_farm <- NA                                                 # not stated in the paper
	d1$is_survey <- FALSE
	d1$irrigated <- NA                                               # not stated in the paper
	d1$striga_trial <- TRUE
	d1$striga_infected <- TRUE                                       # all plots artificially infested with S. hermonthica (paper)
	d1$stress <- "striga"
	d1$plot_length <- 4                                              # paper
	d1$row_spacing <- 75                                             # 0.75 m between rows (paper)
	d1$plant_spacing <- 40                                           # 0.4 m within rows (paper)
	d1$N_fertilizer <- 30                                            # 30 kg/ha each of N, P and K at about 21-24 DAP (paper)
	d1$P_fertilizer <- as.numeric(NA)                                # paper does not say whether P and K are elements or oxides
	d1$K_fertilizer <- as.numeric(NA)
	d1$weeding_done <- TRUE                                          # weeds other than Striga controlled manually (paper)
	d1$weeding_method <- "manual"
	d1$harvest_date <- as.character(NA)                              # not reported

	## site coordinates and elevation from the paper (degrees and minutes); adm1, adm2 from GADM 4.1 for these points
	# Ina: paper gives 9 deg 30 min N, 2 deg 62 min E (invalid); OpenStreetMap point for Ina village (carobiner::geocode), inside Bembereke commune
	geo <- data.frame(
		location = c("Mokwa", "Abuja", "Nyankpala", "Ina"),
		country = c("Nigeria", "Nigeria", "Ghana", "Benin"),
		adm1 = c("Niger", "Federal Capital Territory", "Northern", "Borgou"),
		adm2 = c("Mokwa", "Bwari", "Tolon", "Bembèrèkè"),
		longitude = c(5 + 4/60, 7 + 20/60, -(58/60), 2.7265),
		latitude = c(9 + 18/60, 9 + 16/60, 9 + 25/60, 9.9668),
		elevation = c(457, 300, 183, 119),                           # m (paper)
		geo_from_source = c(TRUE, TRUE, TRUE, FALSE),
		geo_uncertainty = c(NA, NA, NA, 5000),                       # Ina: research station near the village, location not given
		geo_source = c(NA, NA, NA, "OpenStreetMap, Ina village")
	)

	## d1long: Striga observations per plot at 8 and 10 WAP, from r1
	d1long <- data.frame(
		record_id = rep(r1$ID, 2),
		DAP = rep(c(56L, 70L), each=nrow(r1)),                      # 8 and 10 weeks after planting
		weed_species = "Striga hermonthica",
		weed_severity = as.character(c(r1$RAT1, r1$RAT2)),           # damage rating: 1 = no damage, 9 = severe damage or death (paper)
		severity_scale = "1-9"
	)

	# keep ratings that were recorded
	d1long <- d1long[!is.na(d1long$weed_severity), ]

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	long <- d1long

	# the same trials; found by location, year, variety, replicate and yield
	d$duplicate_of <- "doi_10.25502_8r04-qa29_d"

	carobiner::write_files(path, meta, d, long=long, notes=notes)
}
