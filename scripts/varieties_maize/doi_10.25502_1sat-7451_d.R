# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (found by search): Badu-Apraku et al. 2020, Agronomy 10:1188, doi:10.3390/agronomy10081188; data = its 7 Striga-infested environments.
# 54 early hybrids of three breeding periods; 9 x 6 lattice, 3 reps; Abuja and Mokwa 2017-2018, Mokwa 2019, Ina (Benin) and Nyankpala (Ghana) 2017.
# Striga ratings and counts at 8 and 10 WAP are in the long table; the paper's Striga-free trials are not in this dataset.
# striga_infested_dictionary.csv is the codebook; used for comments only.

## ISSUES
# 110 records in 53 groups (same entry, other site or rep) have all 27 traits identical: copies; 95 set NA, rows kept (Abuja 2017 kept).
# Striga treated as a weed throughout: counts as weed_density, damage ratings (1-9) as weed_severity.
# Number of rows per plot not stated; per-ha values assume 2 rows x 4 m x 0.75 m (6 m2). Check.
# YIELD/FWT factor differs by site (Abuja 2017 x1.3, Ina x2 of the others): harvest area or computation differs; kept.
# Paper's period 2 and 3 yield means equal the data's ERA 3 and 2 means (swapped); data kept.
# Supplementary Table S1 pairs entries with other pedigrees than the data; data pedigrees used.
# Abuja 2017: Striga count at 10 WAP equals 8 WAP on 70% of plots; counts drop from 8 to 10 WAP on 273 plots. Kept.
# Likely data errors, kept as reported: ear aspect 16 (1-9 scale), grain moisture 0, ASI sign lost on 12 plots.
# Paper: 30 kg/ha "each of N, P and K", elements or oxides unclear; P and K left NA.
# Ina coordinates in the paper are invalid (2 deg 62 min E, 9 deg 30 min N); OpenStreetMap point used; elevation 119 m kept but doubtful.
# Planting and harvest dates not reported (year only); on_farm and irrigated not stated; left NA.

## NEW VARIABLES
# variety_development_year: year the hybrid was developed (checked: variety_release_year = release, not development)
# ear_plant: ears per plant (ears / plants harvested), ratio (checked: cob_density = per ha; ear_aspect)
# grain_moisture: grain moisture at harvest, % (checked: yield_moisture = moisture of the reported yield, storage_moisture)

## NOT PROCESSED
# FWT (field weight of ears per plot): used to compute YIELD (80% shelling, 15% moisture; paper).
# PL_HARV, RL, SL (counts per plot): recoverable from cob_density / ear_plant and the lodging percentages.
# RL_TRANS, SL_TRANS, STRC0_1, STRC0_2: transformations of lodging % (sqrt(x+1)) and Striga counts (ln(x+1)).
# ERA and Yr_rating: breeding period and rank of the development year, both derived from Year_Dev.
# Ethylene soil treatment 2 weeks before planting and infestation with ~5000 Striga seeds per hill (paper): no terminag term (checked: striga_infected, land_prep_method).


carob_script <- function(path) {

"
Evaluation of early maize hybrids under Striga infested conditions in West Africa between 2017 and 2019

Stress Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/1sat-7451/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CSIR;INRAB",
		publication = "doi:10.3390/agronomy10081188",
		project = "Stress Tolerant Maize for Africa (STMA)",
		design = "9 x 6 lattice, 3 replicates; plots 4 m long, rows 0.75 m apart",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;ear_aspect;ear_plant;cob_density;plant_density;disease_incidence;weed_severity;weed_density",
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
	site <- c(AB_STR="Abuja", MO_STR="Mokwa", MOSTR="Mokwa", IA_STR="Ina", NY_STR="Nyankpala")[r1$LOC]   # Ina and Nyankpala tested in 2017 only (paper)
	ped <- trimws(r1$Pedigree)
	vtype <- ifelse(grepl("Pop", ped), "top-cross hybrid",
		ifelse(grepl("^\\(.*\\) x \\(", ped), "double-cross hybrid",
		ifelse(grepl("\\(", ped), "three-way cross hybrid", "single-cross hybrid")))
	parea <- 2 * 4 * 0.75                                            # m2; 4 m rows 0.75 m apart (paper); 2 rows assumed: max stand 44-45 = 2 rows x 11 hills x 2 plants
	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = paste(r1$TRIAL, r1$LOC, sep="_"),
		location = site,
		planting_date = as.character(r1$YEAR),                       # year only; paper: June to October at Mokwa and Abuja
		rep = as.integer(r1$REP),
		block_id = as.character(r1$BLOCK),
		plot_id = paste(r1$TRIAL, r1$LOC, r1$PLOT, sep="_"),
		variety_code = as.character(r1$ENTRY),                       # entry number (codebook: ENTRY, genotypes)
		variety = ped,
		variety_pedigree = ped,
		variety_type = vtype,                                        # from the pedigree: population x line = top cross
		variety_development_year = as.integer(r1$Year_Dev),          # codebook: year of development of the hybrids
		yield = r1$YIELD,                                            # kg/ha, from ear weight at 80% shelling, at 15% moisture (paper)
		plant_density = r1$PLST / parea * 10000,                     # plant stand per plot (codebook)
		cob_density = r1$E_HARV / parea * 10000,                     # ears harvested per plot (codebook)
		ear_plant = r1$EPP,                                          # ears / plants harvested (codebook)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis
		silking_days = r1$DYSK,                                      # days to 50% silking
		asi = r1$ASI,                                                # as reported; equals |DYSK - POLLEN| on 12 plots with negative difference
		plant_height = r1$PLHT,                                      # cm, to first tassel branch, mean of 10 plants (codebook)
		ear_height = r1$EHT,                                         # cm, to upper ear node, mean of 10 plants (codebook)
		root_lodging = r1$RL_PERC,                                   # % of harvested plants leaning > 30 degrees (RL / PL_HARV * 100)
		stalk_lodging = r1$SLPERCT,                                  # % of harvested plants broken at or below the ear (SL / PL_HARV * 100)
		husk = r1$HUSK,                                              # 1 = husks tight and extended beyond the ear tip, 9 = ear tips exposed (codebook)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		disease_incidence = 100 * r1$E_ROT / r1$E_HARV,              # % of harvested ears with rot (codebook: E_ROT, number of ears with rot)
		grain_moisture = r1$MOIST                                    # % at harvest (codebook)
	)
	# records whose 27 measured values all equal another plot's (other site or rep): copies.
	# Abuja 2017 records kept: their copies in Ina 2017 have the Abuja YIELD/FWT factor (0.196, Ina otherwise 0.303)
	traits <- c("YIELD", "PLST", "POLLEN", "DYSK", "ASI", "PLHT", "EHT", "RL", "RL_PERC", "RL_TRANS", "SL", "SLPERCT", "SL_TRANS", "HUSK", "PL_HARV", "E_HARV", "EASP", "E_ROT", "FWT", "MOIST", "RAT1", "RAT2", "CO1", "STRC0_1", "CO2", "STRC0_2", "EPP")
	tkey <- apply(r1[, traits], 1, paste, collapse="_")
	copied <- (duplicated(tkey) | duplicated(tkey, fromLast=TRUE)) & r1$ENV != 1
	measured <- c("yield", "plant_density", "cob_density", "ear_plant", "anthesis_days", "silking_days", "asi", "plant_height", "ear_height", "root_lodging", "stalk_lodging", "husk", "ear_aspect", "disease_incidence", "grain_moisture")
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
	d1$striga_trial <- TRUE
	d1$striga_infected <- TRUE                                       # all plots artificially infested with S. hermonthica (paper)
	d1$stress <- "striga"
	d1$plot_length <- 4                                              # paper
	d1$row_spacing <- 75                                             # 0.75 m between rows (paper)
	d1$plant_spacing <- 40                                           # 0.4 m within rows (paper)
	d1$N_fertilizer <- 30                                            # 30 kg/ha each of N, P and K at about 21-24 DAP (paper)
	d1$P_fertilizer <- as.numeric(NA)                                # paper does not say whether P and K are elements or oxides
	d1$K_fertilizer <- as.numeric(NA)
	d1$fertilizer_dap <- "21-24"                                     # "about 21 to 24 days after planting" (paper)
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
		weed_density = c(r1$CO1, r1$CO2) / parea * 10000,            # emerged Striga plants per plot (codebook) -> plants/ha
		weed_severity = as.character(c(r1$RAT1, r1$RAT2)),           # damage rating: 1 = no damage, 9 = severe damage or death (paper)
		severity_scale = "1-9"
	)
	d1long <- d1long[!rep(copied, 2), ]                              # copied records (see d1) dropped

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	long <- d1long
	carobiner::write_files(path, meta, d, long=long)
}
