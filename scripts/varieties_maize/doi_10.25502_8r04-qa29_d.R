# R script for "carob"
# license: GPL (>=3)

## NOTES
# Papers (found by search): Badu-Apraku et al. 2022, Plants, doi:10.3390/plants11091208 (low/high N); Badu-Apraku et al. 2020, Agronomy, doi:10.3390/agronomy10081188 (Striga, Striga-free).
# 54 early hybrids of three breeding periods, 6 x 9 lattice, 3 reps; 35 environments, 2017-2019, Nigeria, Ghana, Benin.
# Drought (IKDS) and most optimal trials are in no paper found; only the data and codebook describe them. Striga damage ratings are in the long table.
# Soil type, N and C given once per site (Plants 2022), year not stated; applied to all low/high N years.
# Planting and harvest dates not reported (year only); irrigated not stated, left NA.

## ISSUES
# Site codes AN (Angaradebou), EJ (Ejura), ZA (Zaria), IK (Ikenne), IA (Ina) inferred, not documented; MX unknown, location and coordinates NA.
# IKDS taken as Ikenne managed drought from the code and the dataset keywords; season, irrigation and dates not stated.
# Paper has 5 high-N environments; data have 6 (Ejura 2017 not in the paper). EJHN kept, stress and N_fert_level NA.
# Low N: "N applied to bring available N to 30 (low) or 60 kg/ha (high)" + 60 kg/ha top-dressed: applied N unknown; N_fertilizer NA.
# P and K "60 kg/ha" as SSP (P2O5) and muriate of potash (K2O): product or oxide unclear; P and K left NA.
# Striga and Striga-free trials (Agronomy 2020): plots 4 m long, number of rows not stated; per-ha counts not computed.
# Plot size given only for the low/high N trials (2 rows x 5 m); lodging and ear rot counts of other trials not converted.

## NEW VARIABLES
# stay_green: stay-green score, 1 = < 10% leaf area dead, 9 = > 80% dead
# rotten_cob_density: ears with rot, cobs/ha
# root_lodged_density: root-lodged plants, plants/ha
# stalk_lodged_density: stalk-lodged plants, plants/ha

## NOT PROCESSED
# Period: breeding period (1-3), derived from Dev_Year (variety_release_year).
# ENV: environment number within each file; follows from LOC and YEAR.
# CO1, CO2 (emerged Striga plants per plot): plot area of the Striga trials not stated, not converted to per ha. STRC0_1, STRC0_2: transformed counts.
# RL, SL, E_ROT (counts per plot) of trials without stated plot size: no per-plot variables.
# Planned density of 66,000 plants/ha (Plants 2022): target after thinning, not a count.
# Mokwa soil P "0.48%" (Plants 2022): unit unclear.
# data_dictionary.csv: codebook; used for comments only.


carob_script <- function(path) {

"
Genetic Gains in Grain Yield of Early-maturing Maize Hybrids under Contrasting Environments

Stress Tolerant Maize for Africa for Improved Livelihoods
"

notes <- "
	duplicate_in: the seven trials under Striga (1134 records) are also in doi:10.25502/1sat-7451/d, with the same yields.
	duplicate_in: four trials (648 records) are also in doi:10.25502/3022-7b68, with the same yields.
"

	uri <- "doi:10.25502/8r04-qa29/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.3390/plants11091208;doi:10.3390/agronomy10081188",
		related_to = "overlaps:doi_10.25502_1sat-7451_d;overlaps:doi_10.25502_3022-7b68",
		project = "Stress Tolerant Maize for Africa (STMA)",
		design = "6 x 9 lattice, 3 replicates",
		data_type = "experiment",
		treatment_vars = "variety;N_fert_level",
		response_vars = "yield;weed_severity;anthesis_days;silking_days;asi;plant_height;ear_height;husk;aspect;ear_aspect;ears_plant;stay_green;rotten_cob_density;root_lodged_density;stalk_lodged_density",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-08",
		carob_completion = 90,
		carob_effort = 0.3,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "genetic-gains-in-grain-yield-early-maturing-maize-hybrids.csv"]
	f2 <- ff[basename(ff) == "genetic-gains-in-early-maturing-maize-hybrids-optimum-env.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; Striga-infested, low N and drought (IKDS) trials, 14 environments
	r2 <- read.csv(f2, na.strings="")    # one row per plot; optimal, high N and Striga-free trials, 21 environments (+1 IFE_HN 2017 label)

	# location and research condition for each LOC code (codebook: "condition in which the experiment was conducted"); codes partly inferred
	# STR = Striga-infested, UN = Striga-free (Agronomy 2020), LN/HN = low/high N, DS = drought, OPT = optimal
	sites <- data.frame(
		LOC = c("AB_STR", "IA_STR", "MO_STR", "MOSTR", "NY_STR", "IFE_LN", "IFELN", "MOLN", "IKDS", "ABOPT", "ANOPT", "BGOPT", "EJHN", "IFE_HN", "IFEHN", "IKOPT", "INAOPT", "INAUN", "MOHN", "MOOPT", "MXOPT", "NYOPT", "ZAOPT"),
		location = c("Abuja", "Ina", "Mokwa", "Mokwa", "Nyankpala", "Ile-Ife", "Ile-Ife", "Mokwa", "Ikenne", "Abuja", "Angaradebou", "Bagauda", "Ejura", "Ile-Ife", "Ile-Ife", "Ikenne", "Ina", "Ina", "Mokwa", "Mokwa", NA, "Nyankpala", "Zaria"),
		condition = c("STR", "STR", "STR", "STR", "STR", "LN", "LN", "LN", "DS", "OPT", "OPT", "OPT", "HN", "HN", "HN", "OPT", "OPT", "UN", "HN", "OPT", "OPT", "OPT", "OPT")
	)

	## d1: Striga, low N and drought trials, from r1
	# location and condition of each r1 row
	s1 <- sites[match(r1$LOC, sites$LOC), ]

	d1 <- data.frame(
		record_id = as.integer(r1$ID),
		LOC = r1$LOC,
		condition = s1$condition,
		location = s1$location,
		planting_date = as.character(r1$YEAR),                       # year only (codebook: YEAR, 2017 to 2019)
		rep = as.integer(r1$Rep),
		block_id = as.character(r1$Block),
		plot = r1$PLOT,
		variety_code = as.character(r1$Entry),                       # entry number (codebook: ENTRY, genotypes)
		variety = trimws(r1$Pedigree),
		variety_release_year = as.integer(r1$Dev_Year),              # codebook: year in which the hybrids were developed
		yield = r1$YIELD,                                            # kg/ha (codebook)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis
		silking_days = r1$DYSK,                                      # days to 50% silk
		asi = r1$ASI,                                                # anthesis-silking interval, days (codebook)
		plant_height = r1$PLHT,                                      # cm, soil to first tassel branch (Plants 2022)
		ear_height = r1$EHT,                                         # cm, soil to upper ear node (Plants 2022)
		RL = r1$RL,                                                  # plants per plot leaning > 30 degrees (Plants 2022)
		SL = r1$SL,                                                  # plants per plot broken at or below the upper ear node (Plants 2022)
		E_ROT = r1$E_ROT,                                            # ears with rot per plot
		husk = as.character(r1$HUSK),                                # 1 = long, tight husks covering the tip, 9 = exposed tips (Plants 2022)
		aspect = r1$PLASP,                                           # plant aspect, 1 = excellent, 9 = very poor overall appeal (Plants 2022)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		stay_green = r1$STGR,                                        # 1 = < 10% of leaf area dead, 9 = > 80% dead (Plants 2022)
		ears_plant = r1$EPP                                          # ears / plants per plot (codebook)
	)

	## d1long: Striga damage ratings at 8 and 10 WAP, from r1 (Striga trials only)
	d1long <- data.frame(
		record_id = rep(as.integer(r1$ID), 2),
		DAP = rep(c(56L, 70L), each=nrow(r1)),                      # 8 and 10 weeks after planting (codebook)
		weed_species = "Striga hermonthica",
		weed_severity = as.character(c(r1$RAT1, r1$RAT2)),          # 1 = no damage, 9 = severe damage or death of the maize plant (Agronomy 2020)
		severity_scale = "1-9"
	)

	# keep ratings that were recorded
	d1long <- d1long[!is.na(d1long$weed_severity), ]

	## d2: optimal, high N and Striga-free trials, from r2
	# location and condition of each r2 row
	s2 <- sites[match(r2$LOC, sites$LOC), ]

	d2 <- data.frame(
		record_id = as.integer(r2$ID + 10000),                       # ID restarts at 1 in each file
		LOC = r2$LOC,
		condition = s2$condition,
		location = s2$location,
		planting_date = as.character(r2$YEAR),                       # year only
		rep = as.integer(r2$Rep),
		block_id = as.character(r2$Block),
		plot = r2$PLOT,
		variety_code = as.character(r2$Entry),
		variety = trimws(r2$Pedigree),
		variety_release_year = as.integer(r2$Dev_Year),
		yield = r2$YIELD,
		anthesis_days = r2$POLLEN,
		silking_days = r2$DYSK,
		asi = r2$ASI,
		plant_height = r2$PLHT,
		ear_height = r2$EHT,
		RL = r2$RL,
		SL = r2$SL,
		E_ROT = r2$E_ROT,
		husk = as.character(r2$HUSK),
		aspect = r2$PLASP,                                           # not recorded at MXOPT
		ear_aspect = r2$EASP,
		ears_plant = r2$EPP
	)

	d <- carobiner::bindr(d1, d2)
	d$trial_id <- paste(sub("_", "", d$LOC), substr(d$planting_date, 1, 4), sep="_")    # IFE_HN / IFEHN, IFE_LN / IFELN and MO_STR / MOSTR are one site and condition
	d$plot_id <- paste(d$trial_id, d$plot, sep="_")

	# variety type from the pedigree (population x line = top cross)
	vtype <- ifelse(grepl("Pop", d$variety), "top-cross hybrid",
		ifelse(grepl("^\\(.*\\) x \\(", d$variety), "double-cross hybrid",
		ifelse(grepl("\\(", d$variety), "three-way cross hybrid", "single-cross hybrid")))
	d$variety_type <- vtype                                          # from the pedigree: population x line = top cross
	d$variety_pedigree <- d$variety
	d$treatment <- d$variety
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$on_farm <- FALSE                                               # research stations
	d$is_survey <- FALSE
	d$irrigated <- NA                                                # not stated
	d$harvest_date <- as.character(NA)                               # not reported
	d$N_fertilizer <- as.numeric(NA)                                 # applied N depends on soil N (Plants 2022); not reported elsewhere
	d$P_fertilizer <- as.numeric(NA)
	d$K_fertilizer <- as.numeric(NA)
	d$yield_moisture <- as.numeric(NA)                               # not reported for the drought and optimal trials

	## management of the low and high N trials at Ile-Ife and Mokwa, from Plants 2022
	# TRUE for low N trials, high N trials at Ile-Ife and Mokwa (Ejura HN is not in the paper), and both together
	ln <- d$condition == "LN"
	hn <- d$condition == "HN" & d$location %in% c("Ile-Ife", "Mokwa")
	nt <- ln | hn

	d$stress <- as.character(NA)
	d$stress[ln] <- "nitrogen deficiency"                            # N depleted by continuous maize and stover removal (Plants 2022)
	d$stress[d$condition == "DS"] <- "drought"                       # IKDS: drought at Ikenne, inferred from the code (codebook gives none)
	d$N_fert_level <- as.character(NA)
	d$N_fert_level[ln] <- "low"                                     # managed to 30 kg/ha available N (Plants 2022)
	d$N_fert_level[hn] <- "high"                                    # managed to 120 kg/ha available N (Plants 2022)
	d$yield_moisture[nt] <- 15                                       # from ear weight at 80% shelling, adjusted to 15% moisture (Plants 2022)
	d$fertilizer_type <- as.character(NA)
	d$fertilizer_dap <- as.character(NA)
	d$plot_length <- as.numeric(NA)
	d$plot_width <- as.numeric(NA)
	d$plot_area <- as.numeric(NA)
	d$row_spacing <- as.numeric(NA)
	d$plant_spacing <- as.numeric(NA)
	d$seed_density <- as.numeric(NA)
	d$fertilizer_type[nt] <- "SSP;KCl"                               # single superphosphate and muriate of potash (Plants 2022); N product not named
	d$fertilizer_dap[ln] <- "14"                                     # N at 2 WAP "when necessary"; timing of P and K not given
	d$fertilizer_dap[hn] <- "14;28"                                  # plus 60 kg N/ha top-dressed at 4 WAP
	d$plot_length[nt] <- 5                                           # two 5 m rows, 0.75 m apart (Plants 2022)
	d$plot_width[nt] <- 1.5
	d$plot_area[nt] <- 7.5                                           # m2
	d$row_spacing[nt] <- 75                                          # cm
	d$plant_spacing[nt] <- 40                                        # cm
	d$seed_density[nt] <- 3 / (0.75 * 0.4) * 10000                   # 3 seeds per hill, thinned to 2 at 2 WAP (Plants 2022)

	# TRUE for the N trials at Ile-Ife and at Mokwa, for the soil data of each site
	ife <- nt & d$location == "Ile-Ife"
	mok <- nt & d$location == "Mokwa"
	d$soil_type <- as.character(NA)
	d$soil_type[ife] <- "Alfisol"                                    # Plants 2022; soil values given once per site, year not stated
	d$soil_type[mok] <- "Luvisol"
	d$soil_N_total <- as.numeric(NA)
	d$soil_N_total[ife] <- 840                                       # 0.084% organic N
	d$soil_N_total[mok] <- 350                                       # 0.035% organic N
	d$soil_SOC <- as.numeric(NA)
	d$soil_SOC[mok] <- 0.27                                          # % organic C

	## management of the Striga and Striga-free trials, from Agronomy 2020
	# TRUE for Striga-infested trials, and for the Striga-free trials of the same study (Abuja 2017-2018, Ina 2017, Mokwa 2019)
	str <- d$condition == "STR"
	sf <- d$condition == "UN" | (d$LOC == "ABOPT" & d$planting_date %in% c("2017", "2018")) | d$LOC == "MOOPT"

	d$striga_trial <- NA
	d$striga_trial[str | sf] <- TRUE
	d$striga_infected <- NA
	d$striga_infected[str] <- TRUE                                   # artificially infested with S. hermonthica seed (Agronomy 2020)
	d$striga_infected[sf] <- FALSE
	d$stress[str] <- "striga"
	d$N_fertilizer[str] <- 30                                        # 30 kg/ha each of N, P and K at about 21-24 DAP (Agronomy 2020)
	d$yield_moisture[str | sf] <- 15                                 # 80% shelling, adjusted to 15% moisture (Agronomy 2020)
	d$plot_length[str | sf] <- 4                                     # 4 m long, 0.75 m between and 0.4 m within rows (Agronomy 2020)
	d$row_spacing[str | sf] <- 75
	d$plant_spacing[str | sf] <- 40
	d$weeding_done <- NA
	d$weeding_done[str] <- TRUE                                      # weeds other than Striga controlled manually (Agronomy 2020)
	d$weeding_method <- NA
	d$weeding_method[str] <- "manual"

	d$rotten_cob_density <- d$E_ROT / d$plot_area * 10000           # ears/ha; NA where plot size is not stated
	d$root_lodged_density <- d$RL / d$plot_area * 10000              # plants/ha
	d$stalk_lodged_density <- d$SL / d$plot_area * 10000             # plants/ha
	d$LOC <- NULL
	d$condition <- NULL
	d$plot <- NULL
	d$RL <- NULL
	d$SL <- NULL
	d$E_ROT <- NULL

	## site coordinates. Abuja, Mokwa, Nyankpala: Agronomy 2020; Ile-Ife: Plants 2022 (degrees and minutes).
	# Bagauda: Badu-Apraku & Akinwale 2019 (doi:10.1556/0806.47.2019.25); Ina, Ikenne, Zaria, Ejura, Angaradebou: OpenStreetMap town points (carobiner::geocode).
	# adm2 of Abuja, Mokwa, Nyankpala, Ina and Bagauda from GADM checks of the same points in other carob scripts; others not checked (GADM server down)
	geo <- data.frame(
		location = c("Abuja", "Mokwa", "Nyankpala", "Ile-Ife", "Bagauda", "Ina", "Ikenne", "Zaria", "Ejura", "Angaradebou"),
		country = c("Nigeria", "Nigeria", "Ghana", "Nigeria", "Nigeria", "Benin", "Nigeria", "Nigeria", "Ghana", "Benin"),
		adm1 = c("Federal Capital Territory", "Niger", "Northern", "Osun", "Kano", "Borgou", "Ogun", "Kaduna", "Ashanti", "Alibori"),
		adm2 = c("Bwari", "Mokwa", "Tolon", NA, "Tofa", "Bembèrèkè", NA, NA, NA, NA),
		longitude = c(7 + 20/60, 5 + 4/60, -(58/60), 4 + 32/60, 8 + 22/60, 2.7265, 3.6977, 7.6519, -1.3995, 3.0413),
		latitude = c(9 + 16/60, 9 + 18/60, 9 + 25/60, 7 + 28/60, 12, 9.9668, 6.9011, 11.0248, 7.3857, 11.3228),
		elevation = c(300, 457, 183, 280, 580, NA, NA, NA, NA, NA),
		geo_from_source = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
		geo_uncertainty = c(NA, NA, NA, NA, 1000, 5000, 5000, 15000, 5000, 5000),    # town points; Zaria: station may be at Samaru, about 15 km away
		geo_source = c(NA, NA, NA, NA, "Badu-Apraku & Akinwale 2019, Bagauda", rep("OpenStreetMap town point", 5))
	)

	d <- merge(d, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	long <- d1long

	# the trials under Striga are also in 1sat-7451, and four of the other trials in 3022-7b68
	d$duplicate_in <- NA
	d$duplicate_in[d$trial_id %in% c("ABSTR_2017", "MOSTR_2017", "IASTR_2017", "NYSTR_2017", "ABSTR_2018", "MOSTR_2018", "MOSTR_2019")] <- "doi_10.25502_1sat-7451_d"
	d$duplicate_in[d$trial_id %in% c("INAUN_2017", "ABOPT_2018", "MOOPT_2019", "ABOPT_2017")] <- "doi_10.25502_3022-7b68"

	carobiner::write_files(path, meta, d, long=long, notes=notes)                  # warning "1:seq_along(publications)" comes from carobiner check_pubs with two publications
}
