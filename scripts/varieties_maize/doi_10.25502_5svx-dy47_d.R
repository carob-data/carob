# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (found by search; data statement cites the IITA CKAN repository): Bhadmus et al. 2021, Plants, doi:10.3390/plants10122596.
# 96 NC II single crosses (24 early white QPM inbreds, 6 sets) + 4 hybrid checks; 10 x 10 lattice, 2 reps; 3 files = 7 trials.
# Low N (Mokwa 2019-2020), combined drought and heat stress (CDHS, Kadawa dry seasons 2020-2021), optimal (Mokwa 2019-2020, Kadawa 2020).
# data_dictionary.csv is the codebook (names differ slightly from the data); used for comments only.

## ISSUES
# 29 entries have all traits identical in rep 1 and rep 2 (20 Kadawa CDHS 2020, 8 Kadawa optimal, 1 Mokwa optimal 2019): all 58 records set NA, rows kept.
# YIELD is computed per 2.55 m2 (recomputed from GWT/FWT); paper gives 3 m x 0.75 m plots (2.25 m2). Kept as reported; counts per ha use 2.25 m2.
# Optimal YIELD is from ear field weight (FWT) at an assumed 80% shelling, not shelled grain; kept.
# Data errors set NA: yield 50104 kg/ha (FWT 15 kg), plant height 1333 cm, plant stand 0 with 5 plants harvested, 0 yield with 13 ears.
# Days to silking < days to anthesis on 156 plots; ASI is |DYSK - POLLEN|. Kept as labelled.
# Tassel blast and leaf firing are 0-2 in the data; paper describes a 1-9 scale. Kept as reported.
# Entry 50, Kadawa CDHS 2020: both plots have no data except tassel blast 0; rows kept.
# Kadawa optimal 2020 ("rainy season", paper): 67 d to anthesis and 92 cm plants, much like the dry-season CDHS trials. Check season.
# Low N: "60 kg/ha each of single superphosphate (P2O5) and muriate of potash (K2O)": product or oxide unclear; P and K left NA.
# Optimal basal fertilizer (30 N, 60 P2O5, 60 K2O) product not named; fertilizer_type "unknown;urea".
# CDHS trials: fertilizer not reported; N, P, K left NA.
# Kadawa: paper gives 11 deg 45 N, 8 deg 45 E (about 35 km east of Kadawa); station coordinates from another paper used. adm2 not checked in GADM (server down).
# Planting and harvest dates not reported (year only); irrigation of the Kadawa optimal trial not stated, left NA.

## NEW VARIABLES
# ear_plant: ears per plant (ears / plants harvested), ratio (checked: cob_density = per ha; ear_aspect; tiller_number)
# grain_moisture: grain moisture at harvest, % (checked: yield_moisture = moisture of the reported yield; storage_moisture)
# stay_green: stay-green score at 70 DAP, 1 = all leaves green, 9 = all dead (checked: senescence, green, leaves, aspect)
# tassel_blast: tassel blast score during flowering (checked: tassel, blast, anthesis_days, disease_severity)
# leaf_firing: leaf firing score during flowering (checked: firing, leaf, leaves_*, drought_stress, stay green)

## NOT PROCESSED
# RLSTAT, SLSTAT: log10(count + 1) transformations of RL and SL.
# RL, SL, PHARV, E_ROT (counts per plot): recoverable from root_lodging, stalk_lodging, cob_density / ear_plant and disease_incidence.
# GWT, FWT (grain and ear weight per plot): used to compute YIELD.
# SET, FEMALE, MALE: follow from the pedigree (female_parent, male_parent).
# Daily Tmin/Tmax at Kadawa, Feb-Jun 2020 and 2021 (paper supplement Tables S2-S3): not in the dataset.
# Low-N and CDHS reaction (tolerant/susceptible) of the 24 parent inbreds (paper Table 6): traits of the parents, not of the hybrids.
# Herbicide rate 5 L/ha of product (paper): herbicide_amount is kg a.i./ha, concentrations not given.


carob_script <- function(path) {

"
Phenotypic data generated from QPM Hybrids evaluation under Low Soil Nitrogen and Combined heat and drought

Determine the gene action conditioning grain yield and other traits of the early maturing white QPM inbred lines under CDHS, low-N, and optimal environments and (ii) group the inbred lines into heterotic groups (iii) assess the performance of the inbred lines in hybrid combinations and identify high yielding and stable QPM hybrids across test environments.
"

	uri <- "doi:10.25502/5svx-dy47/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.3390/plants10122596",
		project = "Stress Tolerant Maize for Africa (STMA) Phase II",
		design = "10 x 10 lattice, 2 replicates; single-row plots 3 m x 0.75 m",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_density;cob_density;ear_plant;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;aspect;ear_aspect;disease_incidence;grain_moisture;stay_green;tassel_blast;leaf_firing",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-08",
		carob_completion = 95,
		carob_effort = 0.25,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "combined-heat-and-drought.csv"]
	f2 <- ff[basename(ff) == "low-nitrogen.csv"]
	f3 <- ff[basename(ff) == "optimal.csv"]

	r1 <- read.csv(f1, na.strings="")    # CDHS, Kadawa 2020 and 2021 dry seasons; one row per plot
	r2 <- read.csv(f2, na.strings="")    # low N, Mokwa 2019 and 2020; one row per plot
	r3 <- read.csv(f3, na.strings="")    # optimal; header of ENV and LOC swapped (ENV holds MKOP1, MKOP2, KDWOP; LOC holds 1-3)

	parea <- 3 * 0.75                                                # m2; single-row plots 3 m long, rows 0.75 m apart (paper)

	## d1: CDHS plots, from r1
	ped1 <- trimws(gsub(" +", " ", r1$PEDIGREE))                     # one pedigree has a double space
	d1 <- data.frame(
		trial_id = paste("Kadawa", r1$YEAR, "CDHS", sep="_"),
		location = "Kadawa",
		planting_date = as.character(r1$YEAR),                       # year only; 2020 and 2021 dry seasons (paper)
		season = "dry",
		rep = as.integer(r1$Rep),
		block_id = as.character(r1$Block),
		plot_id = paste("Kadawa", r1$YEAR, "CDHS", r1$Plot_no, sep="_"),
		variety_code = as.character(r1$Entry),                       # entry number (codebook)
		variety = ped1,
		yield = r1$YIELD,                                            # kg/ha; = GWT x (100 - MOIST) / 85 per 2.55 m2, i.e. at 15% moisture (recomputed)
		plant_density = r1$PLST / parea * 10000,                     # plant stand per plot (codebook) -> plants/ha
		cob_density = r1$E_HARV / parea * 10000,                     # ears harvested per plot (codebook) -> ears/ha
		ear_plant = r1$EPP,                                          # = E_HARV / PHARV
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis (paper)
		silking_days = r1$DYSK,                                      # days to 50% silking (paper)
		asi = r1$ASI,                                                # as reported; = |DYSK - POLLEN|
		plant_height = r1$PLHT,                                      # cm, base to first tassel branch (paper)
		ear_height = r1$EHT,                                         # cm, base to upper ear node (paper)
		root_lodging = r1$RL_PERC,                                   # % plants leaning > 30 degrees (= RL / PHARV * 100)
		stalk_lodging = r1$SLPERCT,                                  # % plants broken at or below the highest ear node (= SL / PHARV * 100)
		aspect = r1$PLASP,                                           # plant aspect: 1 = excellent, 9 = extremely poor phenotypic appeal (paper)
		ear_aspect = r1$EASP,                                        # 1 = large, uniform, clean, well-filled ears, 9 = totally unattractive (paper)
		disease_incidence = 100 * r1$E_ROT / r1$E_HARV,              # % of harvested ears with rot (paper); E_ROT is a count
		grain_moisture = r1$MOIST,                                   # % at harvest (codebook: moisture content)
		stay_green = r1$STGR,                                        # 1 = all leaves green, 9 = all dead, at 70 DAP (paper)
		tassel_blast = r1$TB,                                        # rated during flowering (paper; codebook TABLAST)
		leaf_firing = r1$LF                                          # rated during flowering (paper; codebook LEFFNG)
	)
	# records whose measured values all equal another plot's: copies (same entry, rep 1 = rep 2). Original cannot be told apart, so both set NA
	traits1 <- c("YIELD", "PLST", "POLLEN", "DYSK", "PLHT", "EHT", "RL", "SL", "PLASP", "PHARV", "E_HARV", "EASP", "E_ROT", "GWT", "MOIST", "STGR")
	key1 <- apply(round(r1[, traits1], 2), 1, paste, collapse="_")
	measured1 <- c("yield", "plant_density", "cob_density", "ear_plant", "anthesis_days", "silking_days", "asi", "plant_height", "ear_height", "root_lodging", "stalk_lodging", "aspect", "ear_aspect", "disease_incidence", "grain_moisture", "stay_green", "tassel_blast", "leaf_firing")
	copied1 <- (duplicated(key1) | duplicated(key1, fromLast=TRUE)) & !is.na(r1$YIELD)
	d1[copied1, measured1] <- NA
	d1$stress <- "drought;heat"                                      # drought at 33-45 C, Feb-June; 3 weeks of CDHS in April (paper)
	d1$irrigated <- TRUE                                             # irrigated twice a week for the first 28 days, then stored soil moisture only (paper)
	d1$irrigation_method <- "furrow"
	d1$irrigation_number <- 8L                                       # twice a week for 28 days
	d1$N_fertilizer <- as.numeric(NA)                                # not reported for the CDHS trials
	d1$P_fertilizer <- as.numeric(NA)
	d1$K_fertilizer <- as.numeric(NA)

	## d2: low-N plots, from r2
	ped2 <- trimws(gsub(" +", " ", r2$PEDIGREE))
	d2 <- data.frame(
		trial_id = paste("Mokwa", r2$YEAR, "lowN", sep="_"),
		location = "Mokwa",
		planting_date = as.character(r2$YEAR),                       # year only; rainy season, June to October (paper)
		season = "wet",
		rep = as.integer(r2$Rep),
		block_id = as.character(r2$Block),
		plot_id = paste("Mokwa", r2$YEAR, "lowN", r2$Plot_no, sep="_"),
		variety_code = as.character(r2$ENTRY),
		variety = ped2,
		yield = r2$YIELD,                                            # kg/ha; = GWT x (100 - MOIST) / 85 per 2.55 m2 (recomputed)
		plant_density = r2$PLST / parea * 10000,
		cob_density = r2$E_HARV / parea * 10000,
		ear_plant = r2$EPP,
		anthesis_days = r2$POLLEN,
		silking_days = r2$DYSK,
		asi = r2$ASI,
		plant_height = r2$PLHT,
		ear_height = r2$EHT,
		root_lodging = r2$RL_PERC,
		stalk_lodging = r2$SLPERCT,
		aspect = r2$PLASP,
		ear_aspect = r2$EASP,
		disease_incidence = 100 * r2$E_ROT / r2$E_HARV,
		grain_moisture = r2$MOIST,
		stay_green = r2$STGR
	)
	d2$stress <- "nitrogen deficiency"                               # field depleted of N by continuous maize without fertilizer and biomass removal (paper)
	d2$irrigated <- FALSE                                            # rainy season, June to October (paper)
	d2$N_fertilizer <- 30                                            # urea: 15 kg N/ha at 2 WAP + 15 kg N/ha at 4 WAP (paper)
	d2$N_splits <- 2L
	d2$P_fertilizer <- as.numeric(NA)                                # "60 kg/ha each of single superphosphate (P2O5) and muriate of potash (K2O)": product or oxide unclear
	d2$K_fertilizer <- as.numeric(NA)
	d2$fertilizer_type <- "urea;SSP;KCl"
	d2$fertilizer_dap <- "14;28"                                     # 2 and 4 WAP (paper)

	## d3: optimal plots, from r3
	env3 <- c(MKOP1="Mokwa", MKOP2="Mokwa", KDWOP="Kadawa")[r3$ENV]  # ENV column (see r3); years 2019, 2020 and 2020
	ped3 <- trimws(gsub(" +", " ", r3$PEDIGREE))
	d3 <- data.frame(
		trial_id = paste(env3, r3$YEAR, "optimal", sep="_"),
		location = env3,
		planting_date = as.character(r3$YEAR),                       # year only; 2019/2020 rainy seasons, June to October (paper)
		season = "wet",
		rep = as.integer(r3$Rep),
		block_id = as.character(r3$Block),
		plot_id = paste(env3, r3$YEAR, "optimal", r3$Plot_no, sep="_"),
		variety_code = as.character(r3$ENTRY),
		variety = ped3,
		yield = r3$YIELD,                                            # kg/ha; = FWT x 0.8 x (100 - MOIST) / 85 per 2.55 m2: ear weight, 80% shelling, 15% moisture (recomputed)
		cob_density = r3$E_HARV / parea * 10000,
		ear_plant = r3$EPP,
		anthesis_days = r3$POLLEN,
		silking_days = r3$DYSK,
		asi = r3$ASI,
		plant_height = r3$PLHT,
		ear_height = r3$EHT,
		root_lodging = r3$RL_PERC,
		stalk_lodging = r3$SLPERCT,
		aspect = r3$PLASP,
		ear_aspect = r3$EASP,
		disease_incidence = 100 * r3$E_ROT / r3$E_HARV,
		grain_moisture = r3$MOIST
	)
	# copies, as in d1 (yield and FWT excluded from the key: 2 of the 9 groups differ only in yield)
	traits3 <- c("POLLEN", "DYSK", "PLHT", "EHT", "RL", "SL", "PLASP", "PHARV", "E_HARV", "EASP", "E_ROT", "MOIST")
	key3 <- paste(r3$ENV, apply(round(r3[, traits3], 2), 1, paste, collapse="_"))
	measured3 <- c("yield", "cob_density", "ear_plant", "anthesis_days", "silking_days", "asi", "plant_height", "ear_height", "root_lodging", "stalk_lodging", "aspect", "ear_aspect", "disease_incidence", "grain_moisture")
	copied3 <- duplicated(key3) | duplicated(key3, fromLast=TRUE)
	d3[copied3, measured3] <- NA
	d3$irrigated <- ifelse(d3$location == "Mokwa", FALSE, NA)      # Mokwa: rainy season; Kadawa: season unclear (see ISSUES)
	d3$N_fertilizer <- 30 + 60                                       # 30 kg N/ha at 2 WAP + 60 kg N/ha as urea at 4 WAP (paper)
	d3$N_splits <- 2L
	d3$P_fertilizer <- 60 / 2.29                                     # 60 kg/ha P2O5 at 2 WAP (paper)
	d3$K_fertilizer <- 60 / 1.2051                                   # 60 kg/ha K2O at 2 WAP (paper)
	d3$fertilizer_type <- "unknown;urea"                             # basal product not named; top dressing urea (paper)
	d3$fertilizer_dap <- "14;28"

	## site coordinates and elevation
	# Mokwa: paper (9 deg 18 N, 5 deg 4 E, 457 m). Kadawa: elevation from the paper; coordinates of the IAR Kadawa irrigation research station (11 deg 39 N, 8 deg 27 E)
	# from Onyibe 2005, JARTS 106(2): 177-192 (https://jarts.info/index.php/jarts/article/download/93/86), as the paper's point is 35 km east of Kadawa
	geo <- data.frame(
		location = c("Mokwa", "Kadawa"),
		country = "Nigeria",
		adm1 = c("Niger", "Kano"),
		adm2 = c("Mokwa", "Garun Mallam"),                           # Kadawa is in Garun Mallam LGA; not checked against GADM
		longitude = c(5 + 4/60, 8 + 27/60),
		latitude = c(9 + 18/60, 11 + 39/60),
		elevation = c(457, 468.5),
		geo_from_source = c(TRUE, FALSE),
		geo_uncertainty = c(NA, 2000),                               # Kadawa: research station, exact field unknown
		geo_source = c(NA, "Onyibe 2005, JARTS 106(2), IAR Kadawa station")
	)

	d <- carobiner::bindr(d1, d2, d3)
	d$record_id <- seq_len(nrow(d))
	# data errors (see ISSUES)
	d$plant_height[which(d$plant_height > 500)] <- NA
	d$yield[which(d$yield > 30000 | (d$yield == 0 & d$cob_density > 0))] <- NA
	d$plant_density[which(d$plant_density == 0 & d$cob_density > 0)] <- NA
	d$female_parent <- trimws(sub(" x .*", "", d$variety))
	d$male_parent <- trimws(sub(".* x ", "", d$variety))
	d$variety_pedigree <- d$variety
	d$treatment <- d$variety
	d$variety_type <- "single-cross hybrid"                          # 96 NC II single crosses and 4 hybrid checks (paper)
	checks <- d$variety %in% c("ENT 3 x TZEI 65", "TZEQI 39 x TZEQI 14", "TZEQI 39 x TZEQI 44", "TZEQI 6 x TZEQI 55")   # entries without SET; three named as checks in paper Table 5
	d$variety_traits <- "early maturity; white grain; quality protein maize"   # paper
	d$variety_traits[checks] <- "released IITA commercial hybrid check"        # paper
	d$disease <- "ear rot"
	d$disease_incidence <- as.character(round(d$disease_incidence, 1))         # terminag type is character
	d$root_lodging <- as.character(round(d$root_lodging, 1))
	d$stalk_lodging <- as.character(round(d$stalk_lodging, 1))
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_moisture <- 15                                           # recomputed: YIELD adjusts GWT/FWT from MOIST to 15%
	d$yield_isfresh <- FALSE
	d$on_farm <- FALSE                                               # IITA and IAR research stations
	d$is_survey <- FALSE
	d$plot_length <- 3                                               # paper
	d$plot_width <- 0.75
	d$plot_area <- parea
	d$row_spacing <- 75                                              # 0.75 m between rows (paper)
	d$plant_spacing <- 40                                            # 0.40 m within rows, in all trials (paper)
	d$herbicide_used <- TRUE
	d$herbicide_product <- "atrazine;paraquat dichloride"            # atrazine pre-emergence, gramoxone post-emergence, in all trials (paper)
	d$herbicide_times <- 2L
	d$weeding_done <- TRUE                                           # supplemented with hand weeding (paper)
	d$weeding_method <- "manual"
	d$harvest_date <- as.character(NA)                               # not reported

	d <- merge(d, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	carobiner::write_files(path, meta, d)
}
