# R script for "carob"
# license: GPL (>=3)

## NOTES
# Papers (found by search): Badu-Apraku & Akinwale 2019, CRC, doi:10.1556/0806.47.2019.25 (methods, all sites); Amegbor et al. 2020, Agronomy, doi:10.3390/agronomy10081069 (Bagauda).
# First analysis of these data, Amegbor et al. 2017 Euphytica (doi:10.1007/s10681-016-1823-y), is paywalled and was not read.
# 63 TZdEEI lines x 4 TZEEI testers = 252 single crosses; 16 x 16 lattice, 2 reps; optimal conditions, Mokwa and Bagauda 2014.
# data_dictionary.csv is the codebook (its title is that of the Ikenne drought dataset; lists LFDTH, not in the data); used for comments only.

## ISSUES
# Tester codes A-D taken as TZEEI 13, 14, 21, 29 (paper order). Bagauda tester means agree with the optimal GCA in Amegbor 2020: D lowest ear height (TZEEI 29), C tallest and earliest silking (TZEEI 21), B latest silking (TZEEI 14).
# Line codes taken as TZdEEI numbers (all named lines in the papers match); data has line 49, Amegbor 2020 lists 47.
# The 4 hybrid checks of the papers are not in the data.
# 6 Mokwa entries have all traits identical in rep 1 and rep 2 (copies); all 12 records set NA, rows kept.
# Anthesis (POLLEN) later than silking (DYSK) on 627 plots; ASI = |POLLEN - DYSK|. Columns may be swapped; kept as labelled.
# Root lodging is 0 on all 504 Bagauda plots; kept.
# Topdressing "60 kg/ha of urea" read as product (27.6 kg N); N_fertilizer = 60 + 27.6.
# Fertilizer timing: 2 and 5 WAP (Amegbor 2020, these optimal trials); CRC 2019 gives 2-3 and 4-5 WAP.
# Bagauda point from the paper (12 deg 00 min N, 8 deg 22 min E) falls in Tofa LGA; Bagauda town is in Bebeji. Check.
# Planting and harvest dates not reported (2014 rainy season).

## NEW VARIABLES
# ear_plant: ears per plant (ears / plants harvested), ratio (checked: cob_density = per ha, plant counts not given; ear_aspect; tiller_number)

## NOT PROCESSED
# Herbicide rate 5 l/ha of product (papers): herbicide_amount is kg a.i./ha, concentrations not given.


carob_script <- function(path) {

"
Evaluation of extra-early maize hybrids under optimal conditions at Mokwa and Bagauda in 2014

Drought Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/5wxs-8y65/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1556/0806.47.2019.25;doi:10.3390/agronomy10081069;doi:10.1007/s10681-016-1823-y",    # several papers: carobiner 0.7.17 check_pubs warns "1:seq_along(publications)" (package bug, harmless)
		project = "Drought Tolerant Maize for Africa (DTMA)",
		design = "16 x 16 lattice, 2 replicates; single-row plots 3 m x 0.75 m",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;silking_days;anthesis_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;ear_plant",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-07",
		carob_completion = 100,
		carob_effort = 0.25,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "optimal-hybrid-_dataset-mk-bg-2014.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; 2 sites (BG, MK) x 2 reps x 252 entries

	## d1: plots, from r1
	site <- c(BG="Bagauda", MK="Mokwa")[r1$Site]
	tester <- c(A="TZEEI 13", B="TZEEI 14", C="TZEEI 21", D="TZEEI 29")[r1$Tester]   # paper lists the testers in this order; tester GCA for EHT and DS (Amegbor 2020) fits A-D in this order
	line <- paste("TZdEEI", r1$Line)                                 # line numbers equal the TZdEEI numbers named in the papers
	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = paste(site, "2014", sep="_"),
		location = site,
		planting_date = "2014",                                      # 2014 rainy season (papers); dates not given
		rep = as.integer(r1$Rep),
		block_id = as.character(r1$Blk),
		plot_id = paste(site, r1$Plot, sep="_"),
		variety_code = as.character(r1$Entry),                       # entry number (codebook: ENTRY, genotypes)
		variety = paste(line, "x", tester),
		variety_pedigree = paste(line, "x", tester),
		female_parent = line,                                        # codebook: LINE = female parent
		male_parent = tester,                                        # codebook: TESTER = male parent
		yield = r1$YIELD,                                            # kg/ha, from ear field weight at 80% shelling, at 15% moisture (Amegbor 2020)
		silking_days = r1$DYSK,                                      # days to 50% silking (codebook)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis (codebook)
		asi = r1$ASI,                                                # as reported; equals |POLLEN - DYSK| on all plots
		plant_height = r1$PLHT,                                      # cm, to first tassel branch, mean of 10 plants (codebook)
		ear_height = r1$EHT,                                         # cm, to upper ear node, mean of 10 plants (codebook)
		root_lodging = r1$RL_PERC,                                   # % root lodging (codebook)
		stalk_lodging = r1$SLPERT,                                   # % stalk lodging (codebook)
		husk = r1$HC,                                                # 1 = husks tight and extended beyond the ear tip, 9 = ear tips exposed (codebook)
		aspect = r1$PLASP,                                           # plant aspect: 1 = excellent overall appeal, 9 = extremely poor (codebook)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		ear_plant = r1$EPP                                           # ears / plants per plot (codebook)
	)
	# records whose measured values all equal another plot's: 6 Mokwa entries, rep 1 = rep 2. Original cannot be told apart, so both set NA
	traits <- c("YIELD", "DYSK", "POLLEN", "ASI", "PLHT", "EHT", "RL_PERC", "SLPERT", "HC", "PLASP", "EASP", "EPP")
	tkey <- apply(r1[, traits], 1, paste, collapse="_")
	copied <- duplicated(tkey) | duplicated(tkey, fromLast=TRUE)
	measured <- c("yield", "silking_days", "anthesis_days", "asi", "plant_height", "ear_height", "root_lodging", "stalk_lodging", "husk", "aspect", "ear_aspect", "ear_plant")
	d1[copied, measured] <- NA
	d1$root_lodging <- as.character(d1$root_lodging)                 # terminag type is character
	d1$stalk_lodging <- as.character(d1$stalk_lodging)
	d1$husk <- as.character(d1$husk)
	d1$variety_type <- "single-cross hybrid"                         # 252 single-cross hybrids (papers)
	d1$variety_traits <- "extra-early maturity; Zea diploperennis introgression"   # lines from crosses with Z. diploperennis-derived inbreds, 80-85 days to maturity (papers)
	d1$treatment <- d1$variety
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                          # adjusted to 15% moisture (papers)
	d1$yield_isfresh <- FALSE
	d1$on_farm <- FALSE                                              # IITA research stations
	d1$is_survey <- FALSE
	d1$irrigated <- FALSE                                            # rainy season trials; Bagauda "considered a rainfed location" in 2014 (Amegbor 2020)
	d1$plot_length <- 3                                              # single-row plots 3 m long (papers)
	d1$plot_width <- 0.75
	d1$plot_area <- d1$plot_length * d1$plot_width
	d1$row_spacing <- 75                                             # 0.75 m between rows (papers)
	d1$plant_spacing <- 40                                           # 0.4 m within rows (papers)
	d1$seed_density <- 100000                                        # 3 seeds per hill at 0.75 x 0.4 m (papers)
	d1$plant_density <- 66666                                        # thinned to 2 plants per hill at 2 WAP, "66,666 plants/ha" (papers; target, not counted)
	d1$N_fertilizer <- 60 + 60 * 0.46                                # 60 kg/ha N as NPK 15-15-15 + 60 kg/ha of urea top-dressed (papers)
	d1$P_fertilizer <- 60 / 2.29                                     # "60 kg/ha each of N, P and K (15-15-15)": the NPK dose with 60 kg N also gives 60 kg P2O5 and K2O
	d1$K_fertilizer <- 60 / 1.2051
	d1$fertilizer_type <- "NPK;urea"                                 # NPK 15-15-15 basal, urea top-dressed (CRC 2019)
	d1$fertilizer_dap <- "14;35"                                     # basal and top-dressing at 2 and 5 WAP under rainfed conditions (Amegbor 2020)
	d1$herbicide_used <- TRUE
	d1$herbicide_product <- "atrazine;metolachlor;paraquat dichloride"   # pre-emergence primextra (atrazine + metolachlor), post-emergence paraquat (papers)
	d1$herbicide_times <- 2L                                         # one pre- and one post-emergence application (papers)
	d1$weeding_done <- TRUE                                          # followed by hand weeding (papers)
	d1$weeding_method <- "manual"
	d1$harvest_date <- as.character(NA)                              # not reported

	## site coordinates and elevation; adm1, adm2 from GADM 4.1 for these points
	# Bagauda: CRC 2019 (degrees and minutes). Mokwa: not in these papers; IITA Mokwa station as in Obeng-Bio et al. 2020 (doi:10.1186/s12863-020-00887-7)
	geo <- data.frame(
		location = c("Bagauda", "Mokwa"),
		country = "Nigeria",
		adm1 = c("Kano", "Niger"),
		adm2 = c("Tofa", "Mokwa"),
		longitude = c(8 + 22/60, 5 + 4/60),
		latitude = c(12, 9 + 18/60),
		elevation = c(580, 457),
		geo_from_source = c(TRUE, FALSE),
		geo_uncertainty = c(NA, 1000),                               # Mokwa: research station
		geo_source = c(NA, "Obeng-Bio et al. 2020, IITA Mokwa station")
	)

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	carobiner::write_files(path, meta, d)
}
