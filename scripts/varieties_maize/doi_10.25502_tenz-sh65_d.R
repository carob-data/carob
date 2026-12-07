# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (its data statement cites this dataset): Obeng-Bio et al. 2020, BMC Genetics, doi:10.1186/s12863-020-00887-7.
# 96 NC II single crosses + 4 hybrid checks; 10 x 10 alpha lattice, 2 reps; optimal N (90 kg N/ha); Ile-Ife, Mokwa 2016-2017.
# Optimal-N companion of doi:10.25502/6r18-0206/d (low N); same hybrids, sites and conventions.
# column_metadata.csv is the codebook; used for comments only.

## ISSUES
# Mokwa 2016 YIELD = ear-weight yield + 3000 kg/ha (195 plots; +1000 on 1); set to NA. Keep as reported?
# 106 records (51 groups) share 13 plot traits with another plot; 62 set to NA, rows kept. Check direction.
# Kept as originals: Ile-Ife 2016 and Mokwa 2017 records copied into Mokwa 2016, and Ile-Ife 2017 records.
# YIELD/FWT factor differs by site-year (Ile-Ife 2017 x0.77 of the others); harvest area or computation differs; kept.
# Optimal-N yield is from ear weight with an assumed 80% shelling (paper), not shelled grain; kept.
# Likely data errors, kept: husk 0 (3 plots), grain moisture 0 (5 plots), ASI not DYSK - POLLEN (16 plots).
# Husk scores mostly 1-2.5 at Ile-Ife 2016 but 5-9 at Mokwa 2016; kept.
# P and K computed assuming NPK 15:15:15 is N-P2O5-K2O; paper says "60 kg/ha each of N, P and K".
# Top-dressing N product not named; fertilizer_type lists only NPK.
# Soil N, P, K in the paper are for the low-N fields only; not applied here.
# Planting and harvest dates not reported (year only); on_farm and irrigated not stated; left NA.

## NEW VARIABLES
# is_check: entry labelled "Check" in the data, logical (checked: variety_type, variety_traits)
# ear_plant: ears per plant (ears / plants harvested), ratio (checked: cob_density = per ha; ear_aspect)
# grain_moisture: grain moisture at harvest, % (checked: yield_moisture = moisture of the reported yield, storage_moisture)

## NOT PROCESSED
# FWT (field weight of ears per plot): used to compute YIELD (80% shelling, 15% moisture; paper).
# PHARV, RL, SL, EROT (counts per plot): recoverable from cob_density / ear_plant and the percentages.
# RLSTAT, SLSTAT, EROTSTAT: sqrt(x+1) transformations, of counts on some site-years and of % on others.
# SET (NC II set 1-6): follows from female_parent and male_parent.
# Herbicide rate 5 l/ha of product (paper): herbicide_amount is kg a.i./ha, concentrations not given.


carob_script <- function(path) {

"
Phenotypic data of 70 early PVA-QPM maize hybrids evaluated under optimal conditions at Ile Ife and Mokwa, 2016 & 2017

Stress Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/tenz-sh65/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CSIR;UGHA;CRIG;ITRA",
		publication = "doi:10.1186/s12863-020-00887-7",
		project = "Stress Tolerant Maize for Africa (STMA) Phase II",
		design = "10 x 10 alpha lattice, 2 replicates; single-row plots 4 m x 0.75 m",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_density;cob_density;ear_plant;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;disease_incidence;grain_moisture",
		notes = NA,
		carob_contributor = NA,
		carob_date = "2026-12-07",
		carob_completion = 95,
		carob_effort = 0.2,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "optimal-hybrid_datasets_ile-ife-mokwa_2016-2017.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; 4 environments (LOCATION x YEAR), 100 entries x 2 reps each

	## d1: plots, from r1
	ped <- trimws(sub("^Check [0-9] - ", "", r1$PEDIGREE))           # pedigree without the "Check n - " prefix; trailing spaces on 4 entries
	parea <- 4 * 0.75                                                # m2; single-row plot 4 m long, rows 0.75 m apart (paper)
	d1 <- data.frame(
		record_id = r1$SN,
		trial_id = paste(r1$LOCATION, r1$YEAR, sep="_"),
		location = r1$LOCATION,
		planting_date = as.character(r1$YEAR),                       # year only; codebook: YEAR 2016 and 2017
		rep = as.integer(r1$REP),
		block_id = as.character(r1$BLOCK),
		plot_id = paste(r1$LOCATION, r1$YEAR, r1$PLOT, sep="_"),
		variety_code = as.character(r1$ENTRY),                       # entry number (codebook: ENTRY, genotypes)
		variety = ped,
		variety_pedigree = ped,
		female_parent = trimws(sub(" x .*", "", ped)),
		male_parent = trimws(sub(".* x ", "", ped)),
		is_check = grepl("^Check", r1$PEDIGREE),
		yield = r1$YIELD,                                            # kg/ha, from ear weight at 80% shelling, at 15% moisture (paper)
		plant_density = r1$PLST / parea * 10000,                     # plant stand per plot (codebook) -> plants/ha
		cob_density = r1$EHARVACR / parea * 10000,                   # ears harvested per plot (codebook) -> ears/ha
		ear_plant = r1$EPP,                                          # ears harvested / plants harvested (codebook, paper)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis
		silking_days = r1$DYSK,                                      # days to 50% silking
		asi = r1$ASI,                                                # as reported; differs from DYSK - POLLEN on 16 plots
		plant_height = r1$PLHT,                                      # cm, to first tassel branch, mean of 10 plants (codebook)
		ear_height = r1$EHT,                                         # cm, to upper ear node, mean of 10 plants (codebook)
		root_lodging = r1$RLPERC,                                    # % of harvested plants leaning > 30 degrees (= RL / PHARV * 100)
		stalk_lodging = r1$SLPERC,                                   # % of harvested plants broken at or below the upper ear node (= SL / PHARV * 100)
		husk = r1$HUSK,                                              # 1 = husks tight and extended beyond the ear tip, 9 = ear tips exposed (codebook)
		aspect = r1$PASP,                                            # plant aspect: 1 = excellent overall appeal, 9 = extremely poor (codebook)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		disease_incidence = r1$EROTPER,                              # % of harvested ears with rot (= EROT / EHARVACR * 100)
		grain_moisture = r1$MOIST                                    # % at harvest (codebook)
	)
	# Mokwa 2016: YIELD equals FWT x 0.8 x (100 - MOIST) / 85 per 2.55 m2 (the Ile-Ife 2016 and Mokwa 2017 formula) plus exactly 3000 kg/ha
	mo16 <- r1$LOCATION == "Mokwa" & r1$YEAR == 2016
	d1$yield[mo16] <- NA
	noears <- r1$EHARVACR == 0
	d1$disease_incidence[noears] <- NA                               # no ears harvested (EROTPER given as 0)
	# records whose 13 plot traits (counts, weights, heights, scores; flowering and yield excluded) equal another plot's: copies.
	# All groups are one entry. Within a site-year (other rep) the original cannot be told apart, so all members are set to NA.
	# Across site-years, only the Mokwa 2016 members are set to NA (Mokwa 2016 shares records with both Ile-Ife 2016 and Mokwa 2017, which share none with each other),
	# and the Ile-Ife 2016 members of groups with Ile-Ife 2017 (their YIELD/FWT factor is the Ile-Ife 2017 one)
	traits <- c("PLST", "PLHT", "EHT", "RL", "SL", "HUSK", "PASP", "PHARV", "EHARVACR", "EASP", "EROT", "FWT", "MOIST")
	tkey <- apply(round(r1[, traits], 2), 1, paste, collapse="_")
	ekey <- paste(tkey, r1$ENV)
	inrep <- duplicated(ekey) | duplicated(ekey, fromLast=TRUE)
	shared <- duplicated(tkey) | duplicated(tkey, fromLast=TRUE)
	if16 <- r1$LOCATION == "Ile-Ife" & r1$YEAR == 2016
	if17 <- r1$LOCATION == "Ile-Ife" & r1$YEAR == 2017
	copied <- inrep | (shared & mo16) | (shared & if16 & tkey %in% tkey[if17])
	measured <- c("yield", "plant_density", "cob_density", "ear_plant", "anthesis_days", "silking_days", "asi", "plant_height", "ear_height", "root_lodging", "stalk_lodging", "husk", "aspect", "ear_aspect", "disease_incidence", "grain_moisture")
	d1[copied, measured] <- NA
	d1$root_lodging <- as.character(d1$root_lodging)                 # terminag type is character
	d1$stalk_lodging <- as.character(d1$stalk_lodging)
	d1$husk <- as.character(d1$husk)
	d1$disease_incidence <- as.character(d1$disease_incidence)
	d1$disease <- "ear rot"
	d1$variety_type <- ifelse(grepl("Pop", d1$variety), "top-cross hybrid", "single-cross hybrid")   # population x inbred = top cross
	d1$variety_traits <- "early maturity; provitamin A; quality protein maize"                         # paper
	d1$variety_traits[d1$is_check] <- "commercial hybrid check"                                        # paper: released in Nigeria, Ghana and Mali
	check1 <- d1$variety == "TZEIOR 127 x TZEIOR 57"
	d1$variety_traits[check1] <- "hybrid check, not released"                                         # paper
	d1$treatment <- d1$variety
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                          # ear weight adjusted to 15% moisture (paper)
	d1$yield_isfresh <- FALSE
	d1$on_farm <- NA                                                 # not stated in the paper
	d1$is_survey <- FALSE
	d1$irrigated <- NA                                               # not stated in the paper
	d1$plot_length <- 4                                              # paper
	d1$plot_width <- 0.75
	d1$plot_area <- parea
	d1$row_spacing <- 75                                             # 0.75 m between rows (paper)
	d1$plant_spacing <- 40                                           # 0.4 m between hills, two plants per hill (paper)
	d1$N_fertilizer <- 90                                            # 60 kg/ha N as NPK 15:15:15 at 2 WAP + 30 kg/ha N top-dressed at 4 WAP (paper)
	d1$N_splits <- 2L
	d1$P_fertilizer <- 60 / 2.29                                     # the NPK dose that gives 60 kg N also gives 60 kg P2O5 and K2O (15:15:15)
	d1$K_fertilizer <- 60 / 1.2051
	d1$fertilizer_type <- "NPK"                                      # NPK 15:15:15 (paper); top-dressing product not named
	d1$fertilizer_dap <- "14;28"                                     # 2 and 4 weeks after planting (paper)
	d1$herbicide_used <- TRUE
	d1$herbicide_product <- "atrazine;metolachlor;paraquat dichloride"   # pre-emergence primextra (atrazine + metolachlor), post-emergence paraquat (paper)
	d1$herbicide_times <- 2L                                         # one pre- and one post-emergence application (paper)
	d1$weeding_done <- TRUE                                          # manual weeding "intermittently" (paper)
	d1$weeding_method <- "manual"
	d1$harvest_date <- as.character(NA)                              # not reported

	## site coordinates, elevation and soil type, from the paper; adm1, adm2 from GADM 4.1 for these points
	geo <- data.frame(
		location = c("Ile-Ife", "Mokwa"),
		country = "Nigeria",
		adm1 = c("Osun", "Niger"),
		adm2 = c("Ife North", "Mokwa"),
		longitude = c(4 + 33/60, 5 + 4/60),
		latitude = c(7 + 28/60, 9 + 18/60),
		elevation = c(244, 457),
		geo_from_source = TRUE,
		soil_type = c("Alfisol", "Luvisol")
	)

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	carobiner::write_files(path, meta, d)
}
