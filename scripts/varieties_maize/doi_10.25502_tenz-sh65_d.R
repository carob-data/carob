# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (its data statement cites this dataset): Obeng-Bio et al. 2020, BMC Genetics, doi:10.1186/s12863-020-00887-7.
# 96 NC II single crosses + 4 hybrid checks; 10 x 10 alpha lattice, 2 reps; optimal N (90 kg N/ha); Ile-Ife, Mokwa 2016-2017.
# Optimal-N companion of doi:10.25502/6r18-0206/d (low N); same hybrids, sites and conventions.
# column_metadata.csv is the codebook; used for comments only.
# Soil N, P, K in the paper are for the low-N fields only; not applied here.
# Planting and harvest dates not reported (year only); on_farm and irrigated not stated; left NA.

## ISSUES
# P and K computed assuming NPK 15:15:15 is N-P2O5-K2O; paper says "60 kg/ha each of N, P and K".
# Top-dressing N product not named; fertilizer_type lists only NPK.

## NEW VARIABLES
# ear_plant: ears per plant (ears / plants harvested), ratio
# grain_moisture: grain moisture at harvest, %
# harvest_plant_density: plants at harvest, plants/ha

## NOT PROCESSED
# FWT (field weight of ears per plot): yield is given in YIELD.
# RL, SL, EROT (counts per plot): given as % in root_lodging, stalk_lodging and disease_incidence.
# RLSTAT, SLSTAT, EROTSTAT: sqrt(x+1) transformations.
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
		response_vars = "yield;plant_density;harvest_plant_density;cob_density;ear_plant;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;disease_incidence;grain_moisture",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-07",
		carob_completion = 95,
		carob_effort = 0.25,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "optimal-hybrid_datasets_ile-ife-mokwa_2016-2017.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; 4 environments (LOCATION x YEAR), 100 entries x 2 reps each

	## d1: plots, from r1
	# pedigree without the "Check n - " prefix and trailing spaces, used as variety
	ped <- trimws(sub("^Check [0-9] - ", "", r1$PEDIGREE))

	# plot area in m2: single-row plots 4 m long, rows 0.75 m apart (paper); used for the per-ha values
	parea <- 4 * 0.75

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
		yield = r1$YIELD,                                            # kg/ha, from ear weight at 80% shelling, at 15% moisture (paper)
		plant_density = r1$PLST / parea * 10000,                     # plant stand per plot (codebook) -> plants/ha
		cob_density = r1$EHARVACR / parea * 10000,                   # ears harvested per plot (codebook) -> ears/ha
		harvest_plant_density = r1$PHARV / parea * 10000,            # plants harvested per plot (codebook) -> plants/ha
		ear_plant = r1$EPP,                                          # ears harvested / plants harvested (codebook, paper)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis
		silking_days = r1$DYSK,                                      # days to 50% silking
		asi = r1$ASI,                                                # anthesis-silking interval, days (codebook)
		plant_height = r1$PLHT,                                      # cm, to first tassel branch, mean of 10 plants (codebook)
		ear_height = r1$EHT,                                         # cm, to upper ear node, mean of 10 plants (codebook)
		root_lodging = r1$RLPERC,                                    # % of harvested plants leaning > 30 degrees (codebook)
		stalk_lodging = r1$SLPERC,                                   # % of harvested plants broken at or below the upper ear node (codebook)
		husk = r1$HUSK,                                              # 1 = husks tight and extended beyond the ear tip, 9 = ear tips exposed (codebook)
		aspect = r1$PASP,                                            # plant aspect: 1 = excellent overall appeal, 9 = extremely poor (codebook)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		disease_incidence = r1$EROTPER,                              # % of harvested ears with rot (codebook)
		grain_moisture = r1$MOIST                                    # % at harvest (codebook)
	)
	d1$root_lodging <- as.character(d1$root_lodging)                 # terminag type is character
	d1$stalk_lodging <- as.character(d1$stalk_lodging)
	d1$husk <- as.character(d1$husk)
	d1$disease_incidence <- as.character(d1$disease_incidence)
	d1$disease <- "ear rot"
	d1$variety_type <- ifelse(grepl("Pop", d1$variety), "top-cross hybrid", "single-cross hybrid")   # population x inbred = top cross
	d1$variety_traits <- "early maturity; provitamin A; quality protein maize"                         # paper
	d1$variety_traits[grepl("^Check", r1$PEDIGREE)] <- "commercial hybrid check"                                        # paper: released in Nigeria, Ghana and Mali

	# TRUE for the unreleased hybrid check (paper), used in variety_traits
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
