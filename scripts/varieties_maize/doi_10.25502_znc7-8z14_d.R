# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (found by search; same 310 entries, site and years): Abubakar et al. 2025, Plant Breeding, doi:10.1111/pbr.13291.
# 4 trials under artificial fall armyworm infestation, Ile-Ife 2021 and 2022: 100 hybrids, 90 inbreds, 64 landraces, 56 OPVs.
# Alpha lattices (10x10, 9x10, 8x8, 7x8), 2 reps; foliar FAW scores at 6, 8 and 10 WAP are in the long table.
# data_dictionary.csv is the codebook; used for comments only. Paper read from the CGSpace full-text copy.
# Landrace-trial checks (Obatanpa, IWD C2 Syn, ...) and fillers have no variety_type; checks marked in variety_traits.
# Planting and harvest dates not reported (year only); adm2 as in other carob scripts for this farm.

## ISSUES
# ED is FAW ear damage in the paper text, but the codebook and paper Table 1 describe ear aspect (1 = tidy, uniform, big, full ears); stored as ear_aspect.
# Fertilizer "60 kg/ha" of NPK 15:15:15 and of urea: product or nutrient unclear; N, P, K left NA.
# Paper site coordinates garbled (70 deg 28' N, 50 deg 4' E); repository coordinates used.
# Repository coverage is 2020-06 to 2021-11, but data and paper say 2021 and 2022 seasons; data used.

## NEW VARIABLES
# ear_plant: ears per plant (ears / plants harvested), ratio

## NOT PROCESSED
# Artificial infestation, 4 second-instar larvae per plant at 2 WAP and 2 per plant at 6 WAP (paper): no terminag term.
# Herbicide rate 5 L/ha of product (paper): herbicide_amount is kg a.i./ha, concentrations not given.
# Genotype means, heritabilities and selection indices (paper): summary statistics.

carob_script <- function(path) {

"
Screening for fall armyworm Spodoptera frugiperda (J. E. Smith) resistance in early maturing maize

Stress Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/znc7-8z14/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ABU",                               # OAU (Obafemi Awolowo University) not in the vocabulary
		publication = "doi:10.1111/pbr.13291",
		project = "Stress Tolerant Maize for Africa (STMA); Accelerated Genetic Gains (AGG)",
		design = "alpha lattice (10x10, 9x10, 8x8, 7x8), 2 replicates; single-row plots 4 m x 0.75 m",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;pest_severity;ear_aspect;anthesis_days;silking_days;asi;plant_height;ear_height;ear_plant",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-08",
		carob_completion = 100,
		carob_effort = 0.3,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "hybrid-trial.csv"]
	f2 <- ff[basename(ff) == "inbred-trial.csv"]
	f3 <- ff[basename(ff) == "landrace-trial.csv"]
	f4 <- ff[basename(ff) == "opv.csv"]

	r1 <- read.csv(f1, na.strings="", fileEncoding="latin1")    # hybrid trial; one row per plot, 100 entries x 2 reps x 2 years
	r2 <- read.csv(f2, na.strings="", fileEncoding="latin1")    # inbred trial; 90 entries x 2 reps x 2 years
	r3 <- read.csv(f3, na.strings="", fileEncoding="latin1")    # landrace trial; 64 entries (incl. 6 checks) x 2 reps x 2 years
	r4 <- read.csv(f4, na.strings="", fileEncoding="latin1")    # OPV trial; 56 entries x 2 reps x 2 years

	## d1: hybrid plots, from r1
	# pedigree cleaned of a stray non-ASCII sequence, "X" and extra spaces, used as variety
	ped1 <- gsub("[^ -~]", "", r1$Pedigree)
	ped1 <- gsub(" X ", " x ", ped1)
	ped1 <- gsub(" +\\)", ")", gsub(" +", " ", trimws(ped1)))

	# TRUE for three-way and double crosses, (A x B) x C or (A x B) x (C x D)
	three1 <- grepl("^\\(", ped1)

	# variety type from the pedigree (population x line = top cross)
	vtype1 <- ifelse(grepl("Pop|DT STR", ped1, ignore.case=TRUE), "top-cross hybrid",
		ifelse(grepl("^\\(.*\\) x \\(", ped1), "double-cross hybrid",
		ifelse(three1, "three-way cross hybrid", "single-cross hybrid")))

	# female parent: first part of the pedigree
	female1 <- ifelse(three1, sub("^\\((.*?)\\) x .*$", "\\1", ped1, perl=TRUE), sub(" x .*$", "", ped1))

	# male parent: last part of the pedigree
	male1 <- ifelse(three1, sub("^\\(.*?\\) x ", "", ped1, perl=TRUE), sub("^.*? x ", "", ped1, perl=TRUE))
	male1 <- gsub("^\\(|\\)$", "", male1)

	# plot identifier, also used to link the long table
	pid1 <- paste("hybrid", r1$Env, r1$Plot, sep="_")

	d1 <- data.frame(
		trial_id = paste0("hybrid_", substr(r1$Env, 4, 7)),
		planting_date = substr(r1$Env, 4, 7),                        # year only; Env = Ife2021, Ife2022 (codebook: location by year)
		plot_id = pid1,
		rep = as.integer(r1$Rep),
		block_id = as.character(r1$Blk),
		variety_code = r1$Name,                                      # HYB + entry number (codebook: abbreviation given to the genotype)
		variety = ped1,
		variety_pedigree = ped1,
		female_parent = female1,
		male_parent = male1,
		variety_type = vtype1,
		variety_traits = "early maturity",                           # IITA early maturing (90-95 d) breeding materials (paper)
		yield = r1$YIELD,                                            # kg/ha; shelled grain, 80% shelling, 15% moisture (codebook, paper)
		ear_aspect = r1$ED,                                          # 1 = tidy, uniform, big and full ears, 9 = ears with negative characteristics (codebook)
		anthesis_days = r1$ANTHESIS,                                 # days from planting to 50% pollen shed
		silking_days = r1$DYSK50,                                    # days from planting to 50% silk emergence
		asi = r1$ASI,                                                # anthesis-silking interval, days (codebook)
		plant_height = r1$PLHT,                                      # cm, base to first tassel branch (codebook)
		ear_height = r1$EHT,                                         # cm, base to top ear (codebook)
		ear_plant = r1$EPP                                           # harvested ears / harvested plants per plot (codebook)
	)

	## d1long: FAW foliar damage scores per plot, from r1
	d1long <- data.frame(
		plot_id = rep(pid1, 3),
		DAP = rep(c(42L, 56L, 70L), each=nrow(r1)),                 # 6, 8 and 10 weeks after planting
		pest_severity = as.character(c(r1$FAW6, r1$FAW8, r1$FAW10)), # 1 = no visible damage, 9 = damaged portions, shreds and completely damaged whorl (paper Table 2)
		severity_scale = "1-9"
	)

	# drop dates without a score (plots without data)
	d1long <- d1long[!is.na(d1long$pest_severity), ]

	## d2: inbred plots, from r2
	# plot identifier, also used to link the long table
	pid2 <- paste("inbred", r2$Env, r2$Plot, sep="_")

	d2 <- data.frame(
		trial_id = paste0("inbred_", substr(r2$Env, 4, 7)),
		planting_date = substr(r2$Env, 4, 7),                        # year only
		plot_id = pid2,
		rep = as.integer(r2$Rep),
		block_id = as.character(r2$Blk),
		variety_code = r2$Name,                                      # Inb + entry number
		variety = trimws(r2$Pedigree),
		variety_type = "inbred line",
		variety_traits = "early maturity",                           # IITA early maturing breeding materials (paper)
		yield = r2$YIELD,                                            # kg/ha, as for d1
		ear_aspect = r2$ED,
		anthesis_days = r2$ANTHESIS,
		silking_days = r2$DYSK50,
		asi = r2$ASI,
		plant_height = r2$PLHT,
		ear_height = r2$EHT,
		ear_plant = r2$EPP
	)

	## d2long: FAW foliar damage scores per plot, from r2
	d2long <- data.frame(
		plot_id = rep(pid2, 3),
		DAP = rep(c(42L, 56L, 70L), each=nrow(r2)),
		pest_severity = as.character(c(r2$FAW6, r2$FAW8, r2$FAW10)),
		severity_scale = "1-9"
	)

	# drop dates without a score (plots without data)
	d2long <- d2long[!is.na(d2long$pest_severity), ]

	## d3: landrace plots, from r3
	# TRUE for the checks ("Check n - name" in the data), used in variety_traits
	check3 <- grepl("^Check", r3$Pedigree)

	# TRUE for the Aburohemaa filler entries, used in variety_type and variety_traits
	filler3 <- grepl("Filler", r3$Pedigree)

	# landrace name without the "Check n - " and "Filler" labels, used as variety
	ped3 <- sub("^Check [0-9] - ", "", trimws(r3$Pedigree))
	ped3 <- sub("^Filler ", "", ped3)
	ped3 <- sub("^Tzm-", "TZm-", ped3)

	# plot identifier, also used to link the long table
	pid3 <- paste("landrace", r3$Env, r3$Plot, sep="_")

	d3 <- data.frame(
		trial_id = paste0("landrace_", substr(r3$Env, 4, 7)),
		planting_date = substr(r3$Env, 4, 7),                        # year only
		plot_id = pid3,
		rep = as.integer(r3$Rep),
		block_id = as.character(r3$Blk),
		variety_code = r3$Name,                                      # LR + entry number
		variety = ped3,
		variety_type = ifelse(check3 | filler3, NA, "landrace"),     # TZm and GH accessions from the IITA Genetic Resources Center (paper); checks not described
		variety_traits = ifelse(filler3, "filler", ifelse(check3, "check", NA)),   # "Check n" in the data
		yield = r3$YIELD,                                            # kg/ha, as for d1
		ear_aspect = r3$ED,
		anthesis_days = r3$ANTHESIS,
		silking_days = r3$DYSK50,
		asi = r3$ASI,
		plant_height = r3$PLHT,
		ear_height = r3$EHT,
		ear_plant = r3$EPP
	)

	## d3long: FAW foliar damage scores per plot, from r3
	d3long <- data.frame(
		plot_id = rep(pid3, 3),
		DAP = rep(c(42L, 56L, 70L), each=nrow(r3)),
		pest_severity = as.character(c(r3$FAW6, r3$FAW8, r3$FAW10)),
		severity_scale = "1-9"
	)

	# drop dates without a score (plots without data)
	d3long <- d3long[!is.na(d3long$pest_severity), ]

	## d4: OPV plots, from r4
	# OPV name without extra spaces, used as variety
	ped4 <- gsub(" +", " ", trimws(r4$Pedigree))

	# plot identifier, also used to link the long table
	pid4 <- paste("opv", r4$Env, r4$Plot, sep="_")

	d4 <- data.frame(
		trial_id = paste0("opv_", substr(r4$Env, 4, 7)),
		planting_date = substr(r4$Env, 4, 7),                        # year only
		plot_id = pid4,
		rep = as.integer(r4$Rep),
		block_id = as.character(r4$Blk),
		variety_code = r4$Name,                                      # OPV + entry number
		variety = ped4,
		variety_type = "open-pollinated variety",
		variety_traits = "early maturity",                           # IITA early maturing breeding materials (paper)
		yield = r4$YIELD,                                            # kg/ha, as for d1
		ear_aspect = r4$ED,
		anthesis_days = r4$ANTHESIS,
		silking_days = r4$DYSK50,
		asi = r4$ASI,
		plant_height = r4$PLHT,
		ear_height = r4$EHT,
		ear_plant = r4$EPP
	)

	## d4long: FAW foliar damage scores per plot, from r4
	d4long <- data.frame(
		plot_id = rep(pid4, 3),
		DAP = rep(c(42L, 56L, 70L), each=nrow(r4)),
		pest_severity = as.character(c(r4$FAW6, r4$FAW8, r4$FAW10)),
		severity_scale = "1-9"
	)

	# drop dates without a score (plots without data)
	d4long <- d4long[!is.na(d4long$pest_severity), ]

	d <- carobiner::bindr(d1, d2, d3, d4)
	d$record_id <- seq_len(nrow(d))
	d$treatment <- d$variety
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_moisture <- 15                                           # corrected to 15% moisture (codebook, paper)
	d$yield_isfresh <- FALSE
	d$on_farm <- FALSE                                               # OAU Teaching and Research Farm (paper)
	d$is_survey <- FALSE
	d$irrigated <- NA                                                # not stated in the paper
	d$season <- "wet"                                                # 2021 and 2022 rainy seasons (paper)
	d$stress <- "pests"                                              # artificial fall armyworm infestation (paper)
	d$plot_length <- 4                                               # single-row plots (paper)
	d$plot_width <- 0.75
	d$plot_area <- d$plot_length * d$plot_width
	d$row_spacing <- 75                                              # 0.75 m between rows (paper)
	d$plant_spacing <- 40                                            # 0.40 m between hills (paper)
	d$seed_density <- 100000                                         # 3 seeds per hill at 0.75 x 0.40 m (paper)
	d$plant_density <- 66667                                         # thinned to 2 plants per hill at 2 WAP, "66,667 plants per hectare" (paper; target, not counted)
	d$N_fertilizer <- as.numeric(NA)                                 # NPK 15:15:15 and urea each "at the rate of 60 kg/ha": product or N not stated
	d$P_fertilizer <- as.numeric(NA)
	d$K_fertilizer <- as.numeric(NA)
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "NPK;urea"                                  # NPK 15:15:15 at 2 WAP, urea at 6 WAP (paper)
	d$fertilizer_dap <- "14;42"
	d$herbicide_used <- TRUE
	d$herbicide_product <- "atrazine;paraquat dichloride"            # "Atrazine, Paraquat at 5 L/ha" (paper)
	d$weeding_done <- TRUE                                           # manual hand weeding when required (paper)
	d$weeding_method <- "manual"
	d$harvest_date <- as.character(NA)                               # not reported

	## site: coordinates from the repository metadata (7 deg 28' N, 4 deg 34' E; the paper gives "70 deg 28' N, 50 deg 4' E"), elevation from the paper
	# adm2 as in other carob scripts for this farm (GADM could not be checked)
	d$country <- "Nigeria"
	d$adm1 <- "Osun"
	d$adm2 <- "Ife North"                                          # as in doi_10.25502_tenz-sh65_d for the same farm
	d$location <- "Ile-Ife"
	d$site <- "OAU Teaching and Research Farm"
	d$longitude <- 4 + 34/60
	d$latitude <- 7 + 28/60
	d$elevation <- 244
	d$geo_from_source <- TRUE

	long <- carobiner::bindr(d1long, d2long, d3long, d4long)
	long$pest_species <- "Spodoptera frugiperda"
	long$record_id <- d$record_id[match(long$plot_id, d$plot_id)]
	long$plot_id <- NULL

	carobiner::write_files(path, meta, d, long=long)
}
