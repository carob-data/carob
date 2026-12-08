# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (cited in the repository metadata): Annor et al. 2019, Sci Rep 9:13809, doi:10.1038/s41598-019-50345-3.
# 205 testcrosses (41 early yellow inbreds x 5 testers) + 5 hybrid checks; 14 x 15 alpha lattice, 2 reps; 17 environments, Nigeria 2015-2016.
# Drought (Minjibir, Ikenne, Kadawa), low N (Mokwa, Ile-Ife), Striga-infested (Mokwa, Abuja), optimal (Mokwa, Ikenne, Abuja, Ile-Ife).
# metadata.csv is the codebook (used for comments only); Striga ratings and counts are in the long table.
# YIELD is grain yield in kg/ha at 15% moisture (codebook, paper); plots are 3 m x 0.75 m = 2.25 m2 (paper).
# Fertilizer, herbicide and other management are in Badu-Apraku et al. 2017 (Agron J, paywalled), not consulted; left NA except low N rate.
# Planting and harvest dates not reported (year only); irrigated (except Minjibir) not stated, left NA. adm2 not checked in GADM (server down).

## ISSUES
# IK16OPT (418 plots) and 2 MK16OPT plots have RAT1, RAT2, CO1 values (2-5) labelled Striga in a Striga-free trial; not processed.
# Drought years: data 2015 for Minjibir and Ikenne; paper text says 2015 and 2016, Suppl. Table 2 says 2014 and 2015. Data used.
# Paper's site coordinates mixed up: Minjibir row = Bagauda, Kadawa row = Minjibir; Ikenne longitude 30 deg 42 read as 3 deg 42.

## NEW VARIABLES
# ear_plant: ears per plant (ears / plants harvested), ratio
# grain_moisture: grain moisture at harvest, %
# stay_green: stay-green score at 70 DAP
# harvest_plant_density: plants at harvest, plants/ha

## NOT PROCESSED
# FWT (field weight per plot): yield is given in YIELD.
# Line, Tester, Group, RESCON, Site: codes for line, tester, research condition and environment; follow from pedigree, trial_id and stress.
# Drought and Striga reaction of the 41 lines and 5 testers (paper Suppl. Table 1): traits of the parents, not of the hybrids.
# Ethylene injection 2 weeks before planting and Striga infestation method (paper): no terminag term.


carob_script <- function(path) {

"
Evaluation of testcrosses involving early maturing yellow maize inbred lines and elite testers

Availability of multiple-stress tolerant maize is critical for improvement in maize production in West and Central Africa (WCA). A study was carried out to (i) assess a set of inbred lines for combining ability under stressed and optimal conditions, (ii) determine the performance of the testcrosses under different conditions, and (iii) identify outstanding hybrids across the conditions. Two hundred and five testcrosses were planted with five hybrid checks under Striga-infested, low soil nitrogen, drought and optimal conditions between 2015 and 2016 in Nigeria. The grain yield inheritance under optimal condition was largely regulated by additive gene effect whereas non-additive gene effects largely regulated grain yield under the three stresses. Four of the inbreds had significant positive general combining ability effects each under low N and drought, and three under Striga infestation for grain yield. The inbreds could be vital sources of beneficial alleles for development and improvement of tropical yellow maize hybrids and populations. Hybrids TZEI 443 x ENT 13 and TZEI 462 x TZEI 10 were high yielding and stable; they out-performed the three early maturing released hybrids in WCA. The new hybrids should be extensively assessed and released in the sub-region to improve food security.
"

	uri <- "doi:10.25502/K7Q1-BW26/D"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CSIR",                                # author institutes (paper); CRIG, KNUST and OAU not in the vocabulary
		publication = "doi:10.1038/s41598-019-50345-3",
		project = "Drought Tolerant Maize for Africa (DTMA)",
		design = "14 x 15 alpha lattice, 2 replicates; single-row plots 3 m x 0.75 m",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_density;harvest_plant_density;cob_density;ear_plant;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;disease_incidence;grain_moisture;stay_green;weed_density;weed_severity",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-08",
		carob_completion = 90,
		carob_effort = 0.3,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "ba15188-across.csv"]

	r1 <- read.csv(f1, na.strings=c("", "."))    # one row per plot; 17 environments (LOC = site, year, condition), 210 entries x 2 reps each

	## d1: plots, from r1
	# location name from the LOC code (first letters, e.g. MK15STR -> Mokwa)
	site <- c(AB="Abuja", IF="Ile-Ife", IK="Ikenne", KDW="Kadawa", MI="Minjibir", MK="Mokwa")[sub("[0-9].*", "", r1$LOC)]

	# research condition from the LOC code: DT = drought, LN = low N, STR = Striga, OPT/HN = optimal
	cond <- sub(".*[0-9]", "", r1$LOC)

	# pedigree without the "Check n - " prefix and double spaces
	ped <- trimws(gsub(" +", " ", sub("^Check [0-9] - ", "", r1$Pedigree)))

	# variety type from the pedigree, used for variety_type
	vtype <- ifelse(grepl("Pop", ped), "top-cross hybrid",
		ifelse(grepl("\\(", ped), "three-way cross hybrid", "single-cross hybrid"))

	# plot area in m2: single-row plots 3 m long, rows 0.75 m apart (paper)
	parea <- 3 * 0.75

	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = r1$LOC,
		location = site,
		planting_date = paste0("20", substr(sub("^[A-Z]+", "", r1$LOC), 1, 2)),   # year only, from LOC; paper gives other years for the drought trials
		rep = as.integer(r1$Rep),
		block_id = as.character(r1$Blk),
		plot_id = paste(r1$LOC, r1$PLOT, sep="_"),
		variety_code = as.character(r1$Entry),                       # entry number (codebook)
		variety = ped,
		variety_pedigree = ped,
		variety_type = vtype,                                        # testcrosses are inbred x inbred; checks from the pedigree (population x line = top cross)
		yield = r1$YIELD,                                            # kg/ha at 15% moisture (codebook: yield; paper)
		plant_density = r1$PLST / parea * 10000,                     # plant stand per plot (codebook) -> plants/ha
		harvest_plant_density = r1$PHARV / parea * 10000,           # plants at harvest per plot (codebook) -> plants/ha
		cob_density = r1$EHARV / parea * 10000,                      # ears harvested per plot (codebook) -> ears/ha
		ear_plant = r1$EPP,                                          # ears per plant (codebook)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis (paper)
		silking_days = r1$DYSK,                                      # days to 50% silking (paper)
		asi = r1$ASI,                                                # days (codebook)
		plant_height = r1$PLHT,                                      # cm (codebook)
		ear_height = r1$EHT,                                         # cm (codebook)
		root_lodging = r1$RLPERC,                                    # % root lodged plants
		stalk_lodging = r1$SLPERC,                                   # % stalk lodged plants
		husk = r1$HC,                                                # husk cover score (codebook), 1-9
		aspect = as.numeric(r1$PASP),                                # plant aspect, 1 = excellent, 9 = poor; low N, optimal and drought trials only (paper)
		ear_aspect = r1$EASP,                                        # 1-9 (paper)
		disease_incidence = 100 * r1$EROT / r1$EHARV,               # % of harvested ears with rot; EROT is a count (codebook: ear rot)
		grain_moisture = r1$MOIST,                                   # % of grain samples at harvest (paper)
		stay_green = as.numeric(r1$STGR)                             # at 70 DAP, low N and drought trials only (paper)
	)
	d1$disease <- "ear rot"
	d1$disease_incidence <- as.character(round(d1$disease_incidence, 1))   # terminag type is character
	d1$root_lodging <- as.character(round(d1$root_lodging, 1))
	d1$stalk_lodging <- as.character(round(d1$stalk_lodging, 1))
	d1$husk <- as.character(d1$husk)
	d1$treatment <- d1$variety

	# TRUE for the 5 hybrid checks (pedigree starts with "Check")
	checks <- grepl("^Check", r1$Pedigree)
	# TRUE for the 205 testcrosses; only these get female and male parents
	testcross <- !checks

	d1$female_parent <- NA
	d1$male_parent <- NA
	d1$female_parent[testcross] <- sub(" x .*", "", ped[testcross])  # lines used as females, testers as males (paper)
	d1$male_parent[testcross] <- sub(".* x ", "", ped[testcross])
	d1$variety_traits <- "early maturity; yellow grain"              # early maturing yellow endosperm lines and testers (paper)

	# checks released in Mali and Nigeria (paper), used in variety_traits
	mali_nga <- d1$variety %in% c("TZEI 124 x TZEI 25", "TZE-Y Pop DT STR x TZEI 13")
	# check released in Ghana (paper), used in variety_traits
	ghana <- d1$variety == "TZE-Y Pop DT STR x TZEI 17"

	d1$variety_traits[checks] <- "early maturity; yellow grain; check"
	d1$variety_traits[mali_nga] <- "early maturity; yellow grain; check; commercial hybrid released in Mali and Nigeria"   # paper
	d1$variety_traits[ghana] <- "early maturity; yellow grain; check; commercial hybrid released in Ghana"                # paper

	## management by research condition (paper)
	# TRUE for drought trials; drt, lowN, striga and opt select the rows for each condition below
	drt <- cond == "DT"
	# TRUE for low N trials
	lowN <- cond == "LN"
	# TRUE for Striga-infested trials
	striga <- cond == "STR"
	# TRUE for optimal trials
	opt <- cond %in% c("OPT", "HN")

	# TRUE for Minjibir (drought and heat, irrigated after flowering)
	minj <- d1$location == "Minjibir"

	d1$stress <- NA
	d1$stress[drt] <- "drought"
	d1$stress[minj] <- "drought;heat"                                # "Minjibir under drought and heat stress" (paper, Fig. 1)
	d1$stress[lowN] <- "nitrogen deficiency"
	d1$stress[striga] <- "striga"
	d1$stress[opt] <- "none"
	d1$season <- NA
	d1$season[opt | lowN] <- "wet"                                   # optimal and low N trials in the rainy seasons (paper)
	d1$season[drt & d1$location %in% c("Minjibir", "Ikenne")] <- "dry"   # managed drought in the dry season (paper)
	d1$season[drt & d1$location == "Kadawa"] <- "wet"                # terminal drought, rainy season 2016 (paper)
	d1$irrigated <- NA                                               # not stated, except:
	d1$irrigated[minj] <- TRUE                                       # irrigation resumed 2 weeks after flowering because of high temperature (paper)
	d1$N_fertilizer <- as.numeric(NA)                                # optimal, drought and Striga rates in Badu-Apraku et al. 2017, not consulted
	d1$N_fertilizer[lowN] <- 30                                      # "Low N (30kg/ha)" (paper)
	d1$P_fertilizer <- as.numeric(NA)
	d1$K_fertilizer <- as.numeric(NA)
	d1$striga_trial <- striga
	d1$striga_infected <- NA                                         # low N and drought trials: not stated
	d1$striga_infected[striga] <- TRUE                                  # artificial infestation (paper)
	d1$striga_infected[opt] <- FALSE                                 # optimal = absence of Striga, low N and drought (paper)
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                          # adjusted to 15% moisture (paper)
	d1$yield_isfresh <- FALSE
	d1$on_farm <- FALSE                                              # IITA and IAR research stations
	d1$is_survey <- FALSE
	d1$plot_length <- 3                                              # paper
	d1$plot_width <- 0.75
	d1$plot_area <- parea
	d1$row_spacing <- 75                                             # 0.75 m between rows (paper)
	d1$plant_spacing <- 40                                           # 0.40 m between hills (paper)
	d1$seed_density <- 100000                                        # 3 seeds per hill at 0.75 x 0.4 m, thinned to 2 plants at 2 WAP (paper)
	d1$harvest_date <- as.character(NA)                              # not reported

	## d1long: Striga observations per plot at 8 and 10 WAP, from r1 (Striga trials only)
	d1long <- data.frame(
		record_id = rep(r1$ID, 2),
		DAP = rep(c(56L, 70L), each=nrow(r1)),                      # 8 and 10 weeks after planting (paper)
		weed_species = "Striga hermonthica",
		weed_density = as.numeric(c(r1$CO1, r1$CO2)) / parea * 10000,   # emerged Striga plants per plot (codebook) -> plants/ha
		weed_severity = as.character(c(r1$RAT1, r1$RAT2)),          # Striga damage rating (codebook), 1 = no damage, 9 = collapse or death of the maize plant (Kim 1994, paper)
		severity_scale = "1-9"
	)

	# keep Striga trials only (the counts and ratings are for these)
	d1long <- d1long[rep(striga, 2), ]

	## site coordinates and elevation
	# Mokwa, Abuja, Ile-Ife: paper (Suppl. Table 2). Ikenne: paper, longitude "30 deg 42 E" read as 3 deg 42 E (OpenStreetMap: 6.901 N, 3.698 E).
	# Minjibir: paper's Kadawa coordinates (12 deg 11 N, 8 deg 37 E), which match Minjibir town in OpenStreetMap (12.194 N, 8.614 E); the paper's
	# Minjibir point (12 deg N, 8 deg 22 E, 580 m) is Bagauda (Badu-Apraku and Akinwale 2019, doi:10.1556/0806.47.2019.25). Elevations of both left NA.
	# Kadawa: IAR Kadawa irrigation research station (11 deg 39 N, 8 deg 27 E), Onyibe 2005, JARTS 106(2): 177-192 (https://jarts.info/index.php/jarts/article/download/93/86)
	geo <- data.frame(
		location = c("Mokwa", "Abuja", "Ile-Ife", "Ikenne", "Minjibir", "Kadawa"),
		country = "Nigeria",
		adm1 = c("Niger", "Federal Capital Territory", "Osun", "Ogun", "Kano", "Kano"),
		adm2 = c("Mokwa", "Bwari", "Ife North", "Ikenne", "Minjibir", "Garun Mallam"),   # LGA of the station; not checked in GADM
		longitude = c(5 + 4/60, 7 + 20/60, 4 + 33/60, 3 + 42/60, 8 + 37/60, 8 + 27/60),
		latitude = c(9 + 18/60, 9 + 16/60, 7 + 28/60, 6 + 53/60, 12 + 11/60, 11 + 39/60),
		elevation = c(457, 300, 244, 60, NA, NA),                    # m (paper)
		geo_from_source = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),
		geo_uncertainty = c(NA, NA, NA, NA, 5000, 2000),             # research stations, exact fields unknown
		geo_source = c(NA, NA, NA, NA, "paper, Kadawa row; matches Minjibir in OpenStreetMap", "Onyibe 2005, JARTS 106(2), IAR Kadawa station")
	)

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	long <- d1long
	carobiner::write_files(path, meta, d, long=long)
}
