# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (found by search): Abubakar et al. 2025, PLoS ONE 20:e0319353, doi:10.1371/journal.pone.0319353; Table S1-S2 used.
# IITA early hybrid regional trials, Abuja and Mokwa 2010-2021: 21 Striga-infested and 9 non-infested environments; alpha lattice, 3 reps.
# 600 duplicated plot records (2017, 2019, 2020) dropped: same plot and values, the second copy without Striga data or identical.
# Striga counts and damage ratings at 8 and 10 WAP are in the long table (weed_density, weed_severity).

## ISSUES
# 2021 Mokwa has two different records for every plot (paper counts one environment: 21 infested in all); kept as two trials.
# 2019 Mokwa: entry 36 (local check) has a third, different record for 3 plots; kept, plot_id suffixed.
# Rep 3 equals rep 1 for all (2014: 39 of 40) entries of Abuja 2011, 2014, 2016: copies; both set NA, rows kept.
# Other copies (all 10 traits identical): 3 plots Abuja = Mokwa 2014, entry 27 Mokwa 2018 (EASP only); set NA.
# EPP of Abuja 2019 is identical in the infested and non-infested trials on all 108 plots; set NA in both.
# Anthesis later than silking on nearly all 2012 plots and 90 of 108 2021 Mokwa (set 1) plots: columns swapped? Kept.
# ASI equals |DYSK50 - ANTHESIS| (sign lost) on 488 plots, and disagrees with it on 3 plots; kept as reported.
# 2012 PEDIGREE column holds hybrid codes (EWH1-35); not mapped to the pedigrees of later years. Map?
# Pedigree spelling variants kept as reported (x/X, TZDEI/TZdEI, parents in reverse order).
# Meaning of "*" before some hybrid names (NAME) unknown; kept in variety_code.
# Fertilizer: NPK 15-15-15 "at 30 kg/ha N, P and K at 30 and 45 DAP": total and oxide/element unclear; rates NA.
# Fertilizer and its timing are described for the infested plots only; left NA for the non-infested trials.
# Paper gives plant spacing 4 cm; 40 cm used, as implied by its 66,666 plants/ha at 2 plants per hill.
# Abuja point of Table S2 lies in Kaduna State; station point of Badu-Apraku et al. 2020 used. Check.
# No Striga data for Mokwa 2013 (infested trial); 200 records without yield (198 copies). Kept as NA.
# Planting and harvest dates not reported (year only); on_farm and irrigated not stated; left NA.

## NEW VARIABLES
# ear_plant: ears per plant (ears / plants harvested), ratio (checked: cob_density = per ha; ear_aspect, plant_density)

## NOT PROCESSED
# TESTING_YEAR: always TRIAL_YEAR - 1, not the hybrid's year of first testing as the codebook says.
# Year of first testing per hybrid (paper Table S1): no terminag term (checked: variety_release_year = release year).
# ENTRY: entry number within a trial; the hybrid is identified by variety and variety_code.
# Plant density of 66,666 plants/ha (paper): planned density after thinning, not a count.


carob_script <- function(path) {

"
REPEATABILITY AND GENETIC ADVANCEMENT IN EARLY MATURING MAIZE HYBRID TRIALS CONDUCTED UNDER STRIGA-INFESTED AND NON-INFESTED CONDITIONS

Stress Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/8a4f-h291/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1371/journal.pone.0319353",
		project = "Drought Tolerant Maize for Africa (DTMA); Accelerated Genetic Gains (AGG); Stress Tolerant Maize for Africa (STMA)",
		design = "alpha lattice, 3 replicates; plots of 2 rows, 4 m long, 0.75 m apart",
		data_type = "experiment",
		treatment_vars = "variety;striga_infected",
		response_vars = "yield;anthesis_days;silking_days;asi;ear_plant;ear_aspect;weed_density;weed_severity",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-07",
		carob_completion = 90,
		carob_effort = 0.3,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "gg_-strinfnoninf_2010-2021.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot record; Condition x TRIAL_YEAR x LOC = 30 environments, incl. duplicated records

	## records to leave out or blank, from r1
	env <- paste(r1$Condition, r1$TRIAL_YEAR, r1$LOC, sep="_")
	traits <- c("YIELD", "ANTHESIS", "DYSK50", "ASI", "EPP", "EASP")
	striga <- c("C01_STAT", "C02_STAT", "STRRAT1", "STRRAT2")
	# same plot entered twice with the same 6 traits (2017, 2019, 2020); the copy with fewer Striga values is dropped.
	# the dropped copies have NA or the same values in the Striga columns
	nstriga <- rowSums(!is.na(r1[, striga]))
	pkey <- paste(env, r1$PLOT_NO, apply(r1[, traits], 1, paste, collapse="_"))
	ord <- order(-nstriga, r1$ID)
	dupplot <- rep(FALSE, nrow(r1))
	dupplot[ord] <- duplicated(pkey[ord])
	# remaining records whose 10 measured values all equal another plot's (other rep, or Abuja vs Mokwa 2014): copies, original unknown.
	# includes 3 plots of entry 27 in Mokwa 2018 with only EASP = 1
	tkey <- apply(r1[, c(traits, striga)], 1, paste, collapse="_")
	tkey[dupplot] <- paste("dropped", r1$ID[dupplot])
	copied <- duplicated(tkey) | duplicated(tkey, fromLast=TRUE)
	# EPP of Abuja 2019 is identical in the infested and non-infested trial for every plot
	epp_copy <- r1$TRIAL_YEAR == 2019 & r1$LOC == "ABUJA"
	# 2021 Mokwa: two different records per plot, in ID order; treated as two trials
	m21 <- env == "STRINF_2021_MOKWA"
	set21 <- ave(r1$ID, env, r1$PLOT_NO, FUN=function(i) rank(i))
	tid <- ifelse(m21, paste0(env, "_", set21), env)

	## d1: plots, from r1
	ped <- trimws(r1$PEDIGREE)
	cross <- grepl("[xX]", ped) & !grepl("^EWH[0-9]+$", ped)            # 2012: PEDIGREE holds hybrid codes
	commercial <- grepl("^SC[0-9]+$|^[0-9]{2}C[0-9]+$", ped)            # seed company hybrids (paper Table S1: SCO1-13)
	opv <- grepl("^EVDT|^TZECOMP|^2009TZEWDTSTR", ped)                  # population names, no cross: open-pollinated varieties
	localchk <- tolower(ped) == "localcheck"
	vtype <- ifelse(grepl("Pop|SYN", ped, ignore.case=TRUE) & cross, "top-cross hybrid",
		ifelse(grepl("\\)\\s*[xX]?\\s*\\(", ped), "double-cross hybrid",
		ifelse(grepl("\\(", ped) & cross, "three-way cross hybrid",
		ifelse(cross, "single-cross hybrid",
		ifelse(commercial | grepl("^EWH", ped), "hybrid",
		ifelse(opv, "open-pollinated variety", NA))))))
	vtraits <- ifelse(localchk | r1$NAME %in% "Local check", "local check",
		ifelse(r1$CHECK %in% 1, "check",
		ifelse(commercial, "commercial hybrid (seed company)", NA)))
	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = tid,
		location = carobiner::fix_name(r1$LOC, "title"),
		planting_date = as.character(r1$TRIAL_YEAR),                   # year only
		rep = as.integer(r1$REP),
		block_id = as.character(r1$BLK),
		plot_id = paste(tid, r1$PLOT_NO, sep="_"),
		variety = ifelse(localchk, "local check", ped),                # pedigree, or name when no pedigree is given
		variety_pedigree = ifelse(cross, ped, NA),
		variety_code = trimws(r1$NAME),                                # hybrid name, e.g. EWH 103 (not given 2010-2012)
		variety_type = vtype,                                          # from the pedigree: population or synthetic x line = top cross
		variety_traits = vtraits,                                      # CHECK = 1 (codebook GENOTYPE: checks); NAME "Local check"
		striga_infected = r1$Condition == "STRINF",                    # STRINF = Striga-infested, STRNON = non-infested (codebook)
		yield = r1$YIELD,                                              # kg/ha, from shelled grain at 80% shelling, at 15% moisture (codebook)
		anthesis_days = r1$ANTHESIS,                                   # days from planting to 50% pollen shed
		silking_days = r1$DYSK50,                                      # days from planting to 50% silk emergence
		asi = r1$ASI,                                                  # as reported; |DYSK50 - ANTHESIS| where silking is earlier
		ear_plant = r1$EPP,                                            # harvested ears / harvested plants (codebook)
		ear_aspect = r1$EASP                                           # 1 = tidy, uniform, big, full ears; 9 = undesirable (codebook)
	)
	measured <- c("yield", "anthesis_days", "silking_days", "asi", "ear_plant", "ear_aspect")
	d1[copied, measured] <- NA
	d1$ear_plant[epp_copy] <- NA
	d1 <- d1[!dupplot, ]
	d1$plot_id <- make.unique(d1$plot_id, sep="_")                     # 2019 Mokwa: 3 plots of entry 36 with a second, different record
	d1$treatment <- d1$variety
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                            # corrected to 15% moisture (codebook, paper)
	d1$yield_isfresh <- FALSE
	d1$on_farm <- NA                                                   # not stated in the paper
	d1$is_survey <- FALSE
	d1$irrigated <- NA                                                 # not stated in the paper
	d1$striga_trial <- TRUE
	d1$stress <- ifelse(d1$striga_infected, "striga", NA)
	d1$plot_length <- 4                                                # 2 rows, each 4 m long (paper)
	d1$plot_width <- 1.5                                               # 2 rows x 0.75 m
	d1$plot_area <- 6                                                  # m2
	d1$row_spacing <- 75                                               # cm (paper)
	d1$plant_spacing <- 40                                             # paper says 4 cm; 66,666 plants/ha with 2 plants per hill at 0.75 m implies 40 cm
	d1$fertilizer_type <- ifelse(d1$striga_infected, "NPK", NA)        # NPK 15-15-15, described for the Striga-infested plots (paper)
	d1$fertilizer_dap <- ifelse(d1$striga_infected, "30;45", NA)       # "at 30 and 45 days after planting" (paper)
	d1$N_fertilizer <- as.numeric(NA)                                  # "30 kg/ha N, P, and K at 30 and 45 DAP": total and oxide or element unclear
	d1$P_fertilizer <- as.numeric(NA)
	d1$K_fertilizer <- as.numeric(NA)
	d1$weeding_done <- TRUE                                            # weeds other than Striga removed manually (paper)
	d1$weeding_method <- "manual"
	d1$harvest_date <- as.character(NA)                                # not reported

	## d1long: Striga counts and damage ratings at 8 and 10 WAP, from r1
	parea <- 2 * 4 * 0.75                                              # m2; 2 rows of 4 m, 0.75 m apart (paper)
	keep <- !(dupplot | copied)
	d1long <- data.frame(
		record_id = rep(r1$ID, 2),
		DAP = rep(c(56L, 70L), each=nrow(r1)),                        # 8 and 10 weeks after planting
		weed_species = "Striga hermonthica",                           # paper
		weed_density = c(r1$C01_STAT, r1$C02_STAT) / parea * 10000,    # emerged Striga plants per plot (codebook) -> plants/ha
		weed_severity = as.character(c(r1$STRRAT1, r1$STRRAT2)),       # 1 = no damage, 9 = collapse or death of the maize plant (codebook)
		severity_scale = "1-9"
	)
	d1long <- d1long[rep(keep, 2), ]
	d1long <- d1long[!(is.na(d1long$weed_density) & is.na(d1long$weed_severity)), ]
	d1long$severity_scale[is.na(d1long$weed_severity)] <- NA

	## site coordinates and elevation from the paper (Table S2); adm1, adm2 from OpenStreetMap reverse geocoding of these points
	# Abuja: Table S2 point (9 deg 40 min N, 7 deg 29 min E) falls in Kachia, Kaduna State; IITA Abuja station point of
	# Badu-Apraku et al. 2020 (doi:10.3390/agronomy10081188), 9 deg 16 min N, 7 deg 20 min E, used instead
	geo <- data.frame(
		location = c("Abuja", "Mokwa"),
		country = "Nigeria",
		adm1 = c("Federal Capital Territory", "Niger"),
		adm2 = c("Bwari", "Mokwa"),
		longitude = c(7 + 20/60, 5 + 4/60),
		latitude = c(9 + 16/60, 9 + 18/60),
		elevation = c(360, 457),                                       # m (paper Table S2)
		geo_from_source = c(FALSE, TRUE),
		geo_uncertainty = c(1000, NA),                                 # research station
		geo_source = c("Badu-Apraku et al. 2020, IITA Abuja station", NA)
	)

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	long <- d1long
	carobiner::write_files(path, meta, d, long=long)
}
