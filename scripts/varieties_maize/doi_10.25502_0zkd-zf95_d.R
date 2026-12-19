# R script for "carob"
# license: GPL (>=3)

## NOTES
# Associated preprint (found by search): Abubakar et al. 2026, bioRxiv, doi:10.64898/2026.05.15.725596; Methods give sites, years (Mokwa 2022, Abuja 2023), 3 m single-row plots (0.75 x 0.40 m), fertilizer and 15% moisture.
# Two files: Striga-infested and optimum evaluations at Abuja and Mokwa, Nigeria. Each location x management is one trial.
# Entries 301-306 have "Check n:" prefixes in Pedigree (and NA in i, j); prefixes were stripped from variety/variety_pedigree and checks flagged in variety_traits.
# Striga damage rating (SDS, 1-9) and emerged Striga plants (ESP, per 2.25 m2 plot -> weed_density, plants/ha) at 10 WAP are stored in long (weed_species = "Striga hermonthica", DAP = 70).
# Optimum file includes plant aspect (PASP) and husk cover (HC), and uses misspelled header Plot_nunmber.
# Coordinates and elevation from the preprint Methods (degree-minute precision); metadata coverage point (near Ibadan) not used.

## ISSUES
# Data dictionary describes both diallel parent columns i and j as "male"; female_parent and male_parent were not assigned.
# Likely data errors, kept as recorded: ear_height 8 cm with plant_height 178 cm (optimum Abuja plot 2107); ear_height > plant_height in 3 plots (optimum Abuja 2031; Striga Mokwa 2055, 2293).
# Five Striga-infested plots in Abuja have yield = 0 kg/ha (heavy Striga damage, SDS 7-9); left as recorded.
# Preprint gives "60 kg/ha N, 60 kg/ha P and 60 kg/ha K" from NPK 15-15-15; P and K taken as P2O5 and K2O (product grade) and converted to elemental. Check.

## MISSING
# harvest_date, irrigated, on_farm.

## NOT PROCESSED
# phenotypic-data-of-the-300-diallel-cross-and-6-checks.csv, ID: row number.
# phenotypic-data-of-the-300-diallel-cross-and-6-checks.csv, i, j: diallel parent names (both labelled male in codebook; cross is in variety_pedigree).
# phenotypic-data-optimum-of-the-300-diallel-cross-and-6-checks.csv, ID, i, j: same as above.



carob_script <- function(path) {

"
Phenotypic data of the 300 diallel crosses and 6 checks evaluated in Abuja and Mokwa under Striga-infested and optimum environments

Stress Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/0zkd-zf95/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.64898/2026.05.15.725596",
		project = "Accelerated Genetic Gain (AGG)",
		design = "18 x 17 alpha lattice, 2 replicates; single-row plots 3 m long",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;ear_height;aspect;ear_aspect;husk;asi;ears_plant;weed_severity;weed_density",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-19",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 1,
		notes = NA
	)

	f1 <- ff[basename(ff) == "phenotypic-data-of-the-300-diallel-cross-and-6-checks.csv"]
	f2 <- ff[basename(ff) == "phenotypic-data-optimum-of-the-300-diallel-cross-and-6-checks.csv"]
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r2 <- read.csv(f2, na.strings = c("", "NA"))

	# strip "Check n:" prefix from check pedigrees and flag checks in variety_traits
	p1_raw <- trimws(as.character(r1$Pedigree))
	v1 <- trimws(sub("^Check [0-9]+:\\s*", "", p1_raw))
	d1 <- data.frame(
		location = trimws(as.character(r1$Location)),
		plot_num = as.character(r1$Plot_number),
		rep = as.integer(r1$Replication),
		block_id = as.character(r1$Block),
		variety_code = as.character(r1$Entry_number),
		variety = v1,
		variety_pedigree = v1,
		variety_type = ifelse(grepl("POP", v1), "top-cross hybrid", "single-cross hybrid"),
		variety_traits = ifelse(grepl("^Check ", p1_raw), "check", NA_character_),
		treatment = v1,
		yield = as.numeric(r1$GYD),
		plant_height = as.numeric(r1$PHT),
		ear_height = as.numeric(r1$EHT),
		ear_aspect = as.numeric(r1$EASP),
		asi = as.numeric(r1$ASI),
		ears_plant = as.numeric(r1$EPP),
		sds = as.numeric(r1$SDS),
		esp = as.numeric(r1$ESP),
		# preprint: NPK 15-15-15 split at 3 and 5 WAP, 60 kg/ha N, P2O5 and K2O in total; P and K converted to elemental
		N_fertilizer = 60,
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "NPK",
		stress = "striga",
		striga_trial = TRUE,
		striga_infected = TRUE,
		management = "striga"
	)

	p2_raw <- trimws(as.character(r2$Pedigree))
	v2 <- trimws(sub("^Check [0-9]+:\\s*", "", p2_raw))
	d2 <- data.frame(
		location = trimws(as.character(r2$Location)),
		plot_num = as.character(r2$Plot_nunmber),
		rep = as.integer(r2$Replication),
		block_id = as.character(r2$Block),
		variety_code = as.character(r2$Entry_number),
		variety = v2,
		variety_pedigree = v2,
		variety_type = ifelse(grepl("POP", v2), "top-cross hybrid", "single-cross hybrid"),
		variety_traits = ifelse(grepl("^Check ", p2_raw), "check", NA_character_),
		treatment = v2,
		yield = as.numeric(r2$GY),
		plant_height = as.numeric(r2$PHT),
		ear_height = as.numeric(r2$EHT),
		aspect = as.numeric(r2$PASP),
		ear_aspect = as.numeric(r2$EASP),
		husk = as.character(r2$HC),
		asi = as.numeric(r2$ASI),
		ears_plant = as.numeric(r2$EPP),
		# preprint: 60 kg/ha N, P2O5 and K2O (NPK) at 2 WAP plus 60 kg/ha N as urea top-dress; P and K converted to elemental
		N_fertilizer = 120,
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "NPK;urea",
		stress = "none",
		striga_trial = FALSE,
		striga_infected = FALSE,
		management = "optimum"
	)

	d <- carobiner::bindr(d1, d2)

	# preprint Methods: Mokwa 9°21'N 5°1'E, 188 m; Abuja 9°15'N 7°20'E, 431 m
	geo <- data.frame(
		location = c("Abuja", "Mokwa"),
		country = "Nigeria",
		adm1 = c("Federal Capital Territory", "Niger"),
		adm2 = c("Bwari", "Mokwa"),
		latitude = c(9 + 15/60, 9 + 21/60),
		longitude = c(7 + 20/60, 5 + 1/60),
		elevation = c(431, 188),
		geo_from_source = TRUE
	)
	
	d <- merge(d, geo, by = "location", all.x = TRUE)
	d$crop <- "maize"
	d$yield_part <- "grain"
	# preprint: yield from shelled grain (80% shelling) corrected to 15% moisture
	d$yield_moisture <- 15
	# preprint Methods: 3 m single-row plots, 0.75 m between rows, 0.40 m within rows
	d$plot_length <- 3
	d$plot_area <- 3 * 0.75
	d$row_spacing <- 75
	d$plant_spacing <- 40
	# preprint: Mokwa in 2022, Abuja in 2023 (year only)
	d$planting_date <- ifelse(d$location == "Mokwa", "2022", "2023")
	d$borer_trial <- FALSE
	d$is_survey <- FALSE
	d$trial_id <- paste(d$location, d$management, sep = "_")
	d$plot_id <- paste(d$trial_id, d$plot_num, sep = "_")
	d$record_id <- as.integer(seq_len(nrow(d)))

	# Striga damage rating at 10 WAP (70 DAP) coded as weed_severity in long
	keep <- !is.na(d$sds)
	long <- data.frame(
		record_id = d$record_id[keep],
		DAP = 70L,
		weed_species = "Striga hermonthica",
		weed_severity = as.character(d$sds[keep]),
		# ESP = emerged Striga plants per 2.25 m2 plot at 10 WAP (preprint)
		weed_density = d$esp[keep] / 2.25 * 10000,
		severity_scale = "1-9"
	)

	d$management <- NULL
	d$plot_num <- NULL
	d$sds <- NULL
	d$esp <- NULL

	carobiner::write_files(path, meta, d, long = long)
}
