# R script for "carob"
# license: GPL (>=3)

## NOTES
# Associated preprint (found by search): Abubakar et al. 2026, bioRxiv, doi:10.64898/2026.05.15.725596; full text returned HTTP 403, so only verified abstract/snippet details (300 diallel Method IV single crosses + 6 checks, 18 x 17 alpha lattice, 2 reps, 3 m single-row plots) were used.
# Two files: Striga-infested and optimum evaluations at Abuja and Mokwa, Nigeria. Each location x management is one trial.
# Entries 301-306 have "Check n:" prefixes in Pedigree (and NA in i, j); prefixes were stripped from variety/variety_pedigree and checks flagged in variety_traits.
# Striga damage rating at 10 WAP (SDS, 1-9 scale) is stored in long as weed_severity (weed_species = "Striga hermonthica", DAP = 70).
# Optimum file includes plant aspect (PASP) and husk cover (HC), and uses misspelled header Plot_nunmber.

## ISSUES
# Preprint full text was inaccessible (HTTP 403), so plot width, trial year, fertilizer, irrigation, and grain moisture could not be verified.
# Data dictionary describes both diallel parent columns i and j as "male"; female_parent and male_parent were not assigned.
# Coordinates for Abuja and Mokwa were assigned from IITA Nigeria station locations (geo_from_source = FALSE); metadata coverage point was not used.
# One optimum plot in Abuja (Plot 2107) has ear_height = 8 cm despite plant_height = 178 cm (likely typo); left as recorded.
# Five Striga-infested plots in Abuja have yield = 0 kg/ha (heavy Striga damage, SDS 7-9); left as recorded.

## NEW VARIABLES
# ear_plant: ears harvested divided by plants per plot (dimensionless).

## MISSING
# planting_date, harvest_date, yield_moisture, irrigated, on_farm, N_fertilizer, P_fertilizer, K_fertilizer.

## NOT PROCESSED
# phenotypic-data-of-the-300-diallel-cross-and-6-checks.csv, ID: row number.
# phenotypic-data-of-the-300-diallel-cross-and-6-checks.csv, i, j: diallel parent names (both labelled male in codebook; cross is in variety_pedigree).
# phenotypic-data-of-the-300-diallel-cross-and-6-checks.csv, ESP: emerged Striga plants per plot at 10 WAP; plot width/area unknown so not converted to per-ha weed_density.
# phenotypic-data-optimum-of-the-300-diallel-cross-and-6-checks.csv, ID, i, j: same as above.
# data_dictionary.csv: codebook used to map columns (covers Striga file only).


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
		response_vars = "yield;plant_height;ear_height;aspect;ear_aspect;husk;asi;ear_plant;weed_severity",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0,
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
		ear_plant = as.numeric(r1$EPP),
		sds = as.numeric(r1$SDS),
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
		ear_plant = as.numeric(r2$EPP),
		stress = "none",
		striga_trial = FALSE,
		striga_infected = FALSE,
		management = "optimum"
	)

	d <- carobiner::bindr(d1, d2)

	# IITA Nigeria research station coordinates (geo_from_source = FALSE)
	geo <- data.frame(
		location = c("Abuja", "Mokwa"),
		country = "Nigeria",
		adm1 = c("Federal Capital Territory", "Niger"),
		adm2 = c("Bwari", "Mokwa"),
		latitude = c(9.1538, 9.296),
		longitude = c(7.3220, 5.054),
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "IITA Nigeria research station coordinates"
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_isfresh <- NA
	# preprint snippet: single-row plots 3 m long
	d$plot_length <- 3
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
		severity_scale = "1-9"
	)

	d$management <- NULL
	d$plot_num <- NULL
	d$sds <- NULL

	carobiner::write_files(path, meta, d, long = long)
}
