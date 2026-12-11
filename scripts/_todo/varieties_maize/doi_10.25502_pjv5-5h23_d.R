# R script for "carob"
# license: GPL (>=3)

## NOTES
# Field phenotypes of 250 BC1S1 progenies (TZdEI 352 x TZEI 811 backcrossed to TZEI 811) and their two parental lines (each entered 3 times as entries 251-256) under artificial Striga infestation at Abuja (ABSTR) and Mokwa (MOSTR), 2019-2020 (16 x 16 lattice, 2 reps).
# YIELD is grain yield in kg/ha. No grain-moisture column is provided.
# Striga damage ratings (RAT1 at 8 WAP, RAT2 at 10 WAP) are stored in long as weed_severity (weed_species = "Striga hermonthica", DAP = 56 and 70).
# Parents TZdEI 352 and TZEI 811 are coded as variety_type "inbred line" (with variety_traits = "parent"); progenies are "BC1S1".
# The companion QTL paper (Badu-Apraku et al. 2023, doi:10.3389/fgene.2023.1012460) describes a related 223 F2:3 population (TZdEI 352 x TZEI 916), not this 250 BC1S1 population, so its plot size and management constants were not applied here.

## ISSUES
# column_dictionary.csv mixes metadata from a related F2:3 study (223 F2:3 lines, 1918 markers) with this BC1S1 dataset (250 BC1S1 lines, 13392 markers in the SNP file).
# Plot area is not reported for this BC1S1 trial, so emerged Striga counts per plot (CO1, CO2) could not be converted to per-ha weed_density.
# Coordinates for Abuja and Mokwa were assigned from IITA Nigeria station locations (geo_from_source = FALSE); metadata coverage point was not used.
# RAT1 is missing for all 2020 plots and CO1 for all 2020 Mokwa plots; these are Striga-infested trials so gaps reflect unrecorded observations.
# Two 2020 Abuja plots have ear_aspect (E_ASPIN) = 76 and 85 on a 1-9 scale (likely data-entry typos), and one 2019 Mokwa plot has ear_height = 5 cm (plant_height = 130 cm); left as recorded.
# Twenty-nine plots have yield = 0 kg/ha under Striga infestation; left as recorded.

## NEW VARIABLES
# ear_plant: ears per plant on Striga-infested plots (EPPIN, dimensionless).

## MISSING
# harvest_date, yield_moisture, irrigated, on_farm, N_fertilizer, P_fertilizer, K_fertilizer.

## NOT PROCESSED
# mapping-quantitative-hermonthica_pheno.csv, ID: row number.
# mapping-quantitative-hermonthica_pheno.csv, ENV: environment index (1-4), captured by location x year in trial_id.
# mapping-quantitative-hermonthica_pheno.csv, CO1, CO2: emerged Striga plants per plot at 8 and 10 WAP; plot area unknown so not converted to per-ha weed_density.
# mapping-quantitative-hermonthica_pheno.csv, STRC0_1, STRC0_2: ln(count + 1) transformations of CO1 and CO2.
# mapping-quantitative-hermonthica-resistance.csv: 13,392 DArTseq SNP markers across 237 lines (allele matrix 0/1/2/-); genomic data, not field measurements.
# column_dictionary.csv: codebook used to verify phenotype columns.


carob_script <- function(path) {

"
Phenotypic dataset involving BC1S1 progenies and their parental lines

Stress Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/pjv5-5h23/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Stress Tolerant Maize for Africa (STMA) Phase II",
		design = "16 x 16 lattice, 2 replicates",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;asi;plant_height;ear_height;husk;ear_aspect;ear_plant;weed_severity",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0,
		notes = NA
	)

	f <- ff[basename(ff) == "mapping-quantitative-hermonthica_pheno.csv"]
	r <- read.csv(f, na.strings = c("", "NA"))

	loc <- c(ABSTR = "Abuja", MOSTR = "Mokwa")[trimws(as.character(r$LOC))]
	variety <- trimws(as.character(r$Pedigree))
	is_parent <- variety %in% c("TZdEI 352", "TZEI 811")

	d <- data.frame(
		record_id = as.integer(r$ID),
		trial_name = trimws(as.character(r$TRIAL)),
		location = unname(loc),
		planting_date = as.character(r$YEAR),
		plot_num = as.character(r$Plot),
		rep = as.integer(r$Rep),
		block_id = as.character(r$Block),
		variety_code = as.character(r$Entry),
		variety = variety,
		variety_pedigree = variety,
		variety_type = ifelse(is_parent, "inbred line", "BC1S1"),
		variety_traits = ifelse(is_parent, "parent", NA_character_),
		treatment = variety,
		yield = as.numeric(r$YIELD),
		asi = as.numeric(r$ASI),
		plant_height = as.numeric(r$PLHT),
		ear_height = as.numeric(r$EHT),
		husk = as.character(r$HUSK),
		ear_aspect = as.numeric(r$E_ASPIN),
		ear_plant = as.numeric(r$EPPIN),
		crop = "maize",
		yield_part = "grain",
		yield_isfresh = NA,
		stress = "striga",
		striga_trial = TRUE,
		striga_infected = TRUE,
		borer_trial = FALSE,
		is_survey = FALSE
	)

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
	d <- d[order(d$record_id), ]
	d$trial_id <- paste(d$location, d$planting_date, sep = "_")
	d$plot_id <- paste(d$trial_id, d$plot_num, sep = "_")
	d$plot_num <- NULL

	# Striga damage ratings at 8 WAP (56 DAP) and 10 WAP (70 DAP) as weed_severity
	long <- data.frame(
		record_id = rep(as.integer(r$ID), 2),
		DAP = rep(c(56L, 70L), each = nrow(r)),
		weed_species = "Striga hermonthica",
		weed_severity = as.character(c(r$RAT1, r$RAT2)),
		severity_scale = "1-9"
	)
	long <- long[!is.na(long$weed_severity), ]

	carobiner::write_files(path, meta, d, long = long)
}
