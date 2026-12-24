# R script for "carob"
# license: GPL (>=3)

## REJECTED
# All 40 records match the Coimbatore sheet in doi:10.21421/D2/WXOHFN on shared fields after treating blank cells and "NA" as missing.
# Seed weight is missing for 20 records in this standalone file but present in the combined sheet. The title says Rahuri; site attribution remains unresolved.

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea varietal trial (ICVT) - Desi Rahuri for Year 2015-16

This dataset contain the phenotypic data on Chickpea-desi improvement at Rahuri. The Chickpea breeding materials supplied by ICRISAT have been extensively used by Indian Chickpea breeding programs. These breeding materials directly or after further selections have led to release of 40 Chickpea cultivars in India. These cultivars have shown high impacts on the area and productivity of chickpea, particularly in southern and central India. Chickpea breeding program of ICRISAT supplied 2,669 samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker assisted backcross lines, near isogenic lines and other genotypes for evaluation by partners during 2015-16.  This phenotypic evaluation data was received from Rahuri. Trials from various locations were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the performance at respective locations     Experiment location on Google map
"

issues <- "
	All 40 records match the Coimbatore sheet in doi:10.21421/D2/WXOHFN on shared fields; 20 standalone seed-weight values are missing where the combined sheet has values. The title identifies Rahuri, so site attribution is unresolved.
	Description file says the test location is ICRISAT Patancheru; title location used.
"

notes <- "
	Trial season follows the workbook label.
	100-seed weight is converted from g to g per 1000 seeds where reported.
	Station coordinates are approximate gazetteer points.
	MISSING: planting and harvest dates, fertilizer rates, irrigation and yield moisture.
	NOT PROCESSED: entry number is a workbook identifier.
"

	uri <- "doi:10.21421/D2/YXAUVY"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 1,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-24",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 0
	)

	# Data file of ICVT Desi Rahuri 2015-16.xlsx
	f <- ff[basename(ff) == "Data file of ICVT Desi Rahuri 2015-16.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Final", fix_names = TRUE, na = "NA")

	# Plot numbers identify experimental units within this station trial.
	variety <- trimws(as.character(r$Entry.name))
	check <- grepl("\\(C\\)|\\(Ch\\)|\\(LC\\)|check", variety, ignore.case = TRUE)
	d <- data.frame(
		country = "India",
		location = "Rahuri",
		adm1 = "Maharashtra",
		adm2 = "Ahmadnagar",
		latitude = 19.387,
		longitude = 74.647,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "research station gazetteer",
		crop = "chickpea",
		variety = variety,
		variety_type = "desi",
		variety_traits = ifelse(check, "check", NA_character_),
		treatment = variety,
		rep = as.integer(r$Replication.number),
		plot_id = as.character(r$Plot.no),
		flowering_days = as.numeric(r$DFTFL_Count_day),
		maturity_days = as.numeric(r$TimMat_Count_day),
		seed_weight = as.numeric(r$SDWT_100Wgh_g) * 10,
		yield = as.numeric(r$SY_Comp_kgha),
		yield_part = "seed",
		trial_id = "Rahuri_2015-16",
		on_farm = FALSE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
