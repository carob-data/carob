# R script for "carob"
# license: GPL (>=3)

## REJECTED
# All 40 records match the Nandyal sheet in doi:10.21421/D2/WXOHFN after treating blank cells and the text "NA" as missing.
# The combined sheet has 20 additional records from replication 3.

carob_script <- function(path) {

"Phenotypic evaluation data of International Chickpea varietal trial (ICVT) - Desi Patancheru for Year 2015-16

This dataset contain the phenotypic data on Chickpea-desi improvement at Patancheru. The Chickpea breeding materials supplied by ICRISAT have been extensively used by Indian Chickpea breeding programs. These breeding materials directly or after further selections have led to release of 40 Chickpea cultivars in India. These cultivars have shown high impacts on the area and productivity of chickpea, particularly in southern and central India. Chickpea breeding program of ICRISAT supplied 2,669 samples of breeding materials, which included advanced breeding lines, varieties, segregating populations, marker assisted backcross lines, near isogenic lines and other genotypes for evaluation by partners during 2015-16.  This phenotypic evaluation data was received from Patancheru. Trials from various locations were analyzed individually. Scientists can select entries for further evaluation and use them in the breeding programs based on the performance at respective locations.     Experiment location on Google map
"

issues <- "
	All 40 records match the Nandyal sheet in doi:10.21421/D2/WXOHFN after treating blank cells and the text "NA" as missing; the combined sheet has 20 additional replication-3 records.
	Description file says the test location is ICRISAT Patancheru; title location used.
"

notes <- "
	Trial season follows the workbook label.
	100-seed weight is converted from g to g per 1000 seeds where reported.
	Station coordinates are approximate gazetteer points.
	MISSING: planting and harvest dates, fertilizer rates, irrigation and yield moisture.
	NOT PROCESSED: entry number is a workbook identifier.
"

	uri <- "doi:10.21421/D2/5AWIKE"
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
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "GPT-6 Luna",
		carob_completion = 80,
		carob_effort = 0
	)

	# Data file of ICVT Desi Patancheru 2015-16.xlsx
	f <- ff[basename(ff) == "Data file of ICVT Desi Patancheru 2015-16.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Final", fix_names = TRUE, na = "NA")

	# Plot numbers identify experimental units within this station trial.
	variety <- trimws(as.character(r$Entry.name))
	check <- grepl("\\(C\\)|\\(Ch\\)|\\(LC\\)|check", variety, ignore.case = TRUE)
	d <- data.frame(
		country = "India",
		location = "Patancheru",
		adm1 = "Telangana",
		adm2 = "Medak",
		latitude = 17.511,
		longitude = 78.275,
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
		plant_height = as.numeric(r$PLHGT_Av_cm),
		seed_weight = as.numeric(r$SDWT_100Wgh_g) * 10,
		yield = as.numeric(r$SY_Comp_kgha),
		yield_part = "seed",
		trial_id = "Patancheru_2015-16",
		on_farm = FALSE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
