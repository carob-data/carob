# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# aflatoxin: aflatoxin concentration in groundnut kernels, ppb

carob_script <- function(path) {

"
Replicated Data for Advanced Breeding Lines Evaluated at Niger for Aflatoxin

Advanced Groundnut Breeding Lines Niger Aflatoxin
"

issues <- "
	The site is read from the file name AFVT-SA as Sadore, ICRISAT's only station in Niger; confirm this.
	The year of the trial is not stated anywhere. The companion file G2008.dta suggests 2008, but a file name is not evidence, so planting_date is not set.
	Air-dried or oven-dried is not stated for the pod and haulm yields, so yield_isfresh is not set.
	It is not stated whether the plants were inoculated with Aspergillus flavus or whether the contamination was natural.
	The susceptible check JL 24 has 2250, 957 and 234 ppb against 1.7-33 ppb; kept as reported.
	The design is not described. The plot numbers (101-117, 201-217, 301-317) and the three repetitions suggest randomized complete blocks, but that is not stated, nor is the plot size.
"

notes <- "
	Advanced groundnut breeding lines (15 ICGV lines, the resistant check 55-437 and the susceptible check JL 24; 17 entries in 3 repetitions, 51 plots) evaluated in Niger for aflatoxin contamination of the kernels.
	The column names are in French: \"Rendement gousses\" is pod yield and \"Rendement fanes\" is haulm yield; both were given in t/ha and converted to kg/ha.
	NOT PROCESSED, AFVT-SA.xls Sheet1: \"Entrées!\", the entry number 1-17, which is another name for the genotype.
	NOT PROCESSED, AFVT-SA.xls Sheet2 to Sheet5: empty.
	NOT PROCESSED, G2008.dta: all seven columns are identical to Sheet1 of AFVT-SA.xls, so it adds nothing.
"

	uri <- "doi:10.21421/D2/DBWPC4"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 2,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "aflatoxin;yield;y_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "AFVT-SA.xls"]
	r <- carobiner::read.excel(f, sheet = "Sheet1")
	nm <- names(r)

	d <- data.frame(
		country = "Niger",
		adm1 = "Tillabéri",
		location = "Sadoré",
		trial_id = "1",
		plot_id = as.character(r[[grep("^Plot", nm)]]),
		rep = as.integer(r[[grep("epetition", nm)]]),
		crop = "groundnut",
		variety = trimws(r[[grep("notype", nm)]]),
		pathogen = "Aspergillus flavus",
		aflatoxin = as.numeric(r[[grep("ppb", nm)]]),
		yield = as.numeric(r[[grep("gousses", nm)]]) * 1000,
		yield_part = "pod",
		y_residue = as.numeric(r[[grep("fanes", nm)]]) * 1000,
		on_farm = FALSE,
		is_survey = FALSE,
		# ICRISAT Sahelian Center, Sadoré-Say; the site itself is inferred from the file name
		# https://www.cgiar.org/locations/niger-icrisat-sahelian-center-sadore-say
		latitude = 13.2333,
		longitude = 2.2833,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "CGIAR research locations"
	)
	d$treatment <- d$variety

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
