# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pathotype: code of the pathogen pathotype or isolate that was inoculated (here Pg 45, Pg 53, Pg 56, Pg 118 and Pg 119 of Pyricularia grisea)

## NEW VALUES
# pathogen: Pyricularia grisea (anamorph of Magnaporthe grisea; already used as the pathogen of "blast" in values_disease.csv, but missing from values_pathogen.csv)

carob_script <- function(path) {

"
Evaluation of designated hybrid seed parents of Pearl millet for blast resistance

This database includes the research work carried out on evaluation of 160 Pearl millet seed parents designated in 1981 to 2011. The 160 B-lines were screened for for blast resistance under greenhouse conditions along with a resistant (ICMR 06444) and a susceptible (ICMB 95444) check against five pathotype-isolates (Pg 45, Pg 53, Pg 56, Pg 118 and Pg 119) of Magnaporthe grisea. Identified blast resistant B lines can be used as a parent for development of blast resistant hybrids in future.        Experiment location on Google Map
"

issues <- "
	Only 25 of the 160 lines were deposited, as means; the ANOVA file shows 160 x 5 x 3 observations were made.
	The screening was in a greenhouse; the Dataverse geographicUnit nevertheless gives a field block (BP 07) and there are no coordinates for the greenhouse itself.
	No planting date; the Dataverse time period (2014-06-14 to 2016-11-25) covers more than this experiment.
"

notes <- "
	MISSING: yield, yield_part, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	Greenhouse blast screening of pearl millet B-lines vs five Pyricularia grisea isolates at ICRISAT Patancheru (BP 07).
	The data are the extract of a table in the Indian Journal of Plant Protection (the file name refers to it); the paper could not be consulted.
	Blast reaction was scored on a 1-9 scale. The values are means over the three replicates, not single observations.
	ICMR 06444 is the resistant check and ICMB 95444 the susceptible check (mean score 8.0 against all five pathotypes); the other 23 entries are B-lines (seed parents).
	\"IICMB 97222\" was changed to \"ICMB 97222\"; all other entries use the ICMB prefix and there is no ICRISAT line with a double I.
	Coordinates are for the ICRISAT Patancheru research station from LLM memory; adm2 was not set because the district (Sangareddy since 2016, Medak before) could not be matched to GADM.
	NOT PROCESSED: ANOVA Evaluation of ... .xlsx (analysis of variance table only: df, SS, MSS, F); it is used here only to document the size of the original experiment.
	NOT PROCESSED: Metadata Evaluation of ... .docx (explains the abbreviations of the ANOVA table).
	NOT PROCESSED, from the IJPP extract: Mean (mean of the five pathotype scores of a line, can be recomputed).
"

	uri <- "doi:10.21421/D2/R4TFQF"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;pathotype",
		response_vars = "disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 60
	)

	f <- ff[basename(ff) == "IJPP extract evaluation of designated hybrid seed parents of Pearl millet for blast resistance.xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	cols <- c("Pyricularia grisea 45", "Pyricularia grisea 53", "Pyricularia grisea 56", "Pyricularia grisea 118", "Pyricularia grisea 119")
	codes <- c("Pg 45", "Pg 53", "Pg 56", "Pg 118", "Pg 119")
	n <- nrow(r)
	variety <- trimws(r$Entry)
	variety[variety == "IICMB 97222"] <- "ICMB 97222"
	vtype <- rep("breeding line", n)
	vtype[variety == "ICMR 06444"] <- "resistant check"
	vtype[variety == "ICMB 95444"] <- "susceptible check"

	d <- data.frame(
		variety = rep(variety, length(cols)),
		variety_pedigree = rep(trimws(r$Pedigree), length(cols)),
		variety_type = rep(vtype, length(cols)),
		pathotype = rep(codes, each = n),
		disease_severity = as.character(unlist(r[cols], use.names = FALSE))
	)
	d$treatment <- paste(d$variety, d$pathotype, sep = "_")
	d$crop <- "pearl millet"
	d$disease <- "blast"
	d$pathogen <- "Pyricularia grisea"
	d$severity_scale <- "1-9"
	d$stress <- "disease"
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$location <- "ICRISAT Patancheru"
	d$site <- "BP 07"
	d$longitude <- 78.275
	d$latitude <- 17.511
	d$geo_uncertainty <- 2000
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$trial_id <- "1"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
