# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pathotype: Magnaporthe/Pyricularia grisea pathotype-isolate code (Pg 45, Pg 53, Pg 56, Pg 118, Pg 119)

## NEW VALUES
# pathogen: Pyricularia grisea (anamorph of Magnaporthe grisea)

carob_script <- function(path) {

"
Evaluation of designated hybrid seed parents of Pearl millet for blast resistance

This database includes the research work carried out on evaluation of 160 Pearl millet seed parents designated in 1981 to 2011. The 160 B-lines were screened for for blast resistance under greenhouse conditions along with a resistant (ICMR 06444) and a susceptible (ICMB 95444) check against five pathotype-isolates (Pg 45, Pg 53, Pg 56, Pg 118 and Pg 119) of Magnaporthe grisea. Identified blast resistant B lines can be used as a parent for development of blast resistant hybrids in future.        Experiment location on Google Map
"

	issues <- "
	Only 25-line mean extract provided; replicate scores for 160 B-lines × 5 pathotypes × 3 reps not deposited.
	Greenhouse screening (allowed for variety-trait experiments); sowing date unreported (Dataverse window 2014-2016).
	"

	notes <- "
	Missing: yield, yield_part, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	Greenhouse blast screening of pearl millet B-lines vs five Pyricularia grisea isolates at ICRISAT Patancheru (BP 07).
	Publication (no DOI found): Yella Goud et al. (2016), Indian Journal of Plant Protection 44(1): 83-87.
	Scores on 1-9 blast scale; typo \"IICMB 97222\" corrected to \"ICMB 97222\" (confirmed in paper).
	Coords: estimated ICRISAT Patancheru station (geo_from_source = FALSE).
	Not processed: ANOVA ...xlsx: ANOVA summary only (DF, SS, MSS, F), not plot observations.
	Not processed: IJPP extract Mean column (mean of five pathotype scores per line).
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
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "IJPP extract evaluation of designated hybrid seed parents of Pearl millet for blast resistance.xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	cols <- c("Pyricularia grisea 45", "Pyricularia grisea 53", "Pyricularia grisea 56", "Pyricularia grisea 118", "Pyricularia grisea 119")
	codes <- c("Pg 45", "Pg 53", "Pg 56", "Pg 118", "Pg 119")
	n <- nrow(r)
	variety <- trimws(r$Entry)
	# Fix spelling typo in row 4 ("IICMB 97222" -> "ICMB 97222", confirmed in Yella Goud et al. 2016)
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
	# Estimated ICRISAT Patancheru station coordinates
	d$longitude <- 78.275
	d$latitude <- 17.511
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"
	d$geo_from_source <- FALSE
	d$trial_id <- "1"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
