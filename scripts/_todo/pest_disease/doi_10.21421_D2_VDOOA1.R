# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# pathogen: Pigeonpea sterility mosaic virus (already used as the pathogen of "sterility mosaic" in values_disease.csv, but missing from values_pathogen.csv)

carob_script <- function(path) {

"
Data on multi-environment field testing to identify broad, stable resistance to sterility mosaic disease of Pigeonpea

Sterility mosaic disease (SMD) caused by Pigeonpea sterility mosaic virus and vectored by the eriophyid mite is a serious disease of pigeonpea in almost all pigeonpea-growing areas. In this context, total 976 Pigeonpea genotypes including germplasm accessions and breeding lines was evaluated for SMD resistance under artificial epiphytotic conditions in a disease nursery at ICRISAT, Patancheru during 2003/2004. Based on this evaluation, a set of 166 Pigeonpea genotypes with high levels of SMD resistance was selected and again evaluated for 3 years during 2004/2005–2006/2007 in a disease nursery at Patancheru. Finally, a Pigeonpea Sterility Mosaic Disease Nursery (PSMDN) of the 28 genotypes with the most resistance against SMD was established for multi-environment evaluation. At Bangalore, Dholi and Rahuri locations, all genotypes were susceptible to SMD with mean disease incidence of 71.1, 50.4 and 32.6 % respectively. However, most of the genotypes were resistant at four locations, Akola, Badnapur, Patancheru, and Vamban, and moderately resistant at Coimbatore. The GGE biplot analysis explained about 67.26 % of total variation and identified four genotypes (ICPLs 20094, 20106, 20098, 20115) as the most stable and resistant to SMD.         Experiment locations on Google Map :       ICRISAT - BP 14B         ICRISAT - BIL 7         Akola          Badnapur         Bangalore         Coimbatore         Dholi         Rahuri         Vamban
"

issues <- "
	Vamban 76°49'E falls in Kerala; read as 78°49'E, the research centre at Vamban in Tamil Nadu.
	Badnapur 19°23'N duplicates Rahuri and falls 55 km south of Badnapur; replaced with 19°52'N.
	Artificial and natural inoculation were both used (metadata), but which was used at which site is not stated in the workbook.
	The trial year (2007 or 2008) is used as the planting date; no planting or harvest dates are given and the paper could not be consulted.
	adm2 was not set because the district names could not be checked against GADM here.
"

notes <- "
	MISSING: yield, yield_part, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	Multi-environment sterility mosaic disease nursery (PSMDN) with 28 resistant pigeonpea genotypes and the susceptible check ICP 2376, two replicates, at eight locations in 2007 and 2008 (Sharma et al. 2015).
	All columns of the workbook are processed: the eight location columns are reshaped to rows (116 rows x 8 locations = 928 records), Year to planting_date, Genotype to variety and Replication number to rep.
	The location name \"Banglore\" was changed to \"Bangalore\". The Dataverse metadata place Dholi in Gujarat, but 25°59'N, 85°35'E is Dholi in Muzaffarpur district, Bihar, so adm1 was set to Bihar.
	Coordinates are the DMS of the geographicUnit field of the Dataverse metadata, which are repeated in the metadata docx; the Dataverse bounding box was not used.
	For Patancheru the metadata name two research fields (BP 14B and BIL 7) and the docx names BIL 7; neither can be linked to a row, so site was not set.
	The vector of the disease is the eriophyid mite Aceria cajani, but no mite counts were recorded, so no pest variable was added.
	NOT PROCESSED: Metadata-Multi-Environment field testing to identify stable resistance.docx (site coordinates and a note on the mode of inoculation, both used above).
"

	uri <- "doi:10.21421/D2/VDOOA1"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 1,
		data_organization = "ICRISAT",
		publication = "doi:10.1007/s10327-015-0585-z",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "disease_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Multi-environment field testing to identify stable resistance.xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	sites <- c("Akola", "Badnapur", "Banglore", "Coimbatore", "Dholi", "Rahuri", "Patancheru", "Vamban")
	one <- function(site) {
		data.frame(
			planting_date = as.character(r$Year),
			variety = trimws(r$Genotype),
			rep = as.integer(r[["Replication number"]]),
			location = site,
			disease_incidence = as.character(round(as.numeric(r[[site]]), 2))
		)
	}
	d <- do.call(rbind, lapply(sites, one))
	d$location[d$location == "Banglore"] <- "Bangalore"
	d$variety_type <- ifelse(d$variety == "ICP 2376", "susceptible check", NA_character_)
	d$treatment <- d$variety
	d$crop <- "pigeon pea"
	d$disease <- "sterility mosaic"
	d$pathogen <- "Pigeonpea sterility mosaic virus"
	d$stress <- "disease"
	d$country <- "India"
	d$trial_id <- paste(d$location, d$planting_date, sep = "_")
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	# DMS from the geographicUnit field of the Dataverse metadata (repeated in the metadata docx),
	# with the latitude of Badnapur and the longitude of Vamban corrected (see issues)
	geo <- data.frame(
		location = c("Akola", "Badnapur", "Bangalore", "Coimbatore", "Dholi", "Rahuri", "Patancheru", "Vamban"),
		adm1 = c("Maharashtra", "Maharashtra", "Karnataka", "Tamil Nadu", "Bihar", "Maharashtra", "Telangana", "Tamil Nadu"),
		latitude = c(20 + 42/60, 19 + 52/60, 12 + 58/60, 10 + 59/60, 25 + 59/60, 19 + 23/60, 17 + 31/60, 10 + 25/60),
		longitude = c(76 + 59/60, 75 + 43/60, 77 + 35/60, 76 + 57/60, 85 + 35/60, 74 + 42/60, 78 + 15/60, 78 + 49/60),
		geo_from_source = c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
		geo_uncertainty = c(2000, 5000, 2000, 2000, 2000, 2000, 2000, 5000),
		geo_source = c("Dataverse geographicUnit DMS", "Dataverse geographicUnit DMS longitude; latitude from LLM memory",
			rep("Dataverse geographicUnit DMS", 5), "Dataverse geographicUnit DMS, longitude 76 degrees corrected to 78 degrees")
	)
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
