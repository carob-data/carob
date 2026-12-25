# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Counts of arthropods in traps, in an experiment with flower strips. The crop of each trap (maize or wheat) is not recorded, and there are no yields.
# The same script, with another group, is in _rejected/survey.

## NEW VARIABLES
# flower_strip_distance: distance of the Malaise trap from the flower strip (m).
# trap_days: number of days the Malaise trap remained active for sampling (days).
# functional_group: ecological functional group assigned to the captured arthropod taxon.

carob_script <- function(path) {

"
Replication Data for: Arthropods caught using malaise traps in maize and wheat in El Batan and CENEB

The database contains data on arthropods caught using Malaise traps in maize and wheat fields planted with flower strips across two agro-ecological regions of Mexico: El Batán in Estado de México, and Campo Experimental Norman E. Borlaug (CENEB) in Ciudad Obregón, Sonora. Over three years (2021-2024), arthropods were sampled regularly at five distances from the flower strips using Malaise traps, and were assigned to taxonomic and functional groups.
"

issues <- "
	Rows do not indicate whether a Malaise trap was in a maize or wheat field, so crop cannot be assigned.
	Raw Data sheet has 3,581 exact duplicate rows (deduplicated) plus 1,309 pairs sharing Site/Date/Plot/Distance/Replicate/Taxonomical_group with different counts; pairs kept unresolved.
	Coordinates not in the workbook; CIMMYT El Batan and CENEB georeferenced from station names.
"

notes <- "
	Missing: crop, yield, yield_moisture, yield_part, irrigated, K_fertilizer, N_fertilizer, P_fertilizer, planting_date, harvest_date.
	Malaise-trap arthropod counts at five distances from flower strips in maize and wheat at CIMMYT El Batan and CENEB, 2021-2024.
	Taxonomic family/group in insect_species; captured individuals (including 0) in insect_abundance. Distance 0 m is inside the flower strip.
	Not processed: Overview sheet: workbook metadata and column definitions only.
"

	uri <- "doi:10.71682/10549348"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "flower_strip_distance",
		response_vars = "insect_abundance",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Mexico Arthropod Biodiversity Dataset (2021-2024).xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Data", na=c("", "NA"))

	# Approximate CIMMYT station coordinates (no GPS in workbook)
	sites <- data.frame(
		site_key = c("El_Batan", "CENEB"),
		country = c("Mexico", "Mexico"),
		adm1 = c("México", "Sonora"),
		adm2 = c("Texcoco", "Cajeme"),
		location = c("El Batán", "Ciudad Obregón"),
		site = c("CIMMYT El Batán", "CENEB"),
		latitude = c(19.530, 27.369),
		longitude = c(-98.849, -109.931),
		elevation = c(2249, 38),
		geo_uncertainty = c(1500, 1500),
		geo_source = c("CIMMYT El Batan research station", "CIMMYT CENEB research station")
	)

	# Clean trailing spaces and non-breaking spaces in taxonomic and functional group names
	clean_txt <- function(x) {
		x <- gsub("\u00a0", " ", as.character(x), fixed=TRUE)
		x <- trimws(x)
		x[!nzchar(x)] <- NA_character_
		x
	}

	d1 <- data.frame(
		site_key = clean_txt(r1$Site),
		trial_id = paste(clean_txt(r1$Site), as.integer(r1$Year), sep="_"),
		plot_id = as.character(as.integer(r1$Plot)),
		rep = as.integer(r1$Replicate),
		date = as.character(as.Date(r1$Date)),
		flower_strip_distance = as.numeric(r1$Distance),
		treatment = paste0(as.numeric(r1$Distance), " m"),
		trap_days = as.numeric(r1$Days),
		functional_group = clean_txt(r1$Functional_group),
		insect_species = clean_txt(r1$Taxonomical_group),
		insect_abundance = as.character(as.integer(r1$Number)),
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	# Drop 3,581 exact duplicate rows present in the raw workbook
	d1 <- d1[!duplicated(d1), ]
	d <- merge(d1, sites, by="site_key", all.x=TRUE, sort=FALSE)
	d$site_key <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
