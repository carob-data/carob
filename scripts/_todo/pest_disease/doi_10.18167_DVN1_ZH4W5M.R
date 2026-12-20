# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Weed surveys in food crops in Center-East Côte d'Ivoire (2011-2014)

Inventory of weeds of food crops (cassava, maize, okra) in the Center-East of Côte d'Ivoire from 2011 to 2014. Rating in abundance index 1-5 transformed into scale 1-9. This dataset covers 140 plant surveys for 389 weed species.
"

	issues <- "
	Abstract says 140 surveys / 389 spp; data have 240 plots (2011) and 366 spp.
	Crop species unrecorded (Culture_origine = vivrier); crop = \"unknown\".
	Coordinates approximated as Dimbokro-Bongouanou midpoint (30 km uncertainty).
	Three EPPO codes (DAGWE, MZUBN, SCPRU) lack Latin names; kept as codes.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, weed_cover, planting_date, harvest_date.
	240 on-farm weed surveys in rainfed food crops, Dimbokro-Bongouanou area
	(Center-East Côte d'Ivoire). d = plot metadata; long = species cover %.
	Not processed: Facteurs: Auteur, Type_culture, Intensification, Climat (constants).
	Not processed: Duplicate txt exports and Méta Données sheet.
	"

	uri <- "doi:10.18167/DVN1/ZH4W5M"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "UFHB;CIRAD",
		publication = NA,
		project = "Amatrop",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "CDI-AWA-2011-VIV-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs")
	r2 <- carobiner::read.excel(f, sheet="Floristique")
	r3 <- carobiner::read.excel(f, sheet="Données d'origine", col_names=FALSE)

	get_row <- function(label) unname(unlist(r1[r1[[1]] == label, -1]))

	# 1-9 abundance scale to % cover (CDI-AWA-2011-VIV-AD-DOC.txt)
	rating_to_cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	irr <- tolower(trimws(as.character(get_row("Irrigation"))))

	d <- data.frame(
		trial_id = names(r1)[-1],
		date = as.character(as.integer(as.numeric(get_row("Annee")))),
		country = "Côte d'Ivoire",
		adm1 = "Lacs",
		location = trimws(as.character(get_row("Lieu"))),
		crop = "unknown",
		land_use = "food crops",
		irrigated = irr != "pluvial",
		irrigation_method = ifelse(irr == "pluvial", "none", NA_character_),
		stress = "weeds",
		on_farm = TRUE,
		is_survey = TRUE
	)

	# Midpoint between Dimbokro (6.647, -4.705) and Bongouanou (6.652, -4.204)
	d$latitude <- 6.649
	d$longitude <- -4.455
	d$geo_uncertainty <- 30000
	d$geo_source <- "Midpoint of GeoNames Dimbokro and Bongouanou"
	d$geo_from_source <- FALSE

	## Species lookup (EPPO code -> Latin name) from "Données d'origine"
	hdr <- which(trimws(as.character(r3[[2]])) == "code EPPO")[1]
	spp <- data.frame(
		code = trimws(as.character(r3[[2]][(hdr + 2):nrow(r3)])),
		weed_species = trimws(as.character(r3[[1]][(hdr + 2):nrow(r3)]))
	)
	spp <- spp[!is.na(spp$code) & nzchar(spp$code), ]
	spp <- spp[!duplicated(spp$code), ]

	score <- as.matrix(r2[, -1])
	present <- which(!is.na(score) & score > 0, arr.ind=TRUE)
	long <- data.frame(
		trial_id = colnames(score)[present[, "col"]],
		code = trimws(as.character(r2[[1]][present[, "row"]])),
		weed_species_cover = rating_to_cover[match(as.integer(as.numeric(score[present])), 1:9)]
	)
	long <- merge(long, spp, by="code", all.x=TRUE)
	miss <- is.na(long$weed_species) | !nzchar(long$weed_species)
	long$weed_species[miss] <- long$code[miss]
	long$code <- NULL

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
