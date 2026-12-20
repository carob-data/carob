# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plot_age: plot cultivation age class ("1-10 years" or ">=11 years")
# rotation_pattern: cropping rotation pattern (monoculture / crop-fallow / etc.)
# planting_timing: relative sowing time ("early" or "late")
# soil_depth_class: categorical soil depth ("<10 cm", "10-15 cm", ">=15 cm")
# soil_structure: qualitative topsoil structure description

carob_script <- function(path) {

"
Weed survey in various cropping systems in Madagascar (1999)

Characterization of weed communities in the cotton rotation (cotton, maize, cassava, groundnut) in South West Madagascar, within the framework of the PSO (Projet Sud-Ouest). Phytoecological study in abundance scale 1-9. This dataset covers 210 plant surveys for 140 weed species.
"

	issues <- "
	No coordinates in source; five SW Madagascar zone centroids (15 km uncertainty).
	Five Floristique cells are 11 or 22 (outside 1-9); weed_species_cover set NA.
	No code-to-Latin lookup; weed_species keeps 5-letter Amatrop/EPPO codes.
	Intensite_sarclage \"4 sarclages et plus\" mapped to weeding_times = 4.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, planting_date, harvest_date.
	210 on-farm weed surveys (1999) in cotton rotation, SW Madagascar (PSO).
	d = plot factors; long = species cover % from 1-9 abundance scale.
	Not processed: Facteurs: Auteur, Type_culture, Climat, Intensification (composite).
	Not processed: Duplicate txt exports and Méta Données sheet.
	"

	uri <- "doi:10.18167/DVN1/XZ4CBA"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "FOFIFA;CIRAD",
		publication = "https://agritrop.cirad.fr/490840/",
		project = "Projet Sud-Ouest",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "MAD-JA2-1999-DIV-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	get_row <- function(label) unname(unlist(r1[r1[[1]] == label, -1]))

	# 1-9 abundance scale to % cover (MAD-JA2-1999-DIV-AD-DOC.txt)
	rating_to_cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	cult <- tolower(trimws(as.character(get_row("Culture_origine"))))
	crop_map <- c(arachide="groundnut", cotonnier="cotton", "mais/manioc"="maize")
	prev_map <- c(
		arachide = "groundnut", cotonnier = "cotton", "jachère" = "none",
		"maïs" = "maize", mais = "maize", manioc = "cassava",
		"manioc-maïs" = "cassava;maize"
	)

	lab <- tolower(trimws(as.character(get_row("Labour"))))
	lp_method <- ifelse(lab == "zéro labour", "none", "ploughing")
	lp_tract <- c(
		"zéro labour" = "none",
		"charrue à traction bovine" = "animal",
		"labour au tracteur" = "tractor"
	)

	sarc <- tolower(trimws(as.character(get_row("Intensite_sarclage"))))
	weed_n <- c(
		"minimum (1 sarclage)" = 1L,
		"2 sarclages" = 2L,
		"3 sarclages" = 3L,
		"4 sarclages et plus" = 4L
	)

	drain_map <- c(
		faible = "poorly drained",
		moyen = "moderately well drained",
		fort = "well drained"
	)

	soil_map <- c(
		vertisols = "Vertisol",
		"sables roux hydromorphes" = "hydromorphic red sand",
		"sables roux typiques" = "typical red sand",
		"sols fersiallitiques" = "fersiallitic soil",
		"sables roux arenacés" = "arenaceous red sand"
	)

	depth_map <- c(
		"inférieur à 10 cm" = "<10 cm",
		"10 à 15 cm" = "10-15 cm",
		"15 cm et plus" = ">=15 cm"
	)

	age_map <- c(
		"1 à 1O ans" = "1-10 years",
		"1 à 10 ans" = "1-10 years",
		"11 ans et plus" = ">=11 years"
	)

	rot_map <- c(
		monoculture = "monoculture",
		"culture / jachère" = "crop/fallow",
		"même culture tous les 2- 4 ans" = "same crop every 2-4 years"
	)

	semis_map <- c("précoce"="early", tardive="late")
	stage_map <- c("début cycle"="early cycle", "fin cycle"="late cycle")
	struct_map <- c(
		"granuleux compact" = "granular compact",
		"sableux granuleux" = "sandy granular",
		"sableux" = "sandy",
		"pulvérulent" = "powdery"
	)
	fum <- tolower(trimws(as.character(get_row("Fumure"))))
	enh <- as.integer(as.numeric(get_row("Enherbement")))
	irr <- tolower(trimws(as.character(get_row("Irrigation"))))

	d <- data.frame(
		trial_id = names(r1)[-1],
		date = as.character(as.integer(as.numeric(get_row("Annee")))),
		country = "Madagascar",
		adm1 = "Atsimo-Andrefana",
		location = trimws(as.character(get_row("Lieu"))),
		site = trimws(as.character(get_row("Zone"))),
		crop = unname(crop_map[cult]),
		intercrops = ifelse(cult == "mais/manioc", "cassava", NA_character_),
		intercropped = cult == "mais/manioc",
		previous_crop = unname(prev_map[tolower(trimws(as.character(get_row("Precedent"))))]),
		growth_stage = unname(stage_map[tolower(trimws(as.character(get_row("Date_observation"))))]),
		planting_timing = unname(semis_map[tolower(trimws(as.character(get_row("Date_semis"))))]),
		plot_age = unname(age_map[trimws(as.character(get_row("Age_parcelle")))]),
		rotation_pattern = unname(rot_map[tolower(trimws(as.character(get_row("Assolement"))))]),
		irrigated = irr != "pluvial",
		irrigation_method = ifelse(irr == "pluvial", "none", NA_character_),
		fertilizer_used = fum == "fumure minérale",
		land_prep_method = lp_method,
		land_prep_traction = unname(lp_tract[lab]),
		weeding_done = TRUE,
		weeding_times = unname(weed_n[sarc]),
		soil_drainage = unname(drain_map[tolower(trimws(as.character(get_row("Drainage"))))]),
		soil_type = unname(soil_map[tolower(trimws(as.character(get_row("Type_sol"))))]),
		soil_depth_class = unname(depth_map[tolower(trimws(as.character(get_row("Profondeur_sol"))))]),
		soil_structure = unname(struct_map[tolower(trimws(as.character(get_row("Structure"))))]),
		weed_cover = rating_to_cover[match(enh, 1:9)],
		stress = "weeds",
		on_farm = TRUE,
		is_survey = TRUE
	)

	## SW Madagascar locality centroids (Atsimo-Andrefana)
	geo <- data.frame(
		location = c("Antseva", "Manombo", "Vineta", "Sakaraha", "Ankazoabo"),
		adm2 = c("Toliara II", "Toliara II", "Sakaraha", "Sakaraha", "Ankazoabo"),
		latitude = c(-22.6333, -22.9500, -23.0167, -22.9000, -22.2833),
		longitude = c(43.6167, 43.4667, 44.5167, 44.5333, 44.5167)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$geo_uncertainty <- 15000
	d$geo_source <- "GeoNames / Mindat (SW Madagascar locality centroids)"
	d$geo_from_source <- FALSE

	score <- as.matrix(r2[, -1])
	present <- which(!is.na(score) & score > 0, arr.ind=TRUE)
	sc <- as.integer(as.numeric(score[present]))
	long <- data.frame(
		trial_id = colnames(score)[present[, "col"]],
		weed_species = trimws(as.character(r2[[1]][present[, "row"]])),
		weed_species_cover = rating_to_cover[match(sc, 1:9)]
	)

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
