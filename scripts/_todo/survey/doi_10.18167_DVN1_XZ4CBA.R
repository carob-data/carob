# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species
# weed_code: code of the source for weeds without a name (weed_species is "unknown")
# field_age: class of the number of years that the field has been cultivated
# rotation_pattern: type of crop rotation
# planting_timing: planting time relative to the season (early, normal, late)
# soil_depth_class: class of the soil depth
# soil_structure: structure of the topsoil

carob_script <- function(path) {

"
Weed survey in various cropping systems in Madagascar (1999)

Characterization of weed communities in the cotton rotation (cotton, maize, cassava, groundnut) in South West Madagascar, within the framework of the PSO (Projet Sud-Ouest). Phytoecological study in abundance scale 1-9. This dataset covers 210 plant surveys for 140 weed species.
"

issues <- "
	Coordinates are for the zones, not for the fields
	Five species scores are outside the scale of 1 to 9 (11 and 22); weed_species_cover is NA
	74 of the 140 species codes have no name in the sister datasets
"

notes <- "
	105 fields were visited twice, early and late in the season; plot_id is the zone and the number of the field
	\"4 weedings and more\" is weeding_times 4
	NOT PROCESSED: intensification (combines crop, fertilizer and ploughing), climate
"

	uri <- "doi:10.18167/DVN1/XZ4CBA"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "CIRAD;FOFIFA",
		publication = "https://agritrop.cirad.fr/490840/;https://agritrop.cirad.fr/486005/",
		project = "Projet Sud-Ouest",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "MAD-JA2-1999-DIV-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])

	# mid-class cover (%) of the abundance scores 1 to 9 (Méta Données)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	crops <- c("arachide"="groundnut", "cotonnier"="cotton", "mais/manioc"="maize", "maïs"="maize", "manioc"="cassava", "manioc-maïs"="cassava;maize", "jachère"="none")
	age <- c("1 à 1O ans"="1-10 years", "11 ans et plus"=">10 years")
	rotation <- c("monoculture"="monoculture", "culture / jachère"="crop and fallow", "même culture tous les 2- 4 ans"="same crop every 2-4 years")
	depths <- c("inférieur à 10 cm"="<10 cm", "10 à 15 cm"="10-15 cm", "15 cm et plus"=">15 cm")
	structures <- c("granuleux compact"="compact granular", "pulvérulent"="powdery", "sableux"="sandy", "sableux granuleux"="sandy granular")
	drainage <- c("faible"="poorly drained", "moyen"="moderately well drained", "fort"="well drained")
	soils <- c("vertisols"="vertisol", "sables roux hydromorphes"="hydromorphic red sand", "sables roux typiques"="typical red sand", "sols fersiallitiques"="fersiallitic", "sables roux arenacés"="arenaceous red sand")
	traction <- c("zéro labour"="none", "charrue à traction bovine"="animal", "labour au tracteur"="tractor")
	weeding <- c("minimum (1 sarclage)"=1L, "2 sarclages"=2L, "3 sarclages"=3L, "4 sarclages et plus"=4L)

	zone <- substr(r$Zone, 6, 6)
	visit <- rep(1:2, each=105)

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		plot_id = paste0(zone, ave(visit, visit, zone, FUN=seq_along)),
		order = visit,
		country = "Madagascar",
		adm1 = "Atsimo-Andrefana",
		location = r$Lieu,
		date = as.character(as.integer(r$Annee)),
		growth_stage = c("Début cycle"="early cycle", "Fin cycle"="late cycle")[r$Date_observation],
		crop = unname(crops[r$Culture_origine]),
		intercrops = ifelse(r$Culture_origine == "mais/manioc", "cassava", NA),
		intercropped = r$Culture_origine == "mais/manioc",
		previous_crop = unname(crops[r$Precedent]),
		rotation_pattern = unname(rotation[r$Assolement]),
		planting_timing = c("précoce"="early", "tardive"="late")[r$Date_semis],
		field_age = unname(age[r$Age_parcelle]),
		soil_type = unname(soils[r$Type_sol]),
		soil_structure = unname(structures[r$Structure]),
		soil_depth_class = unname(depths[r$Profondeur_sol]),
		soil_drainage = unname(drainage[r$Drainage]),
		irrigated = FALSE,
		irrigation_method = "none",
		fertilizer_used = r$Fumure == "fumure minérale",
		fertilizer_type = ifelse(r$Fumure == "fumure minérale", "unknown", "none"),
		land_prep_method = ifelse(r$Labour == "zéro labour", "none", "ploughing"),
		land_prep_traction = unname(traction[r$Labour]),
		weeding_done = TRUE,
		weeding_times = unname(weeding[r$Intensite_sarclage]),
		weed_cover = cover[as.numeric(r$Enherbement)],
		stress = "weeds",
		on_farm = TRUE,
		is_survey = TRUE
	)

	geo <- data.frame(
		location = c("Ankazoabo", "Antseva", "Manombo", "Sakaraha", "Vineta"),
		longitude = c(44.5167, 43.6167, 43.4667, 44.5264, 44.2579),
		latitude = c(-22.2833, -22.6333, -22.9500, -22.9106, -23.0560),
		geo_uncertainty = 15000,
		geo_source = "GeoNames",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	score <- as.matrix(r2[,-1])
	i <- which(score > 0, arr.ind=TRUE)
	long <- data.frame(
		trial_id = colnames(score)[i[,2]],
		code = trimws(r2[[1]][i[,1]]),
		weed_species_cover = cover[score[i]]
	)

	# The workbook has codes only. The names come from the species lists in the sister datasets
	# EVCQFR, H7AJUK, MWLOQ0, NQYPEY, VUFFWE and ZH4W5M. Codes that these do not have are kept.
	spp <- data.frame(matrix(c(
		"ACNHI", "Acanthospermum hispidum", "Asteraceae", "ACYAS", "Achyranthes aspera", "Amaranthaceae",
		"ALZRU", "Alysicarpus rugosus", "Fabaceae", "AMACH", "Amaranthus hybridus", "Amaranthaceae",
		"AMASP", "Amaranthus spinosus", "Amaranthaceae", "AMAVI", "Amaranthus viridis", "Amaranthaceae",
		"ARGME", "Argemone mexicana", "Papaveraceae", "BIDPI", "Bidens pilosa", "Asteraceae",
		"BOEDI", "Boerhavia diffusa", "Nyctaginaceae", "BOEER", "Boerhavia erecta", "Nyctaginaceae",
		"BRADE", "Brachiaria deflexa", "Poaceae", "BRAER", "Brachiaria eruciformis", "Poaceae",
		"CASMI", "Chamaecrista mimosoides", "Fabaceae", "CASOB", "Senna obtusifolia", "Fabaceae Caesalpiniaceae",
		"CASOC", "Senna occidentalis", "Fabaceae", "CCHBI", "Cenchrus biflorus", "Poaceae",
		"CCHEC", "Cenchrus echinatus", "Poaceae", "CEOAR", "Celosia argentea", "Amaranthaceae",
		"CEOTR", "Celosia trigyna", "Amaranthaceae", "CLEVI", "Cleome viscosa", "Cleomaceae",
		"COMBE", "Commelina benghalensis", "Commelinaceae", "CRGAE", "Corchorus aestuans", "Malvaceae",
		"CVTRE", "Crotalaria retusa", "Fabaceae", "CYNDA", "Cynodon dactylon", "Poaceae",
		"CYPHP", "Cyperus haspan", "Cyperaceae", "CYPRO", "Cyperus rotundus", "Cyperaceae",
		"DEDTO", "Desmodium tortuosum", "Fabaceae", "DIGHO", "Digitaria horizontalis", "Poaceae",
		"ECHCO", "Echinochloa colona", "Poaceae", "ELEIN", "Eleusine indica", "Poaceae",
		"EPHHI", "Euphorbia hirta", "Euphorbiaceae", "EPHHY", "Euphorbia hypericifolia", "Euphorbiaceae",
		"EPHPT", "Euphorbia prostrata", "Euphorbiaceae", "ERAAM", "Eragrostis amabilis", "Poaceae",
		"ERAAS", "Eragrostis aspera", "Poaceae", "GLOSI", "Gloriosa superba", "Colchicaceae",
		"HEOIN", "Heliotropium indicum", "Boraginaceae", "HIBAS", "Hibiscus asper", "Malvaceae",
		"HPYSP", "Hyptis spicigera", "Lamiaceae", "HYBEN", "Hybanthus enneaspermus", NA,
		"INDHI", "Indigofera hirsuta", "Fabaceae", "INDTI", "Indigofera tinctoria", "Fabaceae",
		"LACIN", "Lactuca indica", "Asteraceae", "LEONE", "Leonotis nepetifolia", NA,
		"MEOCO", "Melochia corchorifolia", "Malvaceae", "MOLNU", "Paramollugo nudicaulis", "Molluginaceae",
		"OLDCO", "Oldenlandia corymbosa", "Rubiaceae", "PANRP", "Urochloa reptans", "Poaceae",
		"PESPO", "Pennisetum polystachion", "Poaceae", "PHSLY", "Macroptilium lathyroides", "Fabaceae",
		"POROL", "Portulaca oleracea", "Portulacaceae", "PTNHY", "Parthenium hysterophorus", "Asteraceae",
		"RHNMI", "Rhynchosia minima", "Fabaceae", "RHYRE", "Melinis repens", NA,
		"RIICO", "Ricinus communis", "Euphorbiaceae", "ROOEX", "Rottboellia cochinchinensis", "Poaceae",
		"SETPU", "Setaria pumila", "Poaceae", "SIDAC", "Sida acuta", "Malvaceae",
		"SIDCO", "Sida cordifolia", "Malvaceae", "SIDRH", "Sida rhombifolia", "Malvaceae",
		"SORVE", "Sorghum arundinaceum", "Poaceae", "TEPLI", "Tephrosia linearis", "Fabaceae",
		"TRHZE", "Trichodesma zeylanicum", "Boraginaceae", "TRQPR", "Tridax procumbens", "Asteraceae",
		"TRTPO", "Trianthema portulacastrum", "Aizoaceae", "WALAM", "Waltheria indica", "Malvaceae"
	), ncol=3, byrow=TRUE))
	colnames(spp) <- c("code", "weed_species", "weed_family")
	long <- merge(long, spp, by="code", all.x=TRUE)
	i <- is.na(long$weed_species)
	long$weed_species[i] <- "unknown"
	long$weed_code <- NA_character_
	long$weed_code[i] <- long$code[i]
	long$code <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
