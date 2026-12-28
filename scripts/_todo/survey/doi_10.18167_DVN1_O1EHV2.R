# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species
# weed_code: code of the source for weeds without a name (weed_species is "unknown")
# field_age: class of the number of years that the field has been cultivated
# years_since_fallow: class of the number of years since the last fallow
# rotation_pattern: type of crop rotation
# planting_timing: planting time relative to the season (early, normal, late)
# land_prep_timing: time of ploughing relative to the season (early, normal, late)
# crop_height_class: height of the crop when the weeds were recorded
# elevation_class: class of the elevation of the field
# slope_class: class of the slope of the field
# soil_depth_class: class of the soil depth
# soil_structure: structure of the topsoil
# soil_surface: crusting or cracking of the soil surface
# field_size_class: class of the size of the field
# intercrop_ground_cover: ground (%) covered by the canopy of the intercrop

carob_script <- function(path) {

"
Weed survey in various cropping systems in Madagascar (1998)

Characterization of weed communities in the cotton rotation (cotton, maize, cassava, groundnut) in South West Madagascar, within the framework of the PSO (Projet Sud-Ouest). Phytoecological study in abundance scale 1-9. This dataset covers 198 plant surveys for 120 weed species.
"

issues <- "
	Coordinates are for the zones, not for the fields
	Irrigation is given as rainfed for all fields, but 12 surveys have partial irrigation as water source (used here)
	58 of the 120 species codes have no name in the sister datasets
"

notes <- "
	99 fields were visited twice; plot_id is the zone (A to E) and the number of the field
	Excel turned the field codes of zone E into numbers (1E01 became 10); they are restored by position
	Minimum weeding is one weeding, as in the survey of 1999 (doi:10.18167/DVN1/XZ4CBA)
	fertilizer_type is unknown for \"nitrogen fertilizer\" and \"other\"
	NOT PROCESSED: gravel, parent material, runoff, orientation, intercrop height, intensification, climate
"

	uri <- "doi:10.18167/DVN1/O1EHV2"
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

	f <- ff[basename(ff) == "MAD-JAR-1998-DIV-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])

	# mid-class cover (%) of the abundance scores 1 to 9 (Méta Données)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	crops <- c("arachide"="groundnut", "cotonnier"="cotton", "mais"="maize", "maïs"="maize", "manioc"="cassava", "manioc-maïs"="cassava;maize", "jachère"="none", "légumineuses"="legume")
	age <- c("1 à 4 ans de culture"="1-4 years", "5 à 10 ans"="5-10 years", "11 ans et plus"=">10 years")
	fallow <- c("1 à 3 ans"="1-3 years", "4 à 6 ans"="4-6 years", "7 ans et plus"=">6 years")
	rotation <- c("monoculture"="monoculture", "culture/jachère"="crop and fallow", "même culture tous les 2 à 4ans"="same crop every 2-4 years")
	timing <- c("précoce"="early", "normale"="normal", "tardive"="late", "tardif(janvier)"="late")
	heights <- c("1à 30 cm"="1-30 cm", "30 à 60cm"="30-60 cm", "60 à 90 cm"="60-90 cm", "90 à 120cm"="90-120 cm", "120 à 160 cm"="120-160 cm", "160 cm et plus"=">160 cm")
	elevation <- c("100 à 200 m"="100-200 m", "200 à 400 m"="200-400 m", "400 à 600 m"="400-600 m", "600 m et plus"=">600 m")
	slopes <- c("nulle"="none", "très faible"="very low", "faible environ 5%"="low (about 5%)", "moyenne 6 à 12 %"="moderate (6-12%)")
	depths <- c("8 à 14 cm"="8-14 cm", "15 à 20 cm"="15-20 cm", "21 à 30 cm"="21-30 cm", "31 cm et plus"=">30 cm")
	structures <- c("compact massif"="massive", "granuleux"="granular", "granuleux compact"="compact granular", "pateux"="plastic", "pulvérulent"="powdery", "sableux"="sandy", "sableux granuleux"="sandy granular")
	surfaces <- c("battance généralisée"="crust on the whole field", "battance localisée"="crust on parts of the field", "fente de retrait"="cracks", "pas debattance"="no crust")
	drainage <- c("très faible"="very poorly drained", "faible"="poorly drained", "moyen"="moderately well drained", "fort"="well drained")
	texture <- c("très fine"="fine", "fine"="fine", "moyenne"="medium", "grossière"="coarse", "très grossière"="coarse")
	position <- c("terrain plat"="flat", "haut de pente"="upper slope", "milieu de pente"="middle slope", "bas de pente"="lower slope")
	soils <- c("sables roux hydromorphes noir"="hydromorphic black red sand", "sables roux brun foncés"="dark brown red sand", "vertisols (typiques)"="vertisol", "alluvions à caractère vertique"="vertic alluvial", "sols fersiallitiques rouge bru"="red-brown fersiallitic", "alluvions lumoneux (baiboho)"="silty alluvial (baiboho)", "sols fersiallitiques dégradés"="degraded fersiallitic", "sables roux arenacés"="arenaceous red sand", "sables roux typiques"="typical red sand", "sables roux dégradés"="degraded red sand")
	planting <- c("poquet ligne manuel"="line sowing;dibbling;manual", "poquet diffus manuel"="dibbling;manual", "poquets très espacés (manioc m"="dibbling")
	fertilizer <- c("sans fumure"="none", "fumure complète"="NPK", "fumure azotée"="unknown", "autres"="unknown")

	# method of the first, second and third weeding
	weeding <- paste(r[["Nature sarclage1"]], r[["Nature sarclage2"]], r[["Nature sarclage3"]])
	mechanical <- grepl("mécanique", weeding)
	manual <- grepl("manuel", weeding)
	method <- ifelse(mechanical & manual, "mechanical;manual", ifelse(manual, "manual", NA))
	method[r$Sarclage == "non sarclé"] <- "none"

	visit <- rep(1:2, each=99)

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		plot_id = paste0(r$Zone, ave(visit, visit, r$Zone, FUN=seq_along)),
		order = visit,
		country = "Madagascar",
		adm1 = "Atsimo-Andrefana",
		location = r$Lieu,
		date = as.character(as.integer(r$Année)),
		crop = unname(crops[r$Culture_origine]),
		intercrops = unname(crops[r$Culture_origine2]),
		previous_crop = unname(crops[r$Précédent]),
		rotation_pattern = unname(rotation[r$Assolement]),
		planting_timing = unname(timing[r[["Date de semis"]]]),
		planting_method = unname(planting[r[["Type de semis"]]]),
		crop_height_class = unname(heights[r[["Hauteur culture1"]]]),
		field_age = unname(age[r[["Age dela parcelle"]]]),
		years_since_fallow = unname(fallow[r[["Age après la dernière jac"]]]),
		field_size_class = sub(" à ", "-", r[["Surface de la parcelle"]]),
		elevation_class = unname(elevation[r$Altitude]),
		slope_class = unname(slopes[r$Pente]),
		landscape_position = unname(position[r$Toposéquence]),
		soil_type = unname(soils[r[["Type de sol"]]]),
		soil_texture = unname(texture[r$Texture]),
		soil_structure = unname(structures[r$Structure]),
		soil_surface = unname(surfaces[r[["Etat de surface"]]]),
		soil_depth_class = unname(depths[r$Profondeur]),
		soil_drainage = unname(drainage[r$Drainage]),
		irrigated = r[["Facteur hydrique"]] == "irrigation partielle",
		irrigation_method = ifelse(r[["Facteur hydrique"]] == "irrigation partielle", "unknown", "none"),
		fertilizer_used = r$Fumure != "sans fumure",
		fertilizer_type = unname(fertilizer[r$Fumure]),
		land_prep_method = ifelse(r$Labour == "zéro labour", "none", "ploughing"),
		land_prep_traction = c("zéro labour"="none", "charrue attelée"="animal", "labour tracteur"="tractor")[r$Labour],
		land_prep_timing = unname(timing[r[["Date labour"]]]),
		weeding_done = r$Sarclage != "non sarclé",
		weeding_times = c("non sarclé"=0L, "minimum"=1L, "moyenne (2 sarclages)"=2L)[r$Sarclage],
		weeding_method = method,
		weed_cover = cover[as.numeric(r$Enherbement)],
		ground_cover = cover[as.numeric(r[["Recouvrement culture1"]])],
		intercrop_ground_cover = cover[as.numeric(r[["Recouvrement culture2"]])],
		stress = "weeds",
		on_farm = TRUE,
		is_survey = TRUE
	)
	d$intercropped <- !is.na(d$intercrops)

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
		"AESIN", "Aeschynomene indica", "Fabaceae", "AGECO", "Ageratum conyzoides", "Asteraceae",
		"ALZRU", "Alysicarpus rugosus", "Fabaceae", "AMACH", "Amaranthus hybridus", "Amaranthaceae",
		"AMASP", "Amaranthus spinosus", "Amaranthaceae", "AMAVI", "Amaranthus viridis", "Amaranthaceae",
		"ARGME", "Argemone mexicana", "Papaveraceae", "BIDPI", "Bidens pilosa", "Asteraceae",
		"BOEDI", "Boerhavia diffusa", "Nyctaginaceae", "BRADE", "Brachiaria deflexa", "Poaceae",
		"BRAER", "Brachiaria eruciformis", "Poaceae", "CASMI", "Chamaecrista mimosoides", "Fabaceae",
		"CASOB", "Senna obtusifolia", "Fabaceae Caesalpiniaceae", "CASOC", "Senna occidentalis", "Fabaceae",
		"CCHBI", "Cenchrus biflorus", "Poaceae", "CCHEC", "Cenchrus echinatus", "Poaceae",
		"CEOAR", "Celosia argentea", "Amaranthaceae", "CEOTR", "Celosia trigyna", "Amaranthaceae",
		"CLEVI", "Cleome viscosa", "Cleomaceae", "COMBE", "Commelina benghalensis", "Commelinaceae",
		"CRGAE", "Corchorus aestuans", "Malvaceae", "CVTRE", "Crotalaria retusa", "Fabaceae",
		"CYNDA", "Cynodon dactylon", "Poaceae", "CYPHP", "Cyperus haspan", "Cyperaceae",
		"CYPRO", "Cyperus rotundus", "Cyperaceae", "DIGHO", "Digitaria horizontalis", "Poaceae",
		"DTTAE", "Dactyloctenium aegyptium", "Poaceae", "ECHCO", "Echinochloa colona", "Poaceae",
		"EPHHI", "Euphorbia hirta", "Euphorbiaceae", "EPHHY", "Euphorbia hypericifolia", "Euphorbiaceae",
		"EPHPT", "Euphorbia prostrata", "Euphorbiaceae", "ERAAM", "Eragrostis amabilis", "Poaceae",
		"ERAAS", "Eragrostis aspera", "Poaceae", "HEOIN", "Heliotropium indicum", "Boraginaceae",
		"HIBAS", "Hibiscus asper", "Malvaceae", "HYBEN", "Hybanthus enneaspermus", NA,
		"INDHI", "Indigofera hirsuta", "Fabaceae", "INDTI", "Indigofera tinctoria", "Fabaceae",
		"LEONE", "Leonotis nepetifolia", NA, "MEOCO", "Melochia corchorifolia", "Malvaceae",
		"MOLNU", "Paramollugo nudicaulis", "Molluginaceae", "MUCPR", "Mucuna pruriens", "Fabaceae",
		"OLDCO", "Oldenlandia corymbosa", "Rubiaceae", "PANMA", "Panicum maximum", "Poaceae",
		"PANRP", "Urochloa reptans", "Poaceae", "PESPO", "Pennisetum polystachion", "Poaceae",
		"POROL", "Portulaca oleracea", "Portulacaceae", "PTNHY", "Parthenium hysterophorus", "Asteraceae",
		"PYLAM", "Phyllanthus amarus", "Phyllanthaceae", "RHNMI", "Rhynchosia minima", "Fabaceae",
		"RHYRE", "Melinis repens", NA, "ROOEX", "Rottboellia cochinchinensis", "Poaceae",
		"SETPU", "Setaria pumila", "Poaceae", "SIDAC", "Sida acuta", "Malvaceae",
		"SIDRH", "Sida rhombifolia", "Malvaceae", "SORVE", "Sorghum arundinaceum", "Poaceae",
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
