# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species
# weed_code: code of the source for weeds without a name (weed_species is "unknown")
# field_age: class of the number of years that the field has been cultivated
# earthing_up: earthing-up (ridging) done before the survey (none, manual, mechanical)
# bare_soil: class of the percentage of bare soil
# herbicide_history: class of the number of years that herbicides have been used on the field

carob_script <- function(path) {

"
Weed survey in cotton rotation in Northern Cameroon (1988-1992)

Characterization of weed communities in cotton rotation (cotton, maiz, sorghum, groundnut) in Northern Cameroon, within the framework of the Projet FAC Regional Malherbologie Garoua Cameroun. Phytoecological study in abundance scale 1-5 transformed to scale 1-9. This dataset covers 540 surveys of plants and environmental factors for 157 weed species.
"

issues <- "
	elevation, soil_depth, soil_pH and soil_SOM are back-calculated from scaled values; verify with the 1993 thesis (agritrop.cirad.fr/315711)
	Sand, silt and clay do not add up to 100% for 11 fields (33 surveys); they are set to NA
	Title says 1988-1992 and 157 species, but the data have only 1990 and 155 species codes
	60 of the 155 species codes have no name in the sister datasets
"

notes <- "
	180 fields were visited in June, August and October 1990; plot_id identifies the field
	The scores were converted by the authors from a scale of 1 to 5 to a scale of 1 to 9
	The numeric factors were divided by their standard deviation; texture was restored because fractions add up to 100%
	Elevation, soil depth, pH and organic matter were restored from their smallest step (5 m, 1 cm, 0.05, 0.01%)
	N, P and K are NA for plots with NPK because the grade is not given
	Mechanized ploughing is with animals or a tractor; land_prep_traction is NA for these
	NOT PROCESSED: annual rain, rain until the survey and planting date class (scaled, not restored); climate
"

	uri <- "doi:10.18167/DVN1/5ZEQGO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=5, minor=0,
		data_organization = "CIRAD;IRAD",
		publication = "https://agritrop.cirad.fr/387630/;https://agritrop.cirad.fr/315711/",
		project = "Projet FAC regional malherbologie Garoua Cameroun",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "CAM-LEB-1990-DIV-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])

	crops <- c(arachide="groundnut", cotonnier="cotton", mais="maize", sorgho="sorghum", jachere="none")
	soils <- c("alluvions"="alluvial", "ferrugineux"="ferruginous", "ferrugineux dunaire"="ferruginous dune", "fersialitique"="fersiallitic", "hydromorphe"="hydromorphic", "peu evolue"="weakly developed", "planosol"="planosol", "vertisol"="vertisol")
	stages <- c("levee"="emergence", "deb veg"="early vegetative", "vegetation"="vegetative", "floraison"="flowering", "fructification"="fruiting", "recolte"="maturity")
	weeding <- c("0 sarclage"="none", "sarclage man"="manual", "sarclage mec"="mechanical", "sarclage mec+man"="mechanical;manual")
	ridging <- c("0 butage"="none", "butage man"="manual", "butage mec"="mechanical")
	herbicide <- c("pas herbi"="none", "atrazine+metolachlore"="atrazine;metolachlor", "dipropetrine+metolachlore"="dipropetryn;metolachlor")
	history <- c("jamais herbi"="none", "herbi 1-3 ans"="1-3 years", "herbi 4-10 ans"="4-10 years", "herbi >10 ans"=">10 years")
	fert_type <- c("0 fumure"="none", "100 uree"="urea", "100 NPK + 100 uree"="NPK;urea", "200 NPK + 100 uree"="NPK;urea")
	fert_kg <- c("0 fumure"=0, "100 uree"=100, "100 NPK + 100 uree"=200, "200 NPK + 100 uree"=300)

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		# site (3 letters), year (90), visit (1 to 3) and field number (11 to 20)
		plot_id = sub("^(...)90.(..)$", "\\1\\2", r$Parcelle),
		country = "Cameroon",
		location = r$Lieu,
		# all surveys of a visit have the first day of the month
		date = format(as.Date(as.numeric(r$Date_obs), origin="1899-12-30"), "%Y-%m"),
		crop = unname(crops[r$Type_culture]),
		previous_crop = unname(crops[r$Precedent]),
		growth_stage = unname(stages[r$Stade_culture]),
		field_age = sub("ans", "years", r$Age_parcelle),
		# scaled value * unit step / scaled step
		elevation = round(as.numeric(r$Altitude) * 5 / 0.0469136),
		soil_type = unname(soils[r$Sol]),
		soil_depth = round(as.numeric(r[["Prof sol"]]) / 0.03926),
		soil_pH = round(as.numeric(r$pH) * 0.05 / 0.0650, 2),
		soil_SOM = round(as.numeric(r$MO) * 0.01 / 0.01852, 2),
		soil_clay = round(as.numeric(r$Argile) * 13.4605, 1),
		soil_silt = round(as.numeric(r$Limon) * 9.70695, 1),
		soil_sand = round(as.numeric(r$Sable) * 19.7573, 1),
		bare_soil = sub("^sn", "", r$Sol_nu),
		land_prep_method = ifelse(r$Labour == "0 labour", "none", "ploughing"),
		land_prep_traction = c("0 labour"="none", "manuel"="manual", "mecanise"=NA)[r$Labour],
		fertilizer_used = r$Fumure != "0 fumure",
		fertilizer_type = unname(fert_type[r$Fumure]),
		fertilizer_amount = unname(fert_kg[r$Fumure]),
		N_fertilizer = c("0 fumure"=0, "100 uree"=46)[r$Fumure],
		P_fertilizer = c("0 fumure"=0, "100 uree"=0)[r$Fumure],
		K_fertilizer = c("0 fumure"=0, "100 uree"=0)[r$Fumure],
		herbicide_used = r$Herbicide == "herbi pre",
		herbicide_product = unname(herbicide[r[["Herbicide-type"]]]),
		herbicide_history = unname(history[r$Anciennete_herbi]),
		weeding_done = r$Sarclage != "0 sarclage",
		weeding_method = unname(weeding[r$Sarclage]),
		earthing_up = unname(ridging[r$Butage]),
		irrigated = FALSE,
		irrigation_method = "none",
		stress = "weeds",
		intercropped = FALSE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	texture <- c("soil_clay", "soil_silt", "soil_sand")
	d[abs(rowSums(d[,texture]) - 100) > 2.5, texture] <- NA

	geo <- data.frame(
		location = c("Bénoué", "Bidzar", "Bocki", "Bogo", "Gashiga", "Guider", "Hamakoussou", "Kaélé", "Madingrin", "Mokong", "Mora", "Ndock", "Ngong", "Pitoa", "Poli", "Sorombeo", "Tcholliré", "Touboro"),
		latitude = c(9.3000, 9.8953, 8.7848, 10.7336, 9.4296, 9.9342, 9.5800, 10.1000, 8.4600, 10.5990, 11.0500, 7.9466, 9.0233, 9.3839, 8.4734, 8.2228, 8.3976, 7.7682),
		longitude = c(13.4000, 14.1132, 13.5133, 14.6093, 13.3616, 13.9486, 13.4300, 14.4500, 15.0100, 14.0065, 14.1500, 14.7051, 13.5119, 13.5023, 13.2404, 14.9428, 14.1728, 15.3541),
		geo_uncertainty = 10000,
		geo_source = "Center of the locality or commune",
		geo_from_source = FALSE
	)
	geo$adm1 <- ifelse(geo$location %in% c("Bogo", "Kaélé", "Mokong", "Mora"), "Extrême-Nord", "Nord")
	geo$geo_uncertainty[geo$location == "Bénoué"] <- 30000
	geo$geo_uncertainty[geo$location == "Hamakoussou"] <- 15000
	d <- merge(d, geo, by="location", all.x=TRUE)

	# mid-class cover (%) of the abundance scores 1 to 9 (Méta Données)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)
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
		"AGECO", "Ageratum conyzoides", "Asteraceae", "ALZOV", "Alysicarpus ovalifolius", "Fabaceae",
		"ALZRU", "Alysicarpus rugosus", "Fabaceae", "AMASP", "Amaranthus spinosus", "Amaranthaceae",
		"AMAVI", "Amaranthus viridis", "Amaranthaceae", "ARKHO", "Aristida hordeacea", NA,
		"BGASU", "Bergia suffruticosa", NA, "BHYSE", "Biophytum umbraculum", "Oxalidaceae",
		"BIDPI", "Bidens pilosa", "Asteraceae", "BOEDI", "Boerhavia diffusa", "Nyctaginaceae",
		"BOISY", "Spermacoce stachydea", "Rubiaceae", "BRADP", "Urochloa villosa", "Poaceae",
		"BRALA", "Urochloa lata", "Poaceae", "BULBA", "Bulbostylis barbata", "Cyperaceae",
		"CASMI", "Chamaecrista mimosoides", "Fabaceae", "CASOB", "Senna obtusifolia", "Fabaceae Caesalpiniaceae",
		"CASOC", "Senna occidentalis", "Fabaceae", "CEOAR", "Celosia argentea", "Amaranthaceae",
		"CEOTR", "Celosia trigyna", "Amaranthaceae", "CHRPI", "Chloris pilosa", "Poaceae",
		"CJLAM", "Chrysanthellum americanum", NA, "CLEVI", "Cleome viscosa", "Cleomaceae",
		"COMBE", "Commelina benghalensis", "Commelinaceae", "COMDI", "Commelina diffusa", "Commelinaceae",
		"COMFO", "Commelina forskaolii", "Commelinaceae", "COMSC", "Commelina schweinfurthii", "Commelinaceae",
		"CRGOL", "Corchorus olitorius", "Malvaceae", "CRGTD", "Corchorus tridens", "Malvaceae",
		"CUGPI", "Curculigo pilosa", "Hypoxidaceae", "CUMME", "Cucumis melo", "Cucurbitaceae",
		"CVNLO", "Croton lobatus", NA, "CVTGO", "Crotalaria goreensis", "Fabaceae",
		"CYBLA", "Cyanotis lanata", "Commelinaceae", "CYPAI", "Cyperus amabilis", "Cyperaceae",
		"CYPES", "Cyperus esculentus", "Cyperaceae", "CYPRO", "Cyperus rotundus", "Cyperaceae",
		"DIGHO", "Digitaria horizontalis", "Poaceae", "DIMRE", "Dinebra retroflexa", "Poaceae",
		"DTTAE", "Dactyloctenium aegyptium", "Poaceae", "ECHCO", "Echinochloa colona", "Poaceae",
		"ELEIN", "Eleusine indica", "Poaceae", "EPHCV", "Euphorbia convolvuloides", "Euphorbiaceae",
		"EPHHI", "Euphorbia hirta", "Euphorbiaceae", "ERAAS", "Eragrostis aspera", "Poaceae",
		"ERACI", "Eragrostis ciliaris", "Poaceae", "ERATM", "Eragrostis tremula", "Poaceae",
		"GLOSI", "Gloriosa superba", "Colchicaceae", "HAKGR", "Hackelochloa granularis", "Poaceae",
		"HIBAS", "Hibiscus asper", "Malvaceae", "HPYSP", "Hyptis spicigera", "Lamiaceae",
		"HPYSU", "Hyptis suaveolens", "Lamiaceae", "IMPCY", "Imperata cylindrica", "Poaceae",
		"INDDN", "Indigofera dendroides", "Fabaceae", "INDHI", "Indigofera hirsuta", "Fabaceae",
		"IPOER", "Ipomoea eriocarpa", "Convolvulaceae", "KOAGR", "Kohautia grandiflora", "Rubiaceae",
		"KYLPU", "Kyllinga pumila", "Cyperaceae", "KYLSQ", "Kyllinga squamulata", "Cyperaceae",
		"KYLTE", "Cyperus tenuifolius", "Cyperaceae", "LEVMA", "Leucas martinicensis", "Lamiaceae",
		"LNECO", "Launaea cornuta", NA, "LUDOC", "Ludwigia octovalvis", NA,
		"MOLNU", "Paramollugo nudicaulis", "Molluginaceae", "MRREM", "Merremia emarginata", "Convolvulaceae",
		"MRRPI", "Merremia pinnata", "Convolvulaceae", "MTCVI", "Mitracarpus hirtus", "Rubiaceae",
		"NENCA", "Nelsonia canescens", "Acanthaceae", "OLDCO", "Oldenlandia corymbosa", "Rubiaceae",
		"PASSC", "Paspalum scrobiculatum", "Poaceae", "PHYAN", "Physalis angulata", "Solanaceae",
		"PHYLG", "Physalis lagascae", "Solanaceae", "POROL", "Portulaca oleracea", "Portulacaceae",
		"PORQU", "Portulaca quadrifida", "Portulacaceae", "PYLAM", "Phyllanthus amarus", "Phyllanthaceae",
		"PYLNO", "Phyllanthus niruroides", "Phyllanthaceae", "RHYRE", "Melinis repens", NA,
		"ROOEX", "Rottboellia cochinchinensis", "Poaceae", "SCFDU", "Scoparia dulcis", "Plantaginaceae",
		"SEBPA", "Sesbania pachycarpa", "Fabaceae", "SETPU", "Setaria pumila", "Poaceae",
		"SHWAM", "Schwenckia americana", "Solanaceae", "SIDRH", "Sida rhombifolia", "Malvaceae",
		"SPCRA", "Spermacoce radiata", "Rubiaceae", "STCAN", "Stachytarpheta angustifolia", "Verbenaceae",
		"STRHE", "Striga hermonthica", "Orobanchaceae", "TCCLE", "Tacca leontopetaloides", "Dioscoreaceae",
		"TEPBR", "Tephrosia bracteolata", "Fabaceae", "TEPLI", "Tephrosia linearis", "Fabaceae",
		"TIUPE", "Triumfetta pentandra", "Malvaceae", "TRQPR", "Tridax procumbens", "Asteraceae",
		"VCOLE", "Vicoa leptoclada", "Asteraceae", "VENPE", "Vernonia perrottetii", "Asteraceae",
		"WALAM", "Waltheria indica", "Malvaceae"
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
