# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species
# weed_code: code of the source for weeds without a name (weed_species is "unknown")
# field_age: class of the number of years that the field has been cultivated
# previous_land_use: vegetation and its use before the field was cultivated
# slope_class: class of the slope of the field (1 to 3, limits not given)

carob_script <- function(path) {

"
Weed survey in upland rice in Northern Viet Nam (1999)

Characterization of weed communities in rain-fed crops on slopes (rice, corn) in the context of the use of cover plants. Northern Viet Nam, Bac Kan Province, Ban Cuon Valley. Study by phytoecological surveys with abundance scale. This dataset covers 363 plant surveys for 113 weed species.
"

issues <- "
	Treatment codes 1 R, 2 R, F0, F1, F2, F3, F3-R and sel are not explained in the source
	The limits of slope classes 1 to 3 are not given
	73 of the 113 species codes have no name in the sister datasets
"

notes <- "
	The scores were converted by the authors from a scale of 1 to 6 to a scale of 1 to 9
	200 surveys are of farmers' fields; 163 are observations in trials (is_survey is FALSE)
	Fields and subplots were visited several times; plot_id is the code without the number of the visit
	One survey (VIE-STE-082) has no weeds and no records in the long table
	NOT PROCESSED: climate (the same for all surveys)
"

	uri <- "doi:10.18167/DVN1/MDP0H5"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "CIRAD",
		publication = "https://agritrop.cirad.fr/526845/;https://agritrop.cirad.fr/476665/",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "VIE-STE-1999-RIZ-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])

	timing <- c("Avant nettoyage"="before clearing", "Avant 1er désherbage"="before 1st weeding", "fin de cycle"="end of cycle", "Avant brulis"="before burning", "Obs 1"="observation 1", "Obs 2"="observation 2", "Obs 3"="observation 3", "Obs 4"="observation 4", "Obs 5"="observation 5", "Obs 6"="observation 6", "Milieu 2e cycle"="middle of 2nd cycle", "Fin 2e cycle"="end of 2nd cycle", "Fin 1e cycle"="end of 1st cycle", "Sarclo-buttage 2e cycle"="weeding and ridging in 2nd cycle", "Sarclo-buttage 1e cycle"="weeding and ridging in 1st cycle")
	# F = fallow (years), P = grazed, non P = not grazed, faibl P = lightly grazed
	landuse <- c("F(10 à 20) non Pou F>20 P"="fallow of 10-20 years (not grazed) or >20 years (grazed)", "F(10 à 20) nonPouF>20faiblP"="fallow of 10-20 years (not grazed) or >20 years (lightly grazed)", "Jeune F (<10) ou fort P"="fallow of <10 years or heavily grazed", "F (10 à 20), bamb, feuill P"="fallow of 10-20 years with bamboo and broad-leaved trees, grazed", "Forêt plus de 20 ans, non P"="forest of >20 years, not grazed", "Pâturage"="pasture")
	age <- c("1ère année"="1 year", "2 ans"="2 years", "3 ans"="3 years", "4 ans"="4 years", "5-10 ans"="5-10 years", "plus de 10 ans"=">10 years")
	treat <- c("aucun"="none", "mulch"="mulch", "Paillage"="mulch", "Non paillage"="no mulch", "desherbé"="weeded", "enherbé"="not weeded", "paysan"="farmer practice")

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		plot_id = sub("-[0-9]+$", "", r$Parcelle),
		country = "Vietnam",
		adm1 = "Bac Kan",
		adm2 = "Cho Don",
		adm3 = "Ngoc Phai",
		location = r$Lieu,
		latitude = 22.2195,
		longitude = 105.5764,
		geo_uncertainty = 3000,
		geo_source = "Wikipedia (Ban Cuon, Ngoc Phai, Cho Don, Bac Kan)",
		geo_from_source = FALSE,
		date = as.character(as.integer(r$Annee)),
		timing = unname(timing[r$Observation]),
		crop = c(mais="maize", riz="rice")[r$Culture_origine],
		treatment = ifelse(r$Traitement %in% names(treat), treat[r$Traitement], r$Traitement),
		field_age = unname(age[r$Age_parcelle]),
		previous_land_use = unname(landuse[r$Precedent]),
		landscape_position = c(haut="upper slope", milieu="middle slope", bas="lower slope")[r$Toposequence],
		slope_class = sub("Pente", "", r$Pente),
		soil_color = c(brun="brown", jaune="yellow", rouge="red")[r$Type_sol],
		weeding_done = c("desherbé"=TRUE, "enherbé"=FALSE)[r$Traitement],
		irrigated = FALSE,
		irrigation_method = "none",
		stress = "weeds",
		intercropped = FALSE,
		on_farm = TRUE,
		is_survey = r$Type_suivi == "suivi phytoéco"
	)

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
		"AGECO", "Ageratum conyzoides", "Asteraceae", "AMASP", "Amaranthus spinosus", "Amaranthaceae",
		"AMAVI", "Amaranthus viridis", "Amaranthaceae", "BIDPI", "Bidens pilosa", "Asteraceae",
		"BOILF", "Spermacoce latifolia", "Rubiaceae", "CASTO", "Senna tora", "Fabaceae Caesalpiniaceae",
		"CHRPI", "Chloris pilosa", "Poaceae", "COMBE", "Commelina benghalensis", "Commelinaceae",
		"COMDI", "Commelina diffusa", "Commelinaceae", "CRGAE", "Corchorus aestuans", "Malvaceae",
		"CYNDA", "Cynodon dactylon", "Poaceae", "CYPRO", "Cyperus rotundus", "Cyperaceae",
		"DEDTR", "Grona triflora", "Fabaceae", "ECHCO", "Echinochloa colona", "Poaceae",
		"ECLAL", "Eclipta prostrata", "Asteraceae", "ELEIN", "Eleusine indica", "Poaceae",
		"ERIFL", "Erigeron floribundus", "Asteraceae", "EUPOD", "Chromolaena odorata", "Asteraceae",
		"IMPCY", "Imperata cylindrica", "Poaceae", "IPOBA", "Ipomoea batatas", "Convolvulaceae",
		"LACIN", "Lactuca indica", "Asteraceae", "MIMPU", "Mimosa pudica", "Fabaceae",
		"MTCVI", "Mitracarpus hirtus", "Rubiaceae", "OXACB", "Oxalis debilis var. corymbosa", "Oxalidaceae",
		"OXACO", "Oxalis corniculata", "Oxalidaceae", "PANMA", "Panicum maximum", "Poaceae",
		"PASCO", "Paspalum conjugatum", "Poaceae", "PASSC", "Paspalum scrobiculatum", "Poaceae",
		"PHYAN", "Physalis angulata", "Solanaceae", "ROOEX", "Rottboellia cochinchinensis", "Poaceae",
		"SCFDU", "Scoparia dulcis", "Plantaginaceae", "SETBA", "Setaria barbata", "Poaceae",
		"SIDRH", "Sida rhombifolia", "Malvaceae", "SIKOR", "Sigesbeckia orientalis", NA,
		"SOLNI", "Solanum americanum", "Solanaceae", "SYDNO", "Synedrella nodiflora", NA,
		"TIUBA", "Triumfetta rhomboidea", "Malvaceae", "URNLO", "Urena lobata", "Malvaceae",
		"VEBOF", "Verbena officinalis", "Verbenaceae", "VENCI", "Cyanthillium cinereum", "Asteraceae"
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
