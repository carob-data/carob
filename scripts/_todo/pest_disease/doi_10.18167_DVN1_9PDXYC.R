# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# quadrat_id: number of the quadrat (1 to 5) in each half of the field
# weed_family: botanical family of the weed species
# weed_code: code of the source for weeds without a name (weed_species is "unknown")

carob_script <- function(path) {

"
Effect of mechanical weeding compared to hand weeding on cotton weed flora in Northern Cameroon (2001)

Comparative experimental study of the effect of mechanical weeding compared to manual weeding on the weed flora of cotton in Northern Cameroon, within the framework of the project PRASAC. Abundance index rating 1-9. This dataset covers 1217 plant surveys for 71 weed species.
"

issues <- "
	Soil codes \"sa\" and \"sc\" are not in the legend; sa is taken as sandy clay loam and sc is NA
	Fields 11 and 21 have records with ploughing and with direct sowing; other fields have only one of these
	One species score (HPYSU in CAM-VAL-0889) is 11, outside the scale; weed_species_cover is NA
	Vall et al. (2003) describe 13 plots with yields, but the data have 22 fields and no yields
	19 of the 71 species codes have no name in the sister datasets
"

notes <- "
	Each field has a half with mechanical weeding and a half with hand weeding, with five quadrats in each half
	weeding_times is the number of weedings done before the observation
	Weed cover is the mid-class cover of the scores of 1 to 9
	NOT PROCESSED: name of the observer, climate
"

	uri <- "doi:10.18167/DVN1/9PDXYC"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIRAD;UPEC",
		publication = "https://agritrop.cirad.fr/509820/;https://agritrop.cirad.fr/485089/",
		project = "PRASAC",
		design = "22 farmers' fields split in mechanical and hand weeding; 5 quadrats per half; ploughing or direct sowing differs by field",
		data_type = "on-farm experiment",
		treatment_vars = "weeding_method;land_prep_method",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "CAM-VAL-2001-COT-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])

	# mid-class cover (%) of the abundance scores 1 to 9 (Méta Données)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	crops <- c("arachide"="groundnut", "jachère"="none", "maïs"="maize", "niébé"="cowpea", "sorgho"="sorghum")
	timing <- c("after ploughing", "before 1st weeding", "after 1st weeding", "before 2nd weeding", "after 2nd weeding", "before ridging")
	epoch <- as.integer(r$Epoque)

	d <- data.frame(
		record_id = 1:nrow(r),
		trial_id = paste0("Mafa-Kilda_", as.integer(r$Parcelle)),
		plot_id = paste0(as.integer(r$Parcelle), "_", r$Modalité),
		quadrat_id = as.integer(r$Placette),
		country = "Cameroon",
		adm1 = "Nord",
		adm2 = "Bénoué",
		location = r$Lieu,
		latitude = 9.1991,
		longitude = 13.4999,
		geo_uncertainty = 5000,
		geo_source = "Mapcarta (Mafa Kilda, Benoue)",
		geo_from_source = FALSE,
		date = as.character(as.Date(as.numeric(r$Date), origin="1899-12-30")),
		# the codes in the source are 1 (before ploughing) to 8 (after ridging); 1 and 8 were not used
		timing = timing[epoch - 1],
		order = epoch - 1L,
		crop = "cotton",
		previous_crop = unname(crops[tolower(r$Precedent)]),
		treatment = paste(c(att="mechanical weeding", man="hand weeding")[r$Modalité], c(lab="ploughing", sd="direct sowing")[r$ITK], sep=", "),
		# att = "culture attelée" (animal traction)
		weeding_method = c(att="mechanical", man="manual")[r$Modalité],
		weeding_implement = c(att="cultivator", man="manual")[r$Modalité],
		weeding_times = c(0L, 0L, 1L, 1L, 2L, 2L)[epoch - 1],
		land_prep_method = c(lab="ploughing", sd="none")[r$ITK],
		soil_texture = c(as="sandy clay", s="sand", sa="sandy clay loam", sc=NA)[r$Sol],
		weed_cover = cover[as.numeric(r$Enherbement)],
		irrigated = FALSE,
		irrigation_method = "none",
		stress = "weeds",
		intercropped = FALSE,
		on_farm = TRUE,
		is_survey = FALSE
	)
	d$weeding_done <- d$weeding_times > 0

	score <- as.matrix(r2[,-1])
	i <- which(score > 0, arr.ind=TRUE)
	record <- match(colnames(score)[i[,2]], colnames(r1)[-1])
	long <- data.frame(
		record_id = record,
		trial_id = d$trial_id[record],
		code = trimws(r2[[1]][i[,1]]),
		weed_species_cover = cover[score[i]]
	)

	# The workbook has codes only. The names come from the species lists in the sister datasets
	# EVCQFR, H7AJUK, MWLOQ0, NQYPEY, VUFFWE and ZH4W5M. Codes that these do not have are kept.
	spp <- data.frame(matrix(c(
		"ACNHI", "Acanthospermum hispidum", "Asteraceae", "AMAVI", "Amaranthus viridis", "Amaranthaceae",
		"ANUSE", "Annona senegalensis", "Annonaceae", "ARHHY", "Arachis hypogaea", "Fabaceae",
		"BOEER", "Boerhavia erecta", "Nyctaginaceae", "BOISY", "Spermacoce stachydea", "Rubiaceae",
		"BRALA", "Urochloa lata", "Poaceae", "BULBA", "Bulbostylis barbata", "Cyperaceae",
		"BULCI", "Bulbostylis cioniana", "Cyperaceae", "CASOB", "Senna obtusifolia", "Fabaceae Caesalpiniaceae",
		"CEOAR", "Celosia argentea", "Amaranthaceae", "CLEVI", "Cleome viscosa", "Cleomaceae",
		"COMBE", "Commelina benghalensis", "Commelinaceae", "COMFO", "Commelina forskaolii", "Commelinaceae",
		"CRGOL", "Corchorus olitorius", "Malvaceae", "CRGTD", "Corchorus tridens", "Malvaceae",
		"CUMME", "Cucumis melo", "Cucurbitaceae", "CYPES", "Cyperus esculentus", "Cyperaceae",
		"CYPRO", "Cyperus rotundus", "Cyperaceae", "DAAOL", "Daniellia oliveri", "Fabaceae",
		"DIGHO", "Digitaria horizontalis", "Poaceae", "DTTAE", "Dactyloctenium aegyptium", "Poaceae",
		"ELEIN", "Eleusine indica", "Poaceae", "EPHHI", "Euphorbia hirta", "Euphorbiaceae",
		"EPHHL", "Euphorbia heterophylla", "Euphorbiaceae", "ERACI", "Eragrostis ciliaris", "Poaceae",
		"ERATM", "Eragrostis tremula", "Poaceae", "FIMDI", "Fimbristylis dichotoma", "Cyperaceae",
		"HAKGR", "Hackelochloa granularis", "Poaceae", "HIBAS", "Hibiscus asper", "Malvaceae",
		"HIBCA", "Hibiscus cannabinus", "Malvaceae", "HIBSB", "Hibiscus sabdariffa", "Malvaceae",
		"HIBSU", "Hibiscus surattensis", "Malvaceae", "HPYSP", "Hyptis spicigera", "Lamiaceae",
		"HPYSU", "Hyptis suaveolens", "Lamiaceae", "INDDN", "Indigofera dendroides", "Fabaceae",
		"IPOER", "Ipomoea eriocarpa", "Convolvulaceae", "LEVMA", "Leucas martinicensis", "Lamiaceae",
		"MEEMA", "Melothria maderaspatana", "Cucurbitaceae", "MOLNU", "Paramollugo nudicaulis", "Molluginaceae",
		"MTCVI", "Mitracarpus hirtus", "Rubiaceae", "NENCA", "Nelsonia canescens", "Acanthaceae",
		"PASSC", "Paspalum scrobiculatum", "Poaceae", "PESPO", "Pennisetum polystachion", "Poaceae",
		"ROOEX", "Rottboellia cochinchinensis", "Poaceae", "SETBA", "Setaria barbata", "Poaceae",
		"SHWAM", "Schwenckia americana", "Solanaceae", "SPCRA", "Spermacoce radiata", "Rubiaceae",
		"TEPBR", "Tephrosia bracteolata", "Fabaceae", "TRQPR", "Tridax procumbens", "Asteraceae",
		"VIGSI", "Vigna unguiculata", "Fabaceae", "ZEAMX", "Zea mays", NA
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
