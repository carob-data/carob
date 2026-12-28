# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species

carob_script <- function(path) {

"
Weed survey in vegetable growing in Mauritius (2020)

Characterization of weed communities of vegetable crops in Mauritius in 2019 within the framework of the Smart Agriculture Project.
Abundance scale notation 1-9. This dataset covers 69 plant surveys for 131 weed species.
"

issues <- "
	The abstract says 2019, but the title, the metadata and the data say 2020
	Coordinates are for the towns, not for the fields
	All surveys are rainfed in the source, but five are in greenhouses; irrigated is NA for these
"

notes <- "
	28 surveys are of field borders, hedges and ditches (crop is \"none\"); 39 are of fields
	Two fields without a crop name (MAU-PAY-04 and -05) are removed
	Farms are numbered in hhid because some farm names are names of people
	NOT PROCESSED: farm name, sequence number, climate
"

	uri <- "doi:10.18167/DVN1/MWLOQ0"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = NA,
		project = "Smart Agriculture Project",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "MAU-PAY-2020-MAR-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])
	r3 <- carobiner::read.excel(f, sheet="Données origine", col_names=FALSE)

	# mid-class cover (%) of the abundance scores 1 to 9 (Méta Données)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	crops <- c("Calebasse"="bottle gourd", "Carotte"="carrot", "Carotte fin de culture"="carrot", "Choux"="cabbage", "Choux fin de culture"="cabbage", "Giromon"="pumpkin", "Haricot, carotte"="common bean", "Aubergine lalo manioc"="eggplant", "Lalo manioc piment"="okra", "Lalo, aubergine"="okra", "Maïs"="maize", "Manioc cultivé"="cassava", "Papaye"="papaya", "Poireau"="leek", "Roquette"="rocket", "Salade, brède"="lettuce", "Brède"="vegetable", "Serre aubergine"="eggplant", "Serre butturnut"="winter squash", "Serre cacahouette"="groundnut", "Serre salade"="lettuce", "Songe maurice"="taro", "Tomate"="tomato", "Voeme"="cowpea", "Fruitier"="fruit", "Haie fruitière"="fruit")
	intercrops <- c("Haricot, carotte"="carrot", "Aubergine lalo manioc"="okra;cassava", "Lalo manioc piment"="cassava;chili pepper", "Lalo, aubergine"="eggplant", "Salade, brède"="vegetable")
	previous <- c("calebasse"="bottle gourd", "canne à sucre"="sugarcane", "carotte"="carrot", "laitue"="lettuce", "oignon"="onion", "salade"="lettuce")
	# not cropped (yet) at the time of the survey
	nocrop <- c("A venir", "A venir cotonmili", "A venir courgette", "Bord de ravine", "Champ non travaillé", "Champ travaillé", "Désherbant", "Entre deux serres", "Fossé", "Future p arcelle SMARTinoccupée", "Haie", "Haie cultivée", "Haie et fossé", "Haie proche ravine", "Le long du chemin", "Non cultivé", "Serre vide butturnut à venir")

	r$field <- r$Culture_origine
	greenhouse <- grepl("^Serre", r$field)
	border <- r[["bordure/culture"]] == "b"

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		hhid = as.character(match(r$Exploitation, unique(r$Exploitation))),
		country = "Mauritius",
		location = r$Lieu,
		elevation = as.numeric(r[["Altitude (m)"]]),
		date = "2020-02",
		crop = unname(crops[r$field]),
		intercrops = unname(intercrops[r$field]),
		previous_crop = unname(previous[tolower(r$Précedent)]),
		land_use = ifelse(border, "field border", ifelse(greenhouse, "greenhouse", "field")),
		land_prep_method = c("Champ travaillé"="tillage", "Champ non travaillé"="none")[r$field],
		herbicide_used = ifelse(r$field %in% "Désherbant", TRUE, NA),
		irrigated = ifelse(greenhouse, NA, FALSE),
		irrigation_method = ifelse(greenhouse, NA, "none"),
		weed_cover = cover[as.numeric(r$Enherbement)],
		stress = "weeds",
		on_farm = TRUE,
		is_survey = TRUE
	)
	d$intercropped <- !is.na(d$intercrops)
	d$land_use[grepl("^Haie", r$field)] <- "hedge"
	d$land_use[r$field %in% c("Fossé", "Bord de ravine")] <- "ditch or ravine border"
	d$crop[r$field %in% nocrop | (is.na(r$field) & border)] <- "none"
	d <- d[!is.na(d$crop), ]

	geo <- data.frame(
		location = c("Bel Ombre", "Flic-en-Flac", "Mapou", "Petite-Rivière", "Rivière des Anguilles", "Saint-Pierre"),
		adm1 = c("Savanne", "Black River", "Rivière du Rempart", "Black River", "Savanne", "Moka"),
		longitude = c(57.4132, 57.3708, 57.6057, 57.4459, 57.5508, 57.5208),
		latitude = c(-20.5049, -20.2804, -20.0789, -20.1955, -20.4853, -20.2175),
		geo_uncertainty = 3000,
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
	long <- long[long$trial_id %in% d$trial_id, ]

	# five genus codes differ between the sheets
	genus <- c(ABUS4="ABUSS", MUBS1="MUBSS", PYJS1="PYJSS", RUBS1="RUBSS", SEBS4="SEBSS")
	i <- long$code %in% names(genus)
	long$code[i] <- genus[long$code[i]]

	# code, name and family of the species, without the authors of the name
	i <- which(r3[[1]] %in% long$code)
	spp <- data.frame(
		code = r3[[1]][i],
		weed_species = sub("^(\\S+ \\S+( (var\\.|subsp\\.) \\S+)?).*$", "\\1", trimws(r3[[2]][i])),
		weed_family = trimws(r3[[3]][i])
	)
	long <- merge(long, spp, by="code", all.x=TRUE)
	long$code <- NULL

	# use the accepted names
	long$weed_species <- gsub(" sp[0-9]*$", " sp.", long$weed_species)
	long$weed_species <- carobiner::replace_values(long$weed_species, c(
		"Psidium cattleianum" = "Psidium cattleyanum", "Tetragonia tetragonioides" = "Tetragonia tetragonoides"
	))
	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
