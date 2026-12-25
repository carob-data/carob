# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species

carob_script <- function(path) {

"Synthesis of the inventory of weeds of food crops in Côte d'Ivoire (2009-2016)

Synthesis of the weed inventory of food crops in the humid tropical climate regions of Côte d'Ivoire (2009-2016). Presence / absence synthesis by crop (rice, food crops, maize, plantain, cassava, yam, groundnut). This dataset covers 11 weed synthesis per crop for 494 weed species."

	issues <- "
	Each trial_id is a synthesis of an unknown number of surveys for one crop in one area, over two to four years.
	The date is the first year. The periods are in the original sheets (e.g. 2009-2012 for CDI-IPO-01).
	CDI-IPO-02 is for food crops in general (vivrier), so the crop is unknown.
	CDI-IPO-02 is in Issia according to the Facteurs sheet, but the CV sheet only has Côte d'Ivoire.
	CDI-IPO-02 is from 2016 according to the Facteurs sheet, and from 2016-2018 according to the CV sheet.
	CDI-IPO-10 has one species list for plantain and cassava. It is not stated if these were intercropped.
	CDI-IPO-11 is flooded according to the Facteurs sheet, but rainfed and irrigated according to the Riz2 sheet.
	CDI-IPO-11 combines three towns that are far apart. The coordinates are those of Danané, with a large uncertainty.
	The sheets have up to 17 more species per site than the coded species matrix, which has some species merged.
	"

	notes <- "
	The species are from the original sheets because these have the names, whereas the coded matrix has only codes.
	Weed species in the long table were present. There is no information on their cover or density.
	Herbicide use at CDI-IPO-10 is 'en partie' (in part) and was set to NA.
	Spelling errors in the family names were corrected.
	NOT PROCESSED
	Climate, crop type, and intensification (extensive for all sites).
	Cultures vivrières, first table: 30 species of the Issia area that are not linked to a crop.
	Cultures vivrières, tables by crop: these repeat 5 to 10 of the 17 species that are listed for all six crops.
	"

	uri <- "doi:10.18167/DVN1/V0QGKT"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "UFHB; CIRAD; UGA",
		publication = NA,
		project = "Amatrop",
		design = "Syntheses of weed inventories (presence only) for 11 combinations of crop and location",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_species",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-07-23",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		carob_effort = 6
	)

	f <- ff[basename(ff) == "CDI-IPO-2009-DIV-PA.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="Facteurs")
	r2 <- carobiner::read.excel(f, sheet="Riz", col_names=FALSE)
	r3 <- carobiner::read.excel(f, sheet="CV", col_names=FALSE)
	r4 <- carobiner::read.excel(f, sheet="MAIS", col_names=FALSE)
	r5 <- carobiner::read.excel(f, sheet="Cultures vivrières", col_names=FALSE)
	r6 <- carobiner::read.excel(f, sheet="Plantain+Manioc", col_names=FALSE)
	r7 <- carobiner::read.excel(f, sheet="Riz2", col_names=FALSE)

	# the sites are in columns
	get_row <- function(label) unname(unlist(r1[r1$Releve == label, -1]))

	crops <- c(riz="rice", vivrier="unknown", mais="maize", plantain="plantain", manioc="cassava",
		igname="yam", arachide="groundnut", "plantain/manioc"="plantain")

	herbicide <- tolower(get_row("Herbicide"))
	irrigation <- tolower(get_row("Irrigation"))

	d <- data.frame(
		# the source has CDI-IPO-10 twice. The second one is CDI-IPO-11
		trial_id = sprintf("CDI-IPO-%02d", 1:11),
		date = as.character(get_row("Annee")),
		country = "Côte d'Ivoire",
		location = get_row("Lieu"),
		crop = unname(crops[get_row("Culture_origine")]),
		herbicide_used = ifelse(is.na(herbicide), NA, TRUE),
		herbicide_product = c(oui="unknown", glyphosate="glyphosate")[herbicide],
		irrigated = irrigation == "inondé",
		irrigation_method = ifelse(irrigation == "inondé", "flood", "none"),
		stress = "weeds",
		is_survey = TRUE,
		on_farm = TRUE
	)

	# rainfed and irrigated
	i <- d$trial_id == "CDI-IPO-11"
	d$irrigated[i] <- NA
	d$irrigation_method[i] <- NA

	# plantain and cassava
	cassava <- d[d$trial_id == "CDI-IPO-10", ]
	cassava$crop <- "cassava"
	d <- rbind(d, cassava)

	geo <- data.frame(
		location = c("Yamoussoukro", "Issia (Centre Ouest)", "M'Bahiakro", "Adzopé, Akoupé", "Danané, Guibéroua, Ferkessédougou"),
		adm1 = c("Yamoussoukro", "Sassandra-Marahoué", "Lacs", "Lagunes", NA),
		adm2 = c(NA, "Haut-Sassandra", "Iffou", "La Mé", NA),
		longitude = c(-5.2579, -6.5888, -4.3411, -3.864, -8.1546),
		latitude = c(6.8241, 6.4878, 7.4571, 6.1058, 7.2631),
		# the distance to the furthest town if there is more than one
		geo_uncertainty = c(NA, NA, NA, 35000, 420000),
		geo_from_source = FALSE,
		geo_source = "carobiner::geocode"
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d <- d[order(d$trial_id), ]

	# species have a "1" in the last column
	get_species <- function(r, id, name, family) {
		data.frame(trial_id = id, weed_species = name, weed_family = family)[which(r[[ncol(r)]] == "1"), ]
	}

	w1 <- get_species(r2, "CDI-IPO-01", r2[[4]], c(NA, r2[[5]][-nrow(r2)])) # families are one row up
	w2 <- get_species(r3, "CDI-IPO-02", r3[[3]], r3[[4]])
	w3 <- get_species(r4, "CDI-IPO-03", r4[[3]], r4[[4]])
	w4 <- get_species(r6, "CDI-IPO-10", r6[[3]], r6[[4]])
	w5 <- get_species(r7, "CDI-IPO-11", r7[[3]], r7[[4]])

	# the species that are present in all of the six crops in Issia
	i <- which(rowSums(r5[, 4:9] == "1", na.rm=TRUE) == 6)
	w6 <- merge(
		data.frame(trial_id = sprintf("CDI-IPO-%02d", 4:9)),
		data.frame(weed_species = r5[[2]][i], weed_family = r5[[3]][i])
	)

	long <- rbind(w1, w2, w3, w6, w4, w5)
	long$weed_species <- trimws(gsub("\\s+", " ", long$weed_species))

	fam <- trimws(gsub("[(),]", "", gsub("Fabaceae.*", "Fabaceae", long$weed_family)))
	fam <- carobiner::replace_values(fam,
		c("Acanthantaceae", "Aclepiadaceae", "Amarantaceae", "Anarcadiaceae", "Caesalpinaceae", "Cesalpinaceae",
			"Commelianaceae", "Connaceae", "Convolvullaceae", "Curcubitaceae", "cyperaceae", "Dennstaedtiiaceae",
			"Dioscoraceae", "Fbaceae", "Maranthaceae", "Nyctagynaceae", "Poaceaee", "Pontderiaceae",
			"Pontederaceae", "Salvinaceae", "Scrofulariaceae", "Zingibereaceae"),
		c("Acanthaceae", "Asclepiadaceae", "Amaranthaceae", "Anacardiaceae", "Caesalpiniaceae", "Caesalpiniaceae",
			"Commelinaceae", "Connaraceae", "Convolvulaceae", "Cucurbitaceae", "Cyperaceae", "Dennstaedtiaceae",
			"Dioscoreaceae", "Fabaceae", "Marantaceae", "Nyctaginaceae", "Poaceae", "Pontederiaceae",
			"Pontederiaceae", "Salviniaceae", "Scrophulariaceae", "Zingiberaceae")
	)
	long$weed_family <- fam
	long <- unique(long)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
