# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_age: number of years that the field has been cultivated
# hill_density: number of hills (planting holes) of the main crop per ha
# intercrop_hill_density: number of hills of the intercrop per ha
# mulch_cover: percentage of the soil covered by mulch
# soil_stoniness: amount of stones in the soil (none, few, medium, many)

carob_script <- function(path) {

"
Weed survey in upland rice cropping system in Madagascar (2015)

Characterization of weed communities in rain-fed rice-based cropping systems in the Middle West area of Vakinankaratra in Madagascar. Abundance scale notation 1-9. Intership within DP SPAD (FOFIFA - Cirad). This dataset covers 544 plant surveys for 79 weed species.
"

issues <- "
	Species scores of 12 surveys (MAD-RAK-462 to -473) are copies of the third visit; only their total cover is used
	hill_density is the number of hills, not of plants; the number of plants per hill is not known
"

notes <- "
	The data come from the original sheet (Enherbement_paysans); Facteurs has pH, density and mulch cover damaged by Excel
	Cover is the percentage in the original sheet; the codes for 5 species scores and 41 totals are wrong
	One plot is 15 km from the others in the same place (likely an error); its coordinates are NA
	136 plots were visited four times; plot_id identifies the plot
	Eight plots have another planting date at the third visit; the date of the first visit is used
	DAP is computed from the date and the planting date
	First weedings of 26 and 27 December 2015 are taken as 2014; the survey ended in March 2015
	Impossible weeding dates (before planting, 2002, and 29 February 2015) are NA
	Seed treatment \"40cm\" (one plot) is NA
	NOT PROCESSED: names of farmers, location of the houses, moist soil color, rock type, intercrop variety and spacing
"

	uri <- "doi:10.18167/DVN1/NQYPEY"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=0,
		data_organization = "CIRAD;FOFIFA",
		publication = NA,
		project = "DP SPAD;STRADIV",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "MAD-RAK-2015-RIZ-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Floristique")
	# surveys in columns (from column 4) and variables in rows; species from row 73
	r2 <- carobiner::read.excel(f, sheet="Enherbement_paysans", col_names=FALSE, col_types="text")

	r <- data.frame(t(r2[1:72, -(1:3)]))
	colnames(r) <- trimws(r2[[1]][1:72])
	# the surveys have the same order in both sheets
	ids <- colnames(r1)[-1]
	stopifnot(all(as.integer(r[["No releve"]]) == as.integer(sub("MAD-RAK-", "", ids))))
	plot <- rep(1:136, 4)

	# translate the crops
	r$crop <- tolower(r[["Culture 2014-2015"]])
	r$previous <- gsub(" *\\+ *", ";", tolower(r[["Precedent cultural 2013-2014"]]))
	r$previous <- gsub("jachere stylo|stylo jachere|stylo", "stylosanthes", r$previous)
	r$previous <- sub("muc(una)?$", "velvet bean", r$previous)
	r$mulch <- sub("bozaka", "grass", gsub("stylo", "stylosanthes", tolower(r[["Type de residus de culture"]])))
	r$mulch <- sub("non", "none", gsub("\\+", ";", sub("muc$", "velvet bean", r$mulch)))
	french <- c("arachide", "jachere", "mais", "manioc", "niebe", "pois de terre", "riz", "soja", "sorgho")
	english <- c("groundnut", "none", "maize", "cassava", "cowpea", "bambara groundnut", "rice", "soybean", "sorghum")
	for (i in 1:length(french)) {
		r$crop <- gsub(french[i], english[i], r$crop)
		r$previous <- gsub(french[i], english[i], r$previous)
		r$mulch <- gsub(french[i], english[i], r$mulch)
	}

	planting <- as.numeric(r[["Date de semis"]])[plot]
	date <- as.numeric(r[["Date de notation parcelle"]])
	weeding <- r[, c("Date de premier desherbage", "Date de deuxieme desherbage", "Date de troisieme desherbage")]
	weeding[weeding == "18/12/14"] <- "41991"
	weeding[weeding == "42364.0"] <- "41999"
	weeding[weeding == "42365.0"] <- "42000"
	weeding[weeding == "02/29/15" | weeding == "non"] <- NA
	weeding <- as.matrix(data.frame(lapply(weeding, as.numeric)))
	weeding[weeding < planting] <- NA
	weeding <- as.character(as.Date(weeding, origin="1899-12-30"))
	weeding <- apply(matrix(weeding, ncol=3), 1, \(i) paste(na.omit(i), collapse=";"))
	weeding[weeding == ""] <- NA

	# 0.0 if there is no mulch
	mulch <- 1000 * as.numeric(sub("#DIV/0!", "0", r[["Poids couverture t/ha"]]))
	manure <- c("non"="none", "bovin"="cattle dung", "bovin+porc"="cattle dung;animal dung", "compost"="compost", "porc + compost"="animal dung;compost")
	# hills in 8 circles to hills per ha, as in "Densite culture 1 poq/ha"
	hills <- 30151.13255

	d <- data.frame(
		trial_id = ids,
		hhid = as.character(as.integer(r[["Numero agriculteur"]])),
		plot_id = as.character(plot),
		order = rep(1:4, each=136),
		country = "Madagascar",
		adm1 = "Vakinankaratra",
		adm2 = "Mandoto",
		adm3 = sub("Ankazo$", "Ankazomiriotra", r$Commune),
		location = r$Fokotany,
		longitude = as.numeric(r$Longitude),
		latitude = -as.numeric(r$Latitude),
		geo_from_source = TRUE,
		elevation = as.numeric(r$Altitude),
		land_slope = round(atan(as.numeric(r[["Pente en %"]]) / 100) * 180 / pi, 2),
		landscape_position = c("haut pente"="upper slope", "haut plat"="upland flat", "milieu pente"="middle slope", "milieu plat"="middle flat")[tolower(r[["Position topographique"]])],
		plot_area = as.numeric(r[["Surface de la parcelle (m2)"]]),
		field_age = as.numeric(r[["Age de la parcelle mise en culture"]]),
		CA_years = as.numeric(r[["Age en semis direct"]]),
		soil_type = r[["Nom malagasy sol"]],
		soil_color = gsub(" +", " ", sub(" /", "/", r[["Couleur code Munsell sec"]])),
		soil_pH = as.numeric(r$PH),
		soil_stoniness = c("non"="none", "un peu"="few", "moyen"="medium", "beaucoup"="many")[r$Cailloux],
		date = as.character(as.Date(date, origin="1899-12-30")),
		planting_date = as.character(as.Date(planting, origin="1899-12-30")),
		DAP = as.integer(date - planting),
		crop = sub(" *\\+.*$", "", r$crop),
		intercrops = ifelse(grepl("\\+", r$crop), sub("^.*\\+ *", "", r$crop), NA),
		previous_crop = r$previous,
		variety = sub("PRIMAVERA", "Primavera", r[["Variete culture 1"]]),
		seed_treatment = c("insector"="insector", "insctor"="insector", "non"="none")[tolower(r[["Traitement de semences culture 1"]])],
		row_spacing = as.numeric(r[["Ecartement entre lignes culture 1(Cm)"]]),
		hill_density = round(hills * as.numeric(r[["Densite culture principale 1 (8 cercles)"]])),
		intercrop_hill_density = round(hills * as.numeric(r[["Densite culture principale 2"]])),
		mulch = round(mulch),
		mulch_type = r$mulch,
		mulch_cover = as.numeric(r[["Couverture sol (4 cercles)"]]),
		OM_used = r[["Fumier(non-bovin-porc-porc+bovin)"]] != "non",
		OM_type = unname(manure[tolower(r[["Fumier(non-bovin-porc-porc+bovin)"]])]),
		fertilizer_used = r[["Engrais (date-type)"]] == "NPK",
		fertilizer_type = sub("non", "none", r[["Engrais (date-type)"]]),
		land_prep_method = c("non"="none", "charrue"="ploughing", "charrue/angady"="ploughing;hoeing")[tolower(r[["Labour (non-angady-charrue)"]])],
		herbicide_used = r[["Avant semis Herbicide type et dose"]] == "Glyphosat",
		herbicide_product = c("Glyphosat"="glyphosate", "non"="none")[r[["Avant semis Herbicide type et dose"]]],
		weeding_times = as.integer(r[["Nombres d`intervention de sarclage"]]),
		weeding_dates = weeding,
		weeding_labour = round(as.numeric(r[["Temps de sarclage Hj/ha"]]), 1),
		weed_cover = as.numeric(r[["Note de recouvrement  globale"]]),
		irrigated = FALSE,
		irrigation_method = "none",
		stress = "weeds",
		on_farm = TRUE,
		is_survey = TRUE
	)
	# 46.46903 at the first visit
	d$longitude[d$longitude == 46.903] <- 46.46903
	# 15 km from the other plots in the same place
	d[d$plot_id == "104", c("longitude", "latitude")] <- NA
	d$intercropped <- !is.na(d$intercrops)
	d$intercrop_hill_density[!d$intercropped | d$intercrop_hill_density == 0] <- NA
	d$weeding_done <- d$weeding_times > 0

	r3 <- r2[73:151, ]
	cover <- apply(r3[, -(1:3)], 2, as.numeric)
	i <- which(cover > 0, arr.ind=TRUE)
	long <- data.frame(
		trial_id = ids[i[,2]],
		weed_species = sub("^cassia", "Cassia", trimws(r3[[1]][i[,1]])),
		weed_species_cover = cover[i]
	)
	# spelling, as in the sister datasets
	typos <- c("Arachis hypogea"="Arachis hypogaea", "Eragrotis sp1"="Eragrostis sp1")
	i <- long$weed_species %in% names(typos)
	long$weed_species[i] <- typos[long$weed_species[i]]
	long$weed_species <- gsub(" sp[0-9]*$", " sp.", long$weed_species)
	# copies of MAD-RAK-326 to -337
	long <- long[!(long$trial_id %in% paste0("MAD-RAK-", 462:473)), ]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
