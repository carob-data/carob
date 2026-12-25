# R script for "carob"
# license: GPL (>=3)

## REJECTED
# The crop is not recorded for any of the 240 surveys (only "food crops"), and there is no total weed cover. The year is 2011 for all, although the surveys were done from 2011 to 2014.

carob_script <- function(path) {

"
Weed surveys in food crops in Center-East Côte d'Ivoire (2011-2014)

Inventory of weeds of food crops (cassava, maize, okra) in the Center-East of Côte d'Ivoire from 2011 to 2014. Rating in abundance index 1-5 transformed into scale 1-9. This dataset covers 140 plant surveys for 389 weed species.
"

issues <- "
	The crop of each field is not given (cassava, maize or okra); crop is \"unknown\"
	The surveys were done from 2011 to 2014, but the year is 2011 for all surveys in the data
	Description says 140 surveys, but the data have 240
	Species codes DAGWE, MZUBN and SCPRU have no name in the source
	The names of codes ABRPR and ABRCA (Abrus) may have been swapped in the source
"

notes <- "
	The scores were converted by the authors from a scale of 1 to 5 to a scale of 1 to 9
	Total weed cover was not recorded
	NOT PROCESSED: climate and intensification (the same for all surveys)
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
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "CDI-AWA-2011-VIV-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])
	r3 <- carobiner::read.excel(f, sheet="Données d'origine", col_names=FALSE)

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		country = "Côte d'Ivoire",
		adm1 = "Lacs",
		location = r$Lieu,
		# Midpoint of Dimbokro (6.647, -4.705) and Bongouanou (6.652, -4.204)
		latitude = 6.649,
		longitude = -4.455,
		geo_uncertainty = 30000,
		geo_source = "Midpoint of Dimbokro and Bongouanou (GeoNames)",
		geo_from_source = FALSE,
		date = as.character(as.integer(r$Annee)),
		crop = "unknown",
		land_use = "food crops",
		irrigated = FALSE,
		irrigation_method = "none",
		stress = "weeds",
		on_farm = TRUE,
		is_survey = TRUE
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

	# name and code of the species
	i <- which(r3[[2]] %in% r2[[1]])
	spp <- data.frame(code = r3[[2]][i], weed_species = trimws(r3[[1]][i]))
	long <- merge(long, spp, by="code", all.x=TRUE)
	i <- is.na(long$weed_species)
	long$weed_species[i] <- long$code[i]
	long$code <- NULL

	# spelling, as in the sister datasets
	typos <- c("Ageratum conizoides"="Ageratum conyzoides", "Arachis hypogea"="Arachis hypogaea", "Dactyloctenuim eagyptium"="Dactyloctenium aegyptium", "Latana camara"="Lantana camara", "Oplismenus burmannii"="Oplismenus burmanni", "Portulaca oleracaea"="Portulaca oleracea")
	i <- long$weed_species %in% names(typos)
	long$weed_species[i] <- typos[long$weed_species[i]]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
