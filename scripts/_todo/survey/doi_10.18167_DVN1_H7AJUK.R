# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# bunds: small dikes that keep water on the field (none, bunds, basins)
# field_age: class of the number of years that the field has been cultivated

carob_script <- function(path) {

"
Weed surveys in muskwari sorghum in Northern Cameroon (1999)

Study of the weed flora of flood sorghum (Muskwari) in the karal soil areas in Northern Cameroon, within the framework of the PRASAC project. Abundance index rating 1-9. This dataset covers 52 plant surveys for 64 weed species.
"

issues <- "
	Coordinates are for the villages, not for the fields
	Ten surveys are from October and November 2000, after the period (August and September 1999) in the description
"

notes <- "
	Cover comes from the percentages in the original sheet; 15 scores of 70% were coded as 3 (15%) in Floristique
	Fields were visited up to three times; plot_id identifies the field (village and field number)
	The water on the fields is held by natural floods and bunds, so irrigated is FALSE
	NOT PROCESSED: year (wrong, filled by Excel), remarks on the flooding, duplicate soil and age classes
"

	uri <- "doi:10.18167/DVN1/H7AJUK"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "CIRAD;IRAD",
		publication = "https://agritrop.cirad.fr/476748/;https://agritrop.cirad.fr/488288/",
		project = "PRASAC",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "CAM-MAR-1999-MSK-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	# species in rows (from row 20) and surveys in columns (from column 7); cover in %
	r2 <- carobiner::read.excel(f, sheet="Donnée originales", col_names=FALSE, col_types="text")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])

	soils <- c("sado-bale"="saado-bale", "sadoore"="saadoore", "mbulu labouré"="mbuluwol", "mbuluwol labouré"="mbuluwol", "mbuluuwol fauché"="mbuluwol", "rufirdewal (passage de l'eau)"="rufirdewal")
	i <- r$type_karal %in% names(soils)
	r$soil <- r$type_karal
	r$soil[i] <- soils[r$type_karal[i]]

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		plot_id = paste0(r$village, as.integer(r$parcelle)),
		country = "Cameroon",
		adm1 = "Extrême-Nord",
		location = sub("Sjapai", "Djapai", r$Lieu),
		date = as.character(as.Date(as.numeric(r$date), origin="1899-12-30")),
		crop = "sorghum",
		field_age = c(j="<10 years", m="20-30 years", v=">=50 years")[r$an.culture2],
		soil_type = r$soil,
		landscape_position = c(s="upper slope", m="middle slope", b="lower slope")[r$position],
		land_prep_method = c(o="tillage", n="none")[r$Wsol],
		bunds = c(n="none", o="bunds", p="basins")[r$diguettes],
		# n = no, no = temporary, o = yes
		flood = r$inondation2 != "n",
		flooded = r$inondation2 == "o",
		irrigated = FALSE,
		irrigation_method = "none",
		stress = "weeds",
		intercropped = FALSE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	geo <- data.frame(
		location = c("Balaza", "Diguir", "Dargala", "Gawel", "Djapai", "Salak"),
		latitude = c(10.6923, 10.7183, 10.5273, 10.4101, 10.4333, 10.4558),
		longitude = c(14.4752, 14.5035, 14.6034, 14.0999, 14.3167, 14.2541),
		geo_uncertainty = 5000,
		geo_source = "Village center",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	ids <- unlist(r2[4, -(1:6)])
	global <- as.numeric(unlist(r2[19, -(1:6)]))
	d$weed_cover <- global[match(d$trial_id, ids)]

	r3 <- r2[-(1:19), ]
	r3 <- r3[!is.na(r3[[2]]), ]
	cover <- apply(r3[, -(1:6)], 2, as.numeric)
	i <- which(cover > 0, arr.ind=TRUE)
	long <- data.frame(
		trial_id = unname(ids[i[,2]]),
		# without the authors of the name
		weed_species = sub("^(\\S+ \\S+( (var\\.|subsp\\.) \\S+)?).*$", "\\1", trimws(r3[[1]][i[,1]])),
		weed_species_cover = cover[i]
	)

	# use the accepted names
	long$weed_species <- gsub(" sp[0-9]*$", " sp.", long$weed_species)
	long$weed_species <- carobiner::replace_values(long$weed_species, c(
		"Eriochloa barbatus" = "Eriochloa barbata", "Stylochaeton lancifolium" = "Stylochiton lancifolius"
	))
	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
