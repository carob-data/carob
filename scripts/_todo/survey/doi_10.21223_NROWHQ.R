# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pest_incidence_pct: percentage of the plants in the field with the pest (%)
# parish_crop_area: total area planted with crops registered in the parish (ha)
# crop_family: botanical family of the crops grown in the parish
# crop_family_area_pct: share of the area planted with crops in the parish that is
#   planted with crops of this family (%)

## NEW VALUES
# crop: tree tomato (Solanum betaceum; raw tomate_arbol)
# crop: cape gooseberry (Physalis peruviana; raw uvilla)

carob_script <- function(path) {

"
Dataset for: Surveillance of the potato psyllid and purple top associated to the agricultural landscape in Ecuador from 2018 to 2021

The psyllid (Bactericera cockerelli) and purple top are serious productivity concerns for the potato production in Ecuador. Unfortunately, it is still unknown the drivers that facilitate or limit the presence of the psyllid or the purple top in the farmers fields. To contribute to this gap of knowledge, we constructed a dataset with: (1) the surveillance information provided by Agrocalidad since 2018 until 2021 and (2) the surveys of agricultural area and productivity of Ecuador from 2018 until 2021. In this file, you can find two databases. The 'surveillance_psyllid' sheet refers to the surveillance of potato psyllid and the agricultural landscape composition present during the moment of data collection with 951 observations. The 'surveillance_pmp' sheet contains information of purple top and the agricultural landscape composition present during the moment of data collection with 309 observations. It is expected that this information contributes to understand better the drivers that affect the presence of the potato psyllid and purple top in the  Andes, and support the decision making to manage the potato psyllid and purple top.
"

issues <- "
	18 of the 1260 records have no parish code and no province name, and therefore no
	coordinates at all.
	Coordinates are the centres of the provinces; the parish is known (location_id) but
	could not be georeferenced without the INEC parish boundaries.
	Both apiaceae and umbeliferaceae are used as crop family names, although they are
	synonyms; they are kept as recorded.
"

notes <- "
	Missing: yield, yield_part, planting_date, harvest_date, fertilizer, irrigation and all
	other management; this is a phytosanitary surveillance record, not a field experiment.
	Agrocalidad surveillance (with CIP and the Technical University of Cotopaxi) of the
	potato psyllid (951 fields) and of potato purple top (309 fields) in Ecuador, 2018-2021,
	on six solanaceous host crops.
	Crops from the codes in 03_Data_dictionary: prinontomate and 'TOMATE (Lycopersicon
	esculentum)' -> tomato, papa -> potato, pepino_dulce -> pepino, pimiento -> bell pepper,
	tomate_arbol -> tree tomato, uvilla -> cape gooseberry.
	The province is taken from the first two digits of the parish code DPA_PARROQ; where
	nameprovincia is also given the two always agree. This recovers the province of 45
	records for which nameprovincia is missing.
	Province centres were taken from the memory of the LLM; geo_uncertainty is the
	approximate radius of the province.
	The dates of the purple top file are Excel serial numbers (origin 1899-12-30).
	The altitude of one record (a tree tomato field with no parish code) is 0 m while all
	other records are at 293 m or higher; it was set to NA as a corrupt GPS reading.
	The 38 crop family percentages are an attribute of the parish in the year of the survey
	(they sum to 100 for every parish and year), so they are stored in long. Empty cells
	mean that no crop of that family was recorded and were set to 0; no_definido is stored
	as 'unidentified'. 63 records have no landscape composition at all and so have no rows
	in long.
	Not processed: year, ual_prov, ual_cant and ual_parr (all contained in DPA_PARROQ or in
	fecha), superficie_can_total (always 100), presencia (presence if and only if
	incidencia > 0, for all 1260 records) and diagnostico (one pest or disease per file).
"

	uri <- "doi:10.21223/NROWHQ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP; AGROCALIDAD; UTC",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence_pct;disease_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "01_Data_Surveillance_of_the_potato_psyllid.xlsx"]
	f2 <- ff[basename(ff) == "02_Data_Surveillance_pmp.xlsx"]
	## potato psyllid surveillance
	r1 <- carobiner::read.excel(f1, na=c("", "NA"))
	## potato purple top surveillance
	r2 <- carobiner::read.excel(f2, na=c("", "NA"))

	crops <- c(papa="potato", pepino_dulce="pepino", pimiento="bell pepper",
		prinontomate="tomato", "tomate (lycopersicon esculentum)"="tomato",
		tomate_arbol="tree tomato", uvilla="cape gooseberry")

	# INEC province codes (the first two digits of the 6-digit parish code DPA_PARROQ)
	# with the centre of the province and its approximate radius
	geo <- data.frame(
		prov = c("01", "02", "03", "04", "05", "06", "08", "10", "11", "17", "18", "21"),
		adm1 = c("Azuay", "Bolívar", "Cañar", "Carchi", "Cotopaxi", "Chimborazo",
			"Esmeraldas", "Imbabura", "Loja", "Pichincha", "Tungurahua", "Sucumbíos"),
		longitude = c(-79.1542, -79.1069, -79.0304, -78.0759, -78.8565, -78.7208,
			-79.3500, -78.3709, -79.6559, -78.5936, -78.5071, -76.8500),
		latitude = c(-3.0141, -1.5872, -2.5324, 0.7702, -0.8580, -1.9750,
			0.7800, 0.4054, -4.0901, -0.1049, -1.2944, 0.0500),
		geo_uncertainty = c(92000, 63000, 55000, 67000, 62000, 75000,
			110000, 101000, 96000, 94000, 49000, 140000),
		geo_source = "LLM memory"
	)

	d1 <- data.frame(
		location_id = as.character(r1$DPA_PARROQ),
		prov = substr(sprintf("%06d", r1$DPA_PARROQ), 1, 2),
		elevation = as.numeric(r1$altitude),
		date = as.character(as.Date(r1$fecha)),
		crop = unname(crops[tolower(r1[["Especie vegetal"]])]),
		pest_species = "Bactericera cockerelli",
		pest_incidence_pct = as.numeric(r1$incidencia),
		parish_crop_area = as.numeric(r1$num_superficietotal_par),
		stress = "pests"
	)

	d2 <- data.frame(
		location_id = as.character(r2$DPA_PARROQ),
		prov = substr(sprintf("%06d", r2$DPA_PARROQ), 1, 2),
		elevation = as.numeric(r2$altitude),
		date = as.character(as.Date(r2$fecha, origin="1899-12-30")),
		crop = unname(crops[tolower(r2[["Especie vegetal"]])]),
		disease = "potato purple top",
		pathogen = "Candidatus phytoplasma",
		disease_incidence = paste0(r2$incidencia, "%"),
		parish_crop_area = as.numeric(r2$num_superficietotal_par),
		stress = "disease"
	)

	d <- carobiner::bindr(d1, d2)
	stopifnot(!anyNA(d$crop))
	d <- merge(d, geo, by="prov", all.x=TRUE, sort=FALSE)
	d$prov <- NULL
	d$record_id <- seq_len(nrow(d))
	d$country <- "Ecuador"
	# location x season: the fields surveyed in one parish in one year
	d$trial_id <- paste0(d$location_id, "_", substr(d$date, 1, 4))
	d$trial_id[is.na(d$location_id)] <- NA
	d$geo_from_source <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# a GPS elevation of 0 m is not possible for these fields
	d$elevation[d$elevation == 0] <- NA
	d$geo_uncertainty[is.na(d$longitude)] <- NA
	d$geo_source[is.na(d$longitude)] <- NA

	## composition of the area planted with crops in the parish, by botanical family
	fcols <- names(r1)[7:44]
	pf <- rbind(r1[, c("DPA_PARROQ", "year", "superficie_can_total", fcols)],
		r2[, c("DPA_PARROQ", "year", "superficie_can_total", fcols)])
	pf <- pf[!is.na(pf$superficie_can_total), ]
	pf <- pf[!duplicated(pf[, c("DPA_PARROQ", "year")]), ]
	fam <- sub("^(.)", "\\U\\1", fcols, perl=TRUE)
	fam[fcols == "no_definido"] <- "unidentified"

	plong <- data.frame(
		location_id = rep(as.character(pf$DPA_PARROQ), length(fcols)),
		year = rep(as.character(pf$year), length(fcols)),
		crop_family = rep(fam, each=nrow(pf)),
		crop_family_area_pct = as.numeric(unlist(pf[, fcols], use.names=FALSE))
	)
	# an empty cell means that no crop of this family was recorded in that parish and year
	plong$crop_family_area_pct[is.na(plong$crop_family_area_pct)] <- 0

	long <- merge(data.frame(record_id=d$record_id, trial_id=d$trial_id,
		location_id=d$location_id, year=substr(d$date, 1, 4)), plong,
		by=c("location_id", "year"))
	long$location_id <- NULL
	long$year <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
