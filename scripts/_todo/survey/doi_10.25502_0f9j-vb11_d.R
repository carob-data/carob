# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cuttings_per_ha: number of stem cuttings (planting material) that can be obtained from the crop (/ha)
# diseased_part: plant part on which the disease was scored ("leaves" or "roots")

carob_script <- function(path) {

"
Cassava Yield Study, Certified seed vs recycled seed performance 2020

Evaluation of yield benefits of certified cassava seed.
"

issues <- "
	The unit of Age is not given; it is assumed to be months. Age is 0 for one field.
	Two farmers in category QDSR have an identifier that ends with CSE.
	Field 81 has 28 roots with a total weight of 0; its yield was set to NA.
	The title has 2020, but the metadata have August to October 2021 as the period; date is 2020.
	Severity is assumed to be on the usual scale of 1 to 5; the scale is not given.
"

notes <- "
	Each record is one farmer's field with one cultivar.
	Missing: planting_date, harvest_date, fertilizer and irrigated are not reported. The yield of one field is missing.
	The harvested area is not in the dictionary. It is 30 m2, or 20 m2 in the south, as the yield (FRY) equals tRwt_kg divided by this area.
	field_size is the size of the farmer's field (plot_size).
	Stems and cuttings per ha are the values per acre times 2.5, as in the source. They are missing in the lake zones, except cuttings.
	yield_marketable is the yield without the roots that are unmarketable because of cassava brown streak disease.
	Severity values are means, and are missing if there were no symptoms.
	Incidence is in %. pest_incidence is the percentage of plants with cassava green mite.
	The control group used recycled seed, according to the title of the dataset.
	Region Ruaha was changed to Mtwara and Shinyanya to Shinyanga. Coordinates of one field in Kurusanga are from another field in that village.
	hhid is the zone and FarmerID, because the numbers are used twice (in the lake zones and in the east and south).
	fwy_residue is the weight of the shoots; three values of 0 were set to NA.
	Not processed: MaxSh_cm, AveExsh_cm and AvShtppt (plant_height has the average shoot height), and r2Inc (roots with mild symptoms).
"

	uri <- "doi:10.25502/0f9j-vb11/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Cassava Yield Study",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "best-cassava-yield-study-data-2020.csv"]
	r1 <- read.csv(f1, na.strings=c("", " ", "NA"), strip.white=TRUE)
	# empty rows at the end
	r1 <- r1[!is.na(r1$Cultivar), ]

	d <- data.frame(
		record_id = 1:nrow(r1),
		hhid = paste0(r1$AEZone, "_", toupper(gsub(" ", "", r1$FarmerID))),
		country = "Tanzania",
		adm1 = r1$Region,
		adm2 = r1$District,
		location = carobiner::fix_name(r1$Village, "title"),
		latitude = r1$Lat,
		longitude = r1$Long,
		elevation = r1$Altitude,
		geo_from_source = TRUE,
		date = "2020",
		crop = "cassava",
		variety = r1$Cultivar,
		seed_source = r1$FarmCat,
		# from m2 to ha
		field_size = r1$plot_size / 10000,
		sampled_plot_area = ifelse(r1$AEZone == "SZ", 20, 30),
		# from months to days
		harvest_days = round(30.4 * r1$Age),
		plant_height = r1$Avg_psh,
		# from acre to ha
		stem_density = 2.5 * as.numeric(gsub(",", "", r1$StpAcre)),
		cuttings_per_ha = as.numeric(gsub(",", "", r1$AvgCutph)),
		# from t/ha to kg/ha
		yield = r1$FRY * 1000,
		yield_marketable = (r1$FRY - r1$uMFRY_CBSD) * 1000,
		yield_part = "roots",
		yield_isfresh = TRUE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	d$storage_density <- r1$Tnr * 10000 / d$sampled_plot_area
	# shoots; from kg per harvested area to kg/ha
	d$fwy_residue <- r1$tSwt_kg * 10000 / d$sampled_plot_area
	# 0 while there are shoots
	d$fwy_residue[d$fwy_residue == 0] <- NA
	d$harvest_days[d$harvest_days == 0] <- NA

	# roots were harvested, but the weight is 0
	i <- which(d$yield == 0)
	d$yield[i] <- d$yield_marketable[i] <- NA

	d$adm1 <- carobiner::replace_values(d$adm1, c("Ruaha", "Shinyanya"), c("Mtwara", "Shinyanga"))
	d$adm2 <- carobiner::replace_values(d$adm2,
		c("Lindi municipal", "Mbongwe", "Misenyi", "Morogoro munispal", "Mtwara municipal", "MusomaRural"),
		c("Lindi Municipal", "Mbogwe", "Missenyi", "Morogoro Municipal", "Mtwara Municipal", "Musoma Rural"))
	d$location <- carobiner::replace_values(d$location, c("Kilemera", "Mambebwa", "Shurazo"), c("Kilemela", "Mambegwa", "Churazo"))
	d$seed_source <- carobiner::replace_values(d$seed_source, c("CSE", "CTRL", "QDSR"),
		c("cassava seed entrepreneur", "recycled seed", "quality declared seed"))

	# from another field in the same village
	i <- which(is.na(d$latitude) & d$location == "Kurusanga")
	d$latitude[i] <- -1.8463
	d$longitude[i] <- 34.1317
	d$geo_from_source[i] <- FALSE
	d$geo_source <- NA
	d$geo_source[i] <- "another field in the same village"
	d$geo_uncertainty <- NA
	d$geo_uncertainty[i] <- 5000

	dlong <- data.frame(
		record_id = d$record_id,
		disease = rep(c("cassava mosaic", "cassava brown streak", "cassava brown streak"), each=nrow(d)),
		diseased_part = rep(c("leaves", "leaves", "roots"), each=nrow(d)),
		disease_severity = as.character(c(r1$CMD_sev, r1$CBSDsev, r1$rCBSDsev)),
		disease_incidence = as.character(c(r1$CMDinc, r1$LCBSDinc, r1$tCBSDinc)),
		severity_scale = "1-5"
	)
	dpest <- data.frame(
		record_id = d$record_id,
		pest_species = "Mononychellus tanajoa",
		pest_severity = as.character(r1$CGM_sev),
		pest_incidence = as.integer(r1$CGMinc),
		severity_scale = "1-5"
	)
	dlong <- dlong[!(is.na(dlong$disease_severity) & is.na(dlong$disease_incidence)), ]
	dlong <- carobiner::bindr(dlong, dpest)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
