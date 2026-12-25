# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leafminer_adults: leafminer fly adults that emerged from the field sample of ~30 leaves (count)
# parasitoid_adults: parasitoid adults that emerged from the same sample (count)
# pupae: pupae from the same sample from which no adult emerged (count)
# larvae_per_leaflet: mean number of leafminer larvae per leaflet

## NEW VALUES
# pest: Liriomyza sativae (leaf miner fly)

carob_script <- function(path) {

"
Replication data for: Leafminer fly (Diptera: Agromyzidae) Occurrence, Distribution and Parasitoid Associations in Field and Vegetable Crops along the Peruvian Coast

Surveys to study the occurrence and distribution of leafminer fly and their associated parasitoids were conducted in the winter, from July to August 2003, and autumn cropping season, from April to May 2004, in ten agricultural production regions along the Peruvian coast from Tumbes (0º01´11' S) in the north of Peru to Tacna (18°21'05' S) in the south in a total of 29 provinces. In the different regions the production of field and vegetable crops as host plants of leafminer flies are not equally important, hence the sample size varied in each region. The survey did not take into account the different plant-protection measures and pesticide applications by farmers and therefore does not reflect undisturbed herbivore-parasitoid relationships. On average, 30 leafminer fly-infested leaves were randomly collected from each field sampled, covering a total of 459 fields, with 243 and 216 fields in the winter and autumn cropping season, respectively. During the daily surveys, the leaf samples collected were immediately stored in paper bags and afterwards transferred onto damp paper towels into plastic containers (15x25x10 cm) to avoid drying of the leaves. Leaf layers were separated with dry paper towels and all towels were changed at 2-day intervals for the following 6 days. Boxes were closed with a lid containing muslin windows (20x12 cm) for ventilation and kept at temperatures of 20ºC. After 7 to 10 days pupae were collected from the boxes and stored in plastic Petri dishes until adults of either leafminer flies or endoparasitoids hatched. Leaves were returned to the container to identify the ectoparastoids. Specimens were identified using conventional taxonomic keys and reference collections. Infested fields were registered based on visual assessment of presence or ausence of leafminer foliar damage. In each field, the infestation intensity was estimated by using a rating scale of four levels of leaf damage: no infestation (0%), low (1-25%), middle (26-50%) and high (> 50%) leaf infestation. These parameters were calculated in 30 plants randomly selected per field.
"

issues <- "
	The longitude of 5 fields in Piura is 80 deg 80' 99\", which has an invalid minute and
	an invalid second and cannot be interpreted; these fields have no longitude.
	In 15 of the 459 records leafminer_adults differs from the sum of the two Liriomyza
	counts (by up to 118) and in 17 records parasitoid_adults differs from the sum of the
	61 parasitoid counts (by -15 to +14); both the totals and the per-taxon counts are kept
	as reported.
	Nine fields in Lambayeque share one pair of coordinates while their altitudes increase
	by exactly 1 m per row (40.5 to 48.5 m), which looks like a spreadsheet fill.
	Tmin and Tmax are a single temperature per field and season, not a weather series.
"

notes <- "
	Missing: yield, yield_part, planting_date, harvest_date, fertilizer, irrigation and all
	other management; this is a field survey, not an experiment.
	Survey of leafminer flies and of their parasitoids in 459 farmers' fields in 10 regions
	along the Peruvian coast (Mujica & Kroschel 2011, doi:10.1603/EN10170): 243 fields in
	the winter season (July-August 2003) and 216 in the autumn season (April-May 2004).
	The counts are per field sample of about 30 infested leaves; foliar damage was rated on
	30 plants per field.
	Three trailing empty rows of the spreadsheet were dropped.
	The longitude of 4 fields in Moquegua and Tacna is 70 deg 49' 97\"; the 97 seconds were
	read as 49.97 minutes, which is 1.5 km from the position obtained by letting the
	seconds run over into minutes, so geo_uncertainty was set to 2000 m for those 4 rows.
	Crop names were matched to terminag (bean -> common bean, cowpea bean -> cowpea,
	soja -> soybean, alfalfa -> lucerne, green pea -> pea, scallion -> green onions,
	sweet pepper -> bell pepper, wild watermelon -> watermelon, yellow peruvian chili ->
	chili pepper).
	The two Liriomyza species are in long as pest_species/pest_incidence and the 61
	parasitoid taxa as insect_species/insect_abundance; zero counts are kept, so long has a
	row for each of the 63 taxa for each of the 459 fields. Taxon names are as recorded,
	including 'Halticoptera I', which is probably 'Halticoptera sp. I'.
	Not processed: 'Total (LMF + Par + Pupae)', which equals the sum of its three terms for
	all 459 records, and the foliar damage class as text, which agrees with the 1-4 code for
	all 459 records.
	Not processed: 'Crop (Family plant)', which follows from the crop, and which has
	'muskmelon' instead of Cucurbitaceae for one record.
"

	uri <- "doi:10.21223/P3/MLHBIO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = "doi:10.1603/EN10170",
		project = "Control of the Leafminer, Liriomyza huidobrensis in Potatoes through IPM",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_severity;pest_incidence;insect_abundance;larvae_per_leaflet",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "subchapter 1.1_Survey dataset.xls"]
	r1 <- carobiner::read.excel(f1, na="NA")
	names(r1) <- trimws(names(r1))
	# the last three rows of the sheet are empty
	ok <- !is.na(r1$Region)

	lon <- gsub("[[:space:]]+", "", r1[["Longitude (DMS)"]][ok])
	# 70 deg 49' 97" read as 70 deg 49.97'; 80 deg 80' 99" cannot be interpreted
	moq <- lon == "70\u00b049'97\""
	lon[moq] <- "70\u00b049'58\""
	lon[lon == "80\u00b080'99\""] <- NA

	crop <- tolower(r1[["Crop (common name)"]][ok])
	crop <- carobiner::replace_values(crop,
		c("alfalfa", "bean", "cowpea bean", "green pea", "scallion", "soja",
			"sweet pepper", "wild watermelon", "yellow peruvian chili"),
		c("lucerne", "common bean", "cowpea", "pea", "green onions", "soybean",
			"bell pepper", "watermelon", "chili pepper")
	)

	d <- data.frame(
		country = "Peru",
		adm1 = carobiner::fix_name(r1$Region[ok], "title"),
		latitude = round(carobiner::dms_to_dd(r1[["Latitude (DMS)"]][ok], default_hem="S"), 5),
		longitude = round(carobiner::dms_to_dd(lon, default_hem="W"), 5),
		elevation = as.numeric(r1[["Altitude (m)"]][ok]),
		geo_from_source = TRUE,
		season = tolower(r1$Season[ok]),
		crop = crop,
		tmin = as.numeric(r1$Tmin[ok]),
		tmax = as.numeric(r1$Tmax[ok]),
		pest_severity = as.character(as.integer(r1[["Foliar damage (no damage=1;low = 2; middle=3; high=4)"]][ok])),
		severity_scale = "1-4 (1=no damage, 2=1-25%, 3=26-50%, 4=>50% leaf infestation)",
		leafminer_adults = as.integer(r1[["leafminer fly adults"]][ok]),
		parasitoid_adults = as.integer(r1[["Parasitoid adults"]][ok]),
		pupae = as.integer(r1[["Pupae (without emerging adults)"]][ok]),
		larvae_per_leaflet = round(as.numeric(r1[["Larva/ leaflet"]][ok]), 4),
		stress = "pests",
		on_farm = TRUE,
		is_survey = TRUE
	)

	d$record_id <- seq_len(nrow(d))
	# the winter season is July-August 2003 and the autumn season April-May 2004
	d$date <- ifelse(d$season == "winter", "2003", "2004")
	# one trial per region and season
	d$trial_id <- paste0(d$adm1, "_", d$season)
	d$geo_uncertainty <- ifelse(moq, 2000, NA)

	## counts per taxon; the first two of the 63 taxon columns are the leafminer flies
	taxa <- names(r1)[17:79]
	spp <- gsub("[[:space:]]+", " ", trimws(taxa))
	spp[1:2] <- c("Liriomyza sativae", "Liriomyza huidobrensis")

	d1long <- data.frame(
		record_id = rep(d$record_id, 2),
		trial_id = rep(d$trial_id, 2),
		date = rep(d$date, 2),
		pest_species = rep(spp[1:2], each=nrow(d)),
		pest_incidence = as.integer(as.matrix(r1[ok, taxa[1:2]]))
	)

	d2long <- data.frame(
		record_id = rep(d$record_id, length(taxa) - 2),
		trial_id = rep(d$trial_id, length(taxa) - 2),
		date = rep(d$date, length(taxa) - 2),
		insect_species = rep(spp[-(1:2)], each=nrow(d)),
		insect_abundance = as.character(as.integer(as.matrix(r1[ok, taxa[-(1:2)]])))
	)

	long <- carobiner::bindr(d1long, d2long)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
