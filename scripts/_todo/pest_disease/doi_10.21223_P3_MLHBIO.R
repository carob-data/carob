# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leafminer_adults: count of leafminer fly adults emerging from the ~30-leaflet field sample
# parasitoid_adults: count of parasitoid adults emerging from the sample
# pupae: count of pupae without emerging adults
# larvae_per_leaflet: mean number of leafminer larvae per leaflet

## NEW VALUES
# season: winter, autumn (Peruvian coastal cropping seasons)

carob_script <- function(path) {

"
Replication data for: Leafminer fly (Diptera: Agromyzidae) Occurrence, Distribution and Parasitoid Associations in Field and Vegetable Crops along the Peruvian Coast

Surveys to study the occurrence and distribution of leafminer fly and their associated parasitoids were conducted in the winter, from July to August 2003, and autumn cropping season, from April to May 2004, in ten agricultural production regions along the Peruvian coast from Tumbes (0º01´11' S) in the north of Peru to Tacna (18°21'05' S) in the south in a total of 29 provinces. In the different regions the production of field and vegetable crops as host plants of leafminer flies are not equally important, hence the sample size varied in each region. The survey did not take into account the different plant-protection measures and pesticide applications by farmers and therefore does not reflect undisturbed herbivore-parasitoid relationships. On average, 30 leafminer fly-infested leaves were randomly collected from each field sampled, covering a total of 459 fields, with 243 and 216 fields in the winter and autumn cropping season, respectively. During the daily surveys, the leaf samples collected were immediately stored in paper bags and afterwards transferred onto damp paper towels into plastic containers (15x25x10 cm) to avoid drying of the leaves. Leaf layers were separated with dry paper towels and all towels were changed at 2-day intervals for the following 6 days. Boxes were closed with a lid containing muslin windows (20x12 cm) for ventilation and kept at temperatures of 20ºC. After 7 to 10 days pupae were collected from the boxes and stored in plastic Petri dishes until adults of either leafminer flies or endoparasitoids hatched. Leaves were returned to the container to identify the ectoparastoids. Specimens were identified using conventional taxonomic keys and reference collections. Infested fields were registered based on visual assessment of presence or ausence of leafminer foliar damage. In each field, the infestation intensity was estimated by using a rating scale of four levels of leaf damage: no infestation (0%), low (1-25%), middle (26-50%) and high (> 50%) leaf infestation. These parameters were calculated in 30 plants randomly selected per field.
"

	issues <- "
	Two DMS longitudes invalid (minutes/seconds >= 60): Piura \"80°80'99\\\"\" (5 rows) and Moquegua/Tacna \"70°49'97\\\"\" (4 rows); corrected, geo_from_source = FALSE on those 9 rows.
	In 15 rows leafminer_adults exceeds L. sativae + L. huidobrensis; in 17 rows parasitoid_adults differs from taxon sum; totals and per-taxon counts kept.
	Tmin and Tmax are site/season temperatures attached to each survey row, not a daily weather series.
	"

	notes <- "
	Field survey of leafminer flies and parasitoids across 459 fields in 10 coastal regions of Peru (Mujica & Kroschel 2011, doi:10.1603/EN10170).
	Winter Jul-Aug 2003 (243 fields); autumn Apr-May 2004 (216 fields). Trailing Excel summary rows dropped.
	Foliar damage in pest_severity (1-4 scale); per-taxon counts for 2 leafminers and 61 parasitoids in long.
	Crop names standardized to terminag (bean->common bean, alfalfa->lucerne, etc.). DMS lack hemisphere; all Peruvian coast (S, W).
	Not processed: 1.1_dictionary.xls codebook.
	Not processed: Crop (Family plant); foliar damage text label (1-to-1 with pest_severity code).
	Not processed: Total (LMF + Par + Pupae) sum column.
	"

	uri <- "doi:10.21223/P3/MLHBIO"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = "doi:10.1603/EN10170",
		project = "Control of the Leafminer, Liriomyza huidobrensis in Potatoes through IPM",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_severity;insect_abundance",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 90,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "subchapter 1.1_Survey dataset.xls"]
	r1 <- carobiner::read.excel(f1, na="NA")
	names(r1) <- trimws(names(r1))
	# Drop trailing Excel summary/blank rows (rows 460-462)
	ok <- !is.na(r1$Region)

	lon_raw <- gsub("[[:space:]]+", "", trimws(as.character(r1[["Longitude (DMS)"]][ok])))
	lon <- carobiner::dms_to_dd(lon_raw, default_hem="W")
	bad_piura <- lon_raw == "80°80'99\""
	bad_moq <- lon_raw == "70°49'97\""
	# Piura: treat as decimal degrees 80.8099 W; Moquegua/Tacna: decimal minutes 70°49.97'
	lon[bad_piura] <- -80.8099
	lon[bad_moq] <- -(70 + 49.97 / 60)

	crop <- tolower(trimws(as.character(r1[["Crop (common name)"]][ok])))
	crop <- carobiner::replace_values(crop,
		c("alfalfa", "bean", "cowpea bean", "green pea", "scallion", "soja",
			"sweet pepper", "wild watermelon", "yellow peruvian chili"),
		c("lucerne", "common bean", "cowpea", "pea", "green onions", "soybean",
			"bell pepper", "watermelon", "chili pepper")
	)

	season <- tolower(trimws(as.character(r1$Season[ok])))

	d <- data.frame(
		record_id = seq_len(sum(ok)),
		trial_id = as.character(seq_len(sum(ok))),
		country = "Peru",
		adm1 = carobiner::fix_name(r1$Region[ok], "title"),
		latitude = round(carobiner::dms_to_dd(r1[["Latitude (DMS)"]][ok], default_hem="S"), 5),
		longitude = round(lon, 5),
		elevation = as.numeric(r1[["Altitude (m)"]][ok]),
		geo_from_source = !(bad_piura | bad_moq),
		date = ifelse(season == "winter", "2003", "2004"),
		season = season,
		crop = crop,
		tmin = as.numeric(r1$Tmin[ok]),
		tmax = as.numeric(r1$Tmax[ok]),
		pest_severity = as.character(as.integer(r1[["Foliar damage (no damage=1;low = 2; middle=3; high=4)"]][ok])),
		severity_scale = "1=no damage (0%);2=low (1-25%);3=middle (26-50%);4=high (>50%)",
		leafminer_adults = as.integer(r1[["leafminer fly adults"]][ok]),
		parasitoid_adults = as.integer(r1[["Parasitoid adults"]][ok]),
		pupae = as.integer(r1[["Pupae (without emerging adults)"]][ok]),
		larvae_per_leaflet = as.numeric(r1[["Larva/ leaflet"]][ok]),
		stress = "pests",
		on_farm = TRUE,
		is_survey = TRUE
	)

	known <- c(
		"Region", "Latitude (DMS)", "Longitude (DMS)", "Altitude (m)", "Season", "Tmax", "Tmin",
		"Crop (common name)", "Crop (Family plant)",
		"Foliar damage (low = 1-25%; middle=26-50%; high>50%)",
		"Foliar damage (no damage=1;low = 2; middle=3; high=4)",
		"leafminer fly adults", "Parasitoid adults", "Pupae (without emerging adults)",
		"Total (LMF + Par + Pupae)", "Larva/ leaflet"
	)
	taxa <- setdiff(names(r1), known)
	taxa_clean <- gsub("[[:space:]]+", " ", trimws(taxa))
	taxa_clean[taxa_clean == "L. sativae"] <- "Liriomyza sativae"
	taxa_clean[taxa_clean == "L. huidobrensis"] <- "Liriomyza huidobrensis"

	dlong <- do.call(rbind, lapply(seq_along(taxa), function(i) {
		data.frame(
			record_id = d$record_id,
			date = d$date,
			order = as.integer(i),
			insect_species = taxa_clean[i],
			insect_abundance = as.character(as.integer(r1[[taxa[i]]][ok]))
		)
	}))
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
