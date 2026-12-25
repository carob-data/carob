# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seeds_per_pod: number of seeds per pod

carob_script <- function(path) {

"
Phenotypic evaluation data of medium duration disease resistant Pigeonpea hybrids trial for year 2016-17

This dataset contains phenotypic evaluation data of medium duration disease resistant Pigeonpea hybrids trials. Research work was conducted at ICRISAT Center, Patancheru . Pigeonpea is a very important grain legume crop for food and other uses in Asia and Africa. It is often cross-pollinated species with a diploid number of 2n= 2x22 and genome size of 858Mbp. Every year 50 to 100 and above new crosses (and also CMS hybrids) will be made evaluated in nurseries to develop new high yielding cultivars with adaptability to different climatic/agronomic zones. Based on their agronomic performance in nurseries for maturity time, branching pattern and number of branches, pod color, pod yield and other pest and diseases tolerance characters etc, the superior progenies will be selected and advanced to further generations. Progenies selected based on preliminary/nursery data will be evaluated along with controls in replicated (twice or thrice) trials every year for further agronomic evaluation and selection. The agronomic data (days to 50% flowering and/or maturity, plant height, grain yield, grain size and color etc) of the progenies evaluated were presented herewith. The trial details and plot sizes were given. This data helps us to select and advance further. Finally the few best progenies among them will be evaluated in on-farm trials (OFTs). The best performed progenies will be considered to promote/release in respective agronomic zones.
"

issues <- "
	Seeds per pod of plot 110 (ICPH 3496) is 0.6 versus 3.4-4.2 elsewhere; perhaps 3.6. Left as reported.
"

notes <- "
	Medium-duration pigeonpea hybrid trial MLT-MDDRPHT-1 (test 23) at ICRISAT Patancheru, 2016-17: 14 entries, 2 reps.
	Net plot is 4 rows x 3.4 m x 0.75 m = 10.2 m2 (gross 12 m2); used for yield and plant_density.
	Entries marked with (C) are checks: Asha and Maruti (both varieties).
	One Asha plot has Maruti as pedigree; the variety name was used.
	Coordinates are for field BP-14A, from the map linked in doi:10.21421/D2/IEOUV2.
	Not the same trial as MLT-MDDRPHT-2 (2015) in doi:10.21421/D2/IEOUV2; most hybrids differ.
	MISSING: yield_moisture, irrigated, planting_date (year only), harvest_date, N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: total, fertile, and sterile plants; all plants were fertile (sterility_index is 0).
"

	uri <- "doi:10.21421/D2/UXYVWE"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 2, minor = 2,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days;maturity_days;plant_height;seed_weight;sterility_index;seeds_per_pod",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Multi loction trial - medium duration disease resistant Pigeonpea hybrids trial (MLT-MDDRPHT-1.xlsx"]
	r <- carobiner::read.excel(f)
	# Column header ends with a non-breaking space
	seed_col <- grep("^Weight of 100 seeds", names(r), value = TRUE)

	raw_var <- trimws(r[["ICPH No"]])
	is_check <- grepl("\\(C\\)", raw_var)
	variety <- trimws(sub("\\s*\\(C\\)", "", raw_var))
	ped <- ifelse(is_check, NA_character_, gsub("\\s+", " ", trimws(r$Pedigree)))
	vtraits <- ifelse(is_check, "medium duration;check", "medium duration")

	d <- data.frame(
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT field BP-14A",
		crop = "pigeon pea",
		variety = variety,
		variety_type = ifelse(grepl("^ICPH", variety), "hybrid", "released variety"),
		variety_pedigree = ped,
		variety_traits = vtraits,
		treatment = variety,
		rep = as.integer(r[["Plot number"]] %/% 100),
		plot_id = as.character(r[["Plot number"]]),
		flowering_days = as.numeric(r[["Days to flowering"]]),
		maturity_days = as.numeric(r[["Days to maturity"]]),
		plant_height = as.numeric(r[["Plant height"]]),
		# Net plot area = 4 rows x 3.4 m x 0.75 m = 10.2 m2 (from metadata txt)
		plant_density = as.numeric(r[["Plant stand"]]) * 10000 / 10.2,
		sterility_index = 100 - as.numeric(r[["Fertile percentage"]]),
		seed_weight = as.numeric(r[[seed_col]]) * 10,
		seeds_per_pod = as.numeric(r[["Seeds per pod"]]),
		grain_color = tolower(trimws(r[["Seed base color"]])),
		yield = as.numeric(r[["Grain weight"]]) * 10000 / 10.2,
		yield_part = "seed",
		planting_date = "2016",
		row_spacing = 75,
		plot_length = 3.4,
		plot_width = 3,
		plot_area = 10.2,
		trial_id = "Patancheru_2016",
		trial_name = "MLT-MDDRPHT-1",
		on_farm = FALSE,
		is_survey = FALSE,
		# field BP-14A, from the map linked in doi:10.21421/D2/IEOUV2
		longitude = 78.2724,
		latitude = 17.5089,
		geo_uncertainty = 500,
		geo_source = "doi:10.21421/D2/IEOUV2",
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
