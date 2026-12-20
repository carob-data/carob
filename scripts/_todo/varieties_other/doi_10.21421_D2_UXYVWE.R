# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seeds_per_pod: seeds per pod (count)
# fertility_plants: plants scored for pollen fertility per plot (count)

carob_script <- function(path) {

"
Phenotypic evaluation data of medium duration disease resistant Pigeonpea hybrids trial for year 2016-17

This dataset contains phenotypic evaluation data of medium duration disease resistant Pigeonpea hybrids trials. Research work was conducted at ICRISAT Center, Patancheru . Pigeonpea is a very important grain legume crop for food and other uses in Asia and Africa. It is often cross-pollinated species with a diploid number of 2n= 2x22 and genome size of 858Mbp. Every year 50 to 100 and above new crosses (and also CMS hybrids) will be made evaluated in nurseries to develop new high yielding cultivars with adaptability to different climatic/agronomic zones. Based on their agronomic performance in nurseries for maturity time, branching pattern and number of branches, pod color, pod yield and other pest and diseases tolerance characters etc, the superior progenies will be selected and advanced to further generations. Progenies selected based on preliminary/nursery data will be evaluated along with controls in replicated (twice or thrice) trials every year for further agronomic evaluation and selection. The agronomic data (days to 50% flowering and/or maturity, plant height, grain yield, grain size and color etc) of the progenies evaluated were presented herewith. The trial details and plot sizes were given. This data helps us to select and advance further. Finally the few best progenies among them will be evaluated in on-farm trials (OFTs). The best performed progenies will be considered to promote/release in respective agronomic zones.
"

	issues <- "
	Title says disease resistant but workbook has no disease scores; moved from pest_disease.
	Seeds per pod plot 110 (ICPH 3496, rep 1) is 0.6 vs 3.4-4.2 elsewhere; left as recorded.
	irrigated not stated; left NA.
	"

	notes <- "
	Missing: yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	Medium-duration pigeonpea hybrid trial MLT-MDDRPHT-1 at ICRISAT Patancheru BP 14A, 2016-17.
	12 ICPH hybrids + checks Asha/Maruti, 2 reps. Net plot 4x3.4x0.75 m = 10.2 m2.
	\"(C)\" stripped from variety into variety_type/variety_traits. All plots 100% fertile.
	Coords: ICRISAT Patancheru gazetteer (Dataverse field bbox not used).
	Not processed: Entry no (1-to-1 with ICPH No).
	Not processed: Total fertiles/steriles: redundant with fertility_plants and Fertile percentage (0 steriles).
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
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Multi loction trial - medium duration disease resistant Pigeonpea hybrids trial (MLT-MDDRPHT-1.xlsx"]
	r <- carobiner::read.excel(f)
	# Column header ends with a non-breaking space
	seed_col <- grep("^Weight of 100 seeds", names(r), value = TRUE)

	raw_var <- trimws(r[["ICPH No"]])
	is_check <- grepl("\\(C\\)", raw_var)
	variety <- trimws(sub("\\s*\\(C\\)", "", raw_var))
	ped <- ifelse(is_check, NA_character_, gsub("\\s+", " ", trimws(r$Pedigree)))
	vtraits <- ifelse(is_check, "medium duration; disease resistant; check", "medium duration; disease resistant")

	d <- data.frame(
		country = "India",
		adm1 = "Telangana",
		location = "ICRISAT Patancheru",
		site = "BP 14A",
		crop = "pigeon pea",
		variety = variety,
		variety_type = ifelse(is_check, "check", "hybrid"),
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
		fertility_plants = as.numeric(r[["Total plants"]]),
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
		trial_id = "1",
		trial_name = "MLT-MDDRPHT-1",
		on_farm = FALSE,
		is_survey = FALSE,
		# ICRISAT Patancheru station (Dataverse field bbox not used)
		longitude = 78.275,
		latitude = 17.511,
		geo_uncertainty = 2000,
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
