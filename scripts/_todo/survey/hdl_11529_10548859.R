# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# blast_affected: logical; household district is in the 2016 wheat-blast treatment group (checked terminag disease/stress).

carob_script <- function(path) {

"
Quantifying wheat blast disease induced yield and production losses of wheat: A quasi-natural experiment

Household wheat yield in Bangladesh before and after the 2016 wheat blast outbreak.
"

	issues <- "
	Extreme wheat yields (max 24,710 kg/ha) are kept as reported.
	Jamalpur is stored under adm1 Mymensingh to match GADM 4.1 division boundaries.
	"

	notes <- "
	HIES wheat-growing households in 46 blast-vulnerable Bangladesh districts for 2010 and 2016 (doi:10.1017/aae.2023.2).
	District centroids are assigned for georeferencing (no household GPS); geo_from_source = FALSE.
	blast_affected marks districts in the 2016 wheat-blast outbreak treatment group; disease is set for 2016 affected rows.
	Wheat price (whpri1) is BDT/kg; soldkg is kg sold; insxp/wheha is insecticide cost per ha.
	Not processed: Climate/weather controls (huj/huf/hum, rnj/rnf/rnm, txj/txf/txm) and DID interaction dummies (y16, afd16, fem16).
	Not processed: Crop income shares, insurance expenditure, and spouse demographics (sscl, sage).
	Not processed: prodlossfinal.do: Stata analysis script (inspected for variable labels).
	"

	uri <- "hdl:11529/10548859"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = "doi:10.1017/aae.2023.2",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "bldata.dta"]

	# r1: HIES wheat households 2010 and 2016 with blast-affected district flag
	r1 <- carobiner::read.dta(f1)

	adm1 <- carobiner::fix_name(as.character(r1$divi), "title")
	adm2 <- trimws(as.character(r1$dist))
	adm2[adm2 == "B.Baria"] <- "Brahmanbaria"
	adm2[adm2 == "ChapaiNG"] <- "Chapai Nawabganj"
	adm2[adm2 == "Kusthia"] <- "Kushtia"
	adm2[adm2 == "Mymemsingh"] <- "Mymensingh"
	adm2[adm2 == "Sirajgonj"] <- "Sirajganj"
	adm2 <- carobiner::fix_name(adm2, "title")
	# GADM 4.1: Jamalpur district sits in Mymensingh division
	adm1[adm2 == "Jamalpur"] <- "Mymensingh"

	sex <- toupper(trimws(as.character(r1$hsex)))
	sex[sex %in% c("MALE", "1")] <- "male"
	sex[sex %in% c("FEMALE", "0")] <- "female"
	sex[!sex %in% c("male", "female")] <- NA_character_

	wheha <- as.numeric(r1$wheha)
	ins_cost <- ifelse(!is.na(wheha) & wheha > 0, as.numeric(r1$insxp) / wheha, NA_real_)

	d <- data.frame(
		country = "Bangladesh",
		adm1 = adm1,
		adm2 = adm2,
		location = carobiner::fix_name(as.character(r1$upa), "title"),
		hhid = as.character(r1$id),
		trial_id = paste(r1$id, r1$year),
		planting_date = as.character(as.integer(r1$year)),
		crop = "wheat",
		yield = as.numeric(r1$yield),
		yield_part = "grain",
		yield_isfresh = FALSE,
		field_size = wheha,
		farmland = as.numeric(r1$tland),
		crop_amount_sold = as.numeric(r1$soldkg),
		crop_price = as.numeric(r1$whpri1),
		currency = "BDT",
		insecticide_cost = ins_cost,
		hh_size = as.numeric(r1$fm),
		age = as.numeric(r1$hage),
		sex = sex,
		education_years = as.numeric(r1$hscl),
		blast_affected = as.numeric(r1$affected) == 1,
		disease = ifelse(as.numeric(r1$affected) == 1 & as.integer(r1$year) == 2016, "wheat blast", NA_character_),
		on_farm = TRUE,
		is_survey = TRUE,
		stringsAsFactors = FALSE
	)

	# Approximate district centroids (geo_from_source = FALSE)
	geo <- data.frame(
		adm2 = c("Brahmanbaria", "Bandarban", "Bhola", "Chandpur", "Chapai Nawabganj", "Chuadanga",
			"Comilla", "Faridpur", "Gazipur", "Gopalganj", "Habiganj", "Jamalpur", "Jessore",
			"Jhalokati", "Jhenaidah", "Kishoreganj", "Kushtia", "Madaripur", "Magura", "Manikganj",
			"Meherpur", "Mymensingh", "Naogaon", "Narail", "Natore", "Noakhali", "Pabna", "Rajbari",
			"Rajshahi", "Rangamati", "Satkhira", "Shariatpur", "Sirajganj", "Tangail"),
		latitude = c(23.957, 22.195, 22.686, 23.233, 24.596, 23.640,
			23.461, 23.607, 23.999, 23.005, 24.375, 24.937, 23.166,
			22.641, 23.545, 24.445, 23.901, 23.164, 23.487, 23.864,
			23.762, 24.747, 24.794, 23.173, 24.421, 22.872, 24.006, 23.757,
			24.374, 22.653, 22.719, 23.242, 24.453, 24.251),
		longitude = c(91.112, 92.218, 90.648, 90.671, 88.277, 88.842,
			91.181, 89.843, 90.420, 89.827, 91.416, 89.938, 89.208,
			90.199, 89.153, 90.777, 89.120, 90.190, 89.420, 90.005,
			88.632, 90.420, 88.932, 89.513, 88.986, 91.097, 89.237, 89.644,
			88.604, 92.178, 89.071, 90.435, 89.701, 89.917),
		geo_uncertainty = 35000,
		geo_source = "district centroid",
		geo_from_source = FALSE,
		stringsAsFactors = FALSE
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE, sort=FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
