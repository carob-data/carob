# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# blast_affected: TRUE for districts with wheat blast in 2016 (checked: disease, disease_severity)

carob_script <- function(path) {

"
Quantifying wheat blast disease induced yield and production losses of wheat: A quasi-natural experiment

Applying the difference-in-difference (DID) estimation procedure, this study quantifies the wheat blast (Magnaporthe oryzae pathotype Triticum) induced losses in wheat yield, quantity of wheat sold, consumed, or stored, as well as wheat grain value in Bangladesh in 2016 following a disease outbreak that affected over 15,000 hectares. Estimates show that the blast-induced yield loss was 540 kg ha-1 on average for households in the blast-affected districts. Estimated total wheat production loss was approximately 8,205 tons worth USD 2.1 million following the outbreak.
Based on these insights, we discuss the need for long-term assured investment and concerted research efforts in controlling transboundary diseases such as wheat blast, including the importance of weather-forecast driven early warning systems and the dissemination of blast-resistant varieties.
"

issues <- "
	blast_affected is for the district; it is not known which households had wheat blast.
	Nine wheat areas of more than 4 ha are not possible for their harvest (e.g. 120 kg from 13 ha); area and yield are NA.
	The price of wheat is 15 BDT/kg for all households in 2010; probably an assumed value.
	The cost of insecticides is for all crops and was not used.
"

notes <- "
	Wheat growers in the Household Income and Expenditure Surveys of Bangladesh of 2010 and 2016. These are different households.
	yield is the total harvest divided by the wheat area of the household.
	Harvests of 0 in 2016 in the districts with blast are complete losses and are 0. Other harvests of 0 (7) are NA.
	Yields below 10 kg/ha or above 10 t/ha were set to NA.
	The year is that of the survey. Wheat is planted in November or December of the year before.
	Farm sizes above 20 ha and prices above 60 BDT/kg were set to NA.
	District names are as in GADM 4.1. Coordinates are the approximate center of the district.
	NOT PROCESSED: monthly weather of the districts, crop income, consumption and stock of wheat, schooling and age of the spouse.
	MISSING: varieties, inputs, dates, coordinates.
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
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	r <- carobiner::read.dta(ff[basename(ff) == "bldata.dta"])

	districts <- c("B.Baria"="Brahamanbaria", "ChapaiNG"="Nawabganj", "Kusthia"="Kushtia", "Mymemsingh"="Mymensingh", "Sirajgonj"="Sirajganj")
	adm2 <- trimws(r$dist)
	adm2 <- ifelse(adm2 %in% names(districts), districts[adm2], adm2)

	d <- data.frame(
		country = "Bangladesh",
		adm1 = ifelse(adm2 %in% c("Jamalpur", "Mymensingh"), "Mymensingh", carobiner::fix_name(r$divi, "title")),
		adm2 = adm2,
		location = carobiner::fix_name(gsub("ShibChar", "Shib Char", r$upa), "title"),
		hhid = r$id,
		trial_id = r$id,
		planting_date = as.character(r$year - 1),
		harvest_date = as.character(r$year),
		season = "rabi",
		crop = "wheat",
		field_size = ifelse(r$wheha > 4, NA, r$wheha),
		yield = r$tpro / r$wheha,
		yield_part = "grain",
		yield_isfresh = TRUE,
		cropland = ifelse(r$tland > 20, NA, r$tland),
		crop_amount_sold = r$soldkg,
		crop_price = ifelse((r$whpri1 == 0) | (r$whpri1 > 60), NA, r$whpri1),
		currency = "BDT",
		hh_size = r$fm,
		age = r$hage,
		sex = c("MALE"="male", "1"="male", "FEMALE"="female", "0"="female")[r$hsex],
		education_years = r$hscl,
		blast_affected = (r$affected == 1) & (r$year == 2016),
		on_farm = TRUE,
		is_survey = TRUE
	)

	loss <- (r$tpro == 0) & d$blast_affected
	d$yield[is.na(d$field_size) | (d$yield > 10000) | ((d$yield < 10) & !loss)] <- NA

	geo <- data.frame(
		adm2 = c("Brahamanbaria", "Bandarban", "Bhola", "Chandpur", "Nawabganj", "Chuadanga", "Comilla", "Faridpur", "Gazipur",
			"Gopalganj", "Habiganj", "Jamalpur", "Jessore", "Jhalokati", "Jhenaidah", "Kishoreganj", "Kushtia", "Madaripur", "Magura",
			"Manikganj", "Meherpur", "Mymensingh", "Naogaon", "Narail", "Natore", "Noakhali", "Pabna", "Rajbari", "Rajshahi",
			"Rangamati", "Satkhira", "Shariatpur", "Sirajganj", "Tangail"),
		latitude = c(23.957, 22.195, 22.686, 23.233, 24.596, 23.640, 23.461, 23.607, 23.999,
			23.005, 24.375, 24.937, 23.166, 22.641, 23.545, 24.445, 23.901, 23.164, 23.487,
			23.864, 23.762, 24.747, 24.794, 23.173, 24.421, 22.872, 24.006, 23.757, 24.374,
			22.653, 22.719, 23.242, 24.453, 24.251),
		longitude = c(91.112, 92.218, 90.648, 90.671, 88.277, 88.842, 91.181, 89.843, 90.420,
			89.827, 91.416, 89.938, 89.208, 90.199, 89.153, 90.777, 89.120, 90.190, 89.420,
			90.005, 88.632, 90.420, 88.932, 89.513, 88.986, 91.097, 89.237, 89.644, 88.604,
			92.178, 89.071, 90.435, 89.701, 89.917),
		geo_uncertainty = 35000,
		geo_source = "center of the district",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
