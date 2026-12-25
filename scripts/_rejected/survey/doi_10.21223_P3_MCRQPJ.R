# R script for "carob"
# license: GPL (>=3)

## REJECTED
# A survey of 145 potato seed producers in Nakuru, Kenya.
# There are no harvests, yields or coordinates, and the unit of the plot sizes is not defined.

carob_script <- function(path) {

"
Dataset for: Agripreneurs in Potato Seed Multiplication: Baseline Evidence from Youth and Non-Youth in Nakuru County, Kenya

This baseline survey assesses the conditions, capacities, and constraints influencing the production, distribution, and adoption of potato innovations in Kenya. The study focuses on identifying opportunities to support youth- and non-youth-led agribusinesses—both female and male—as certified seed entrepreneurs within a decentralized and inclusive seed multiplication model.
"

issues <- "
	Agripreneur id 54 is on two rows.
	Gender is coded 1 and 2. The dictionary does not define the codes.
	The dictionary lists gps_latitude and gps_longitude. Those columns are not in the anonymized workbook.
	No latitude or longitude.
	missing variables: latitude, longitude
"

notes <- "
	Baseline of potato-seed agripreneurs in Nakuru County, Kenya, October 2025. The title and geographic coverage place the survey in Kenya, Nakuru County.
	The sub-county code is not defined in the dictionary. Each record fills exactly one ward block, and the block name is the sub-county: Njoroward, Molowards, KuresoiSouth, or KuresoiNorth_Ward.
	Village is text. The crop is potato.
	Not processed: Education, marital status, and the coded seed-source, storage, labour, and variety blocks. Units for quantity and price are codes.
	Not processed: Plot sizes. The unit code is not defined in the dictionary.
	Not processed: Phone numbers and the Word questionnaire.
	Not processed: 02_Data_dictionary_seed.xlsx: documentation or a codebook, not an observation table.
"

	uri <- "doi:10.21223/P3/MCRQPJ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 15
	)

	f <- ff[basename(ff) == "01_Data_POTATO_SEED_AGRIPRENEUR_BUSINESS_SURVEY_WIDE_Anonymized.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	sub <- rep(NA_character_, nrow(r))
	sub[!is.na(r$Njoroward)] <- "Njoro"
	sub[!is.na(r$Molowards)] <- "Molo"
	sub[!is.na(r$KuresoiSouth)] <- "Kuresoi South"
	sub[!is.na(r$KuresoiNorth_Ward)] <- "Kuresoi North"
	when <- as.Date(r$Date)

	d <- data.frame(
		trial_id = "Nakuru_potato_seed_2025",
		hhid = as.character(as.integer(r$Agripreneiur_ID)),
		country = "Kenya",
		adm1 = "Nakuru",
		adm2 = sub,
		location = carobiner::fix_name(trimws(as.character(r$village)), "title"),
		crop = "potato",
		hh_size = as.numeric(r$Household_size),
		age = as.numeric(r$Age),
		date = as.character(when),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)
	geo <- data.frame(
		adm2 = c("Kuresoi North", "Kuresoi South", "Molo", "Njoro"),
		latitude = c(-0.3167, -0.4333, -0.2479, -0.3304),
		longitude = c(35.6333, 35.6667, 35.7374, 35.9438)
	)
	m <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[m]
	d$longitude <- geo$longitude[m]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
