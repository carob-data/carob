# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Farmer agroecological knowledge - CA3561

This dataset included information on 83 farmers' agroecological knowledge in  Phu Tho Phu Yen and Tay Ninh (CA3561).
"

	issues <- "
	The harvest is for 'the previous season', and only months are given. Years were derived from the interview date.
	The questions on fertilizer ask for kg of N and P per ha, but the amounts (up to 750 of 'P') are those of products.
	The grade of the NPK fertilizer is not given.
	Intercrop code 5 (1 record) is not explained in the dictionary.
"

	notes <- "
	One record for each farmer, for all cassava. If two varieties were grown, only the total harvest is known.
	Yield is the harvest of the previous season divided by the sum of the areas of the first and second variety.
	The crop is assumed to be in the field for 5 to 16 months to get the years from the months.
	If there are two planting and harvest periods only the first is used (13 farmers).
	N, P and K are NA because the grade of the fertilizer is not known.
	Pests and diseases are those that the farmer has seen in cassava (mealybug, red mites and witches broom).
	NOT PROCESSED: sales and buyers, knowledge of pests, natural enemies, training, gender roles, research priorities.
"

	uri <- "doi:10.21223/XLPW5U"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "01_CA3561_database_of_farmer_agroecological_knowledge.xlsx"]
	r <- carobiner::read.excel(f)

	varieties <- c("KM94", "KM419", "KM140", "La Tre", "KM98-5", "Du", "Mat Nguoc")
	area <- (r$Q211CASSAREA1 + r$Q211CASSAREA2) / 10000
	npk <- r$Q26FERTILIZERNPK1 + r$Q26FERTILIZERNPK2

	## for the crop harvested most recently, before the month of the interview
	interview <- as.Date(r$DATE)
	months <- (r$Q22HARVESTMONTH1 - r$Q22PLANTMONTH1) %% 12
	months <- ifelse(months < 5, months + 12, months)
	harvest_year <- 2014 - (r$Q22HARVESTMONTH1 >= as.integer(format(interview, "%m")))
	h <- harvest_year * 12 + r$Q22HARVESTMONTH1 - 1
	p <- h - months

	d <- data.frame(
		hhid = as.character(r$NUM),
		country = "Vietnam",
		adm1 = c("Phu Tho", "Phu Yen", "Tay Ninh")[r$PROVINCE],
		adm2 = r$DISTRICT,
		adm3 = r$COMMUNE,
		location = r$VILLAGE,
		interview_date = as.character(interview),
		planting_date = sprintf("%d-%02d", as.integer(p %/% 12), as.integer(p %% 12 + 1)),
		harvest_date = sprintf("%d-%02d", as.integer(h %/% 12), as.integer(h %% 12 + 1)),
		crop = "cassava",
		variety = ifelse(r$Q21CASSVARIETIES2 > 0, paste(varieties[r$Q21CASSVARIETIES1], c("", varieties)[r$Q21CASSVARIETIES2 + 1], sep=";"),
			varieties[r$Q21CASSVARIETIES1]),
		cropland_used = area,
		yield = 1000 * ifelse(r$Q27TOTALHARVEST == 99, NA, r$Q27TOTALHARVEST) / area,
		yield_part = "roots",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		intercropped = r$Q23METHINTER == 1,
		intercrops = c("none", "tea", "acacia", NA, "sesame", NA)[r$Q23PLANTINTER + 1],
		crop_rotation = c("none", "rice;cassava", "sugarcane;cassava", "cucumber;cassava")[r$Q23PLANTROTATION + 1],
		stake_orientation = ifelse(r$Q23METHVERTICAL == 1, "vertical", ifelse(r$Q23METHHORIZ == 1, "horizontal", ifelse(r$Q23METHINCL == 1, "inclined", NA))),
		seed_source = c("own", "cassava factory", "trader", "neighbor", "own;other farmers")[r$Q24SOURCEPM],
		fertilizer_used = (npk + r$Q26FERTILIZERN + r$Q26FERTILIZERP + r$Q26FERTILIZERUREA2) > 0,
		fertilizer_type = paste0(ifelse(npk > 0, "NPK;", ""), ifelse(r$Q26FERTILIZERUREA2 > 0, "urea;", ""),
			ifelse((r$Q26FERTILIZERN + r$Q26FERTILIZERP) > 0, "unknown;", "")),
		fertilizer_amount = npk + r$Q26FERTILIZERN + r$Q26FERTILIZERP + r$Q26FERTILIZERUREA2,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		biocide_used = r$Q35Pesticide1 == 1,
		biocide_cost = ifelse(r$Q35PESTICIDE == 99, NA, r$Q35PESTICIDE) / area,
		currency = "VND",
		irrigated = r$Q41CASSINFO2 != 4,
		irrigation_source = c("other", "groundwater", "groundwater", "none", "surface water", "reservoir")[r$Q41CASSINFO2],
		land_tenure = c("own", "rented")[r$Q41CASSINFO1],
		farmland = r$Q41Totalarea / 10000,
		pest_species = ifelse(r$Q32CMBPHOTO == 1 & r$Q32CRM == 1, "mealybug;spider mite", ifelse(r$Q32CMBPHOTO == 1, "mealybug", ifelse(r$Q32CRM == 1, "spider mite", NA))),
		sex = c("male", "female")[r$SEX],
		age = r$AGE,
		education = c("none", "primary", "secondary", "high school", "college", "university")[r$EDU],
		hh_size = r$HHSIZE,
		on_farm = TRUE,
		is_survey = TRUE
	)
	d$fertilizer_type <- sub(";$", "", d$fertilizer_type)

	geo <- data.frame(
		adm2 = c("Thanh Son", "Dong Xuan", "Tay Ninh", "Duong Minh Chau"),
		latitude = c(21.21, 13.38, 11.31, 11.38),
		longitude = c(105.18, 109.00, 106.10, 106.22)
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 20000
	d$geo_source <- "LLM memory"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
