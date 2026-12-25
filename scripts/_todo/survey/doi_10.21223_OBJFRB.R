# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# storage_loss (numeric, %): share of the harvest lost after the harvest

carob_script <- function(path) {

"
Dataset for: COVID-19 and agricultural value chains: Impacts and adaptation of value chain actors in Bangladesh, 2021

Potatoes play an important role in rural livelihoods in Bangladesh. The study is a quantitative assessment to better understand the effects of the COVID-19 pandemic on potato production, post-harvest and marketing, using data from 5 potato value chain actors. 700 potato farmers, 120 potato traders, 52 cold storage owners, 7 seed producers, and 2 potato processors were interviewed between July and November 2021. The information collected was divided into eight sections: A) Introduction, socioeconomic information of respondent, and business basic information (13 questions), (B) Reason for stopping business operations (15 questions), (C) Crop mix and scale of operations (Farmers) / Operations (Other Value Chain actors) (15 questions), (D) Labour use (13 questions for farmers, 8 questions for the rest of the actors), (E) Purchase of inputs and credit for farmers (20 questions) / Procurement for the rest of the actors (24 questions), (F) Sales and marketing (14 questions for farmers and Cold storage owners / 9 questions for the rest of the value chain actors), (G) Overall welfare (15 questions), (H) Adaptation strategies (2 questions).
"

	issues <- "
	The planted area is from the question on costs ('the land for the cost mentioned').
	Yields and costs are for all potato fields of the farmer, not for a single plot.
"

	notes <- "
	Two records for each farmer: potato in the seasons 2018/2019 and 2020/2021. 1 decimal is 40.46863 m2.
	Yields below 2,000 or above 65,000 kg/ha are NA (13 records), also if the area is probably the wrong number.
	Costs above 1,500,000 or below 10,000 BDT/ha are NA. Prices of 9999 are NA.
	Sales of more than the harvest are NA. Names of upazilas were standardized.
	Harvests were not checked in the field; the farmers recalled those of 2019 two years later.
	NOT PROCESSED: cold storage, processor, seed producer and trader tables; they have no crop data.
	NOT PROCESSED: effects of COVID-19, reasons for changes, buyers and contracts, food security, price and sales in 2020.
	MISSING: varieties, planting and harvest dates, amounts of seed and fertilizer.
"

	uri <- "doi:10.21223/OBJFRB"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; BAUM",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "01_Farmer_Database_Bangladesh_Potato_COVID_ValueChain_2021.xlsx"]
	r <- carobiner::read.excel(f)
	## the names are the questions; keep the number of each question
	names(r) <- make.unique(sub("^([A-H][0-9]+[a-z]?)[. ].*", "\\1", names(r)))

	upazila <- c("birrgonj"="Birganj", "birgonj"="Birganj", "chougacha"="Chaugachha", "dinajpur sador"="Dinajpur Sadar", "dumuria"="Dumuria",
		"dunuria"="Dumuria", "gangachara"="Gangachara", "gongachara"="Gangachara", "jashore sadar"="Jashore Sadar", "kahalu"="Kahaloo",
		"khahalu"="Kahaloo", "khahalo"="Kahaloo", "kaharol"="Kaharole", "kaligonj"="Kaliganj", "kali gonj"="Kaliganj", "koyra"="Koyra",
		"mitapukur"="Mithapukur", "mithapukur"="Mithapukur", "munshiganj sador"="Munshiganj Sadar", "monshigonj"="Munshiganj Sadar",
		"munshagonj"="Munshiganj Sadar", "munshi gonj"="Munshiganj Sadar", "munshiginj"="Munshiganj Sadar", "munshigo j"="Munshiganj Sadar",
		"munshigong"="Munshiganj Sadar", "munshigonj"="Munshiganj Sadar", "paikgacha"="Paikgachha", "pirgacha"="Pirgachha",
		"pirgache"="Pirgachha", "satkhaira"="Satkhira Sadar", "satkhira"="Satkhira Sadar", "shamnagar"="Shyamnagar", "shibganj"="Shibganj",
		"shibgonj"="Shibganj", "tala"="Tala", "tongi bari"="Tongibari", "tong bari"="Tongibari", "tongibari"="Tongibari",
		"tonginari"="Tongibari", "tonhi bari"="Tongibari", "tonhibari"="Tongibari")

	geo <- data.frame(
		adm2 = c("Bogura", "Dinajpur", "Jessore", "Khulna", "Munshiganj", "Nilphamari", "Rangpur", "Satkhira"),
		latitude = c(24.847, 25.622, 23.166, 22.846, 23.542, 25.931, 25.744, 22.719),
		longitude = c(89.377, 88.633, 89.208, 89.540, 90.530, 88.856, 89.275, 89.071)
	)

	## 1 decimal is 1/100 acre; two farms are in m2
	decimal <- 0.004046863

	hh <- data.frame(
		hhid = as.character(r[["Data ID"]]),
		country = "Bangladesh",
		adm2 = r$A6,
		adm3 = upazila[tolower(r$A7)],
		location = carobiner::fix_name(r$A8, "title"),
		interview_date = as.character(as.Date(r[["Entry date (DD-MM-YYYY)"]])),
		sex = tolower(r$A10),
		age = r$A9,
		education = c("No education"="none", "Some primary"="some primary", "Completed primary"="primary", "Some secondary"="some secondary",
			"Completed secondary"="secondary", "Higher education"="higher")[r$A11],
		cooperative_member = r$E6 == "Yes",
		farmland = r$C4 * ifelse(r$C4.1 %in% "Square Meters (m2)", 0.0001, decimal)
	)
	hh <- merge(hh, geo, by="adm2", all.x=TRUE)
	hh$geo_from_source <- FALSE
	hh$geo_uncertainty <- 30000
	hh$geo_source <- "LLM memory"

	d19 <- data.frame(
		hhid = as.character(r[["Data ID"]]),
		planting_date = "2018",
		harvest = r$C5.1,
		cropland_used = r$C9x * decimal,
		variable_cost = r$C9,
		crop_price = r$C11,
		sold = r$F1 * ifelse(r$F1.1 %in% "Tons", 1000, 1),
		storage_loss = r$C14,
		hired_labour = r$D1 == "Yes",
		credit_access = r$E1 == "Yes",
		seed_source = ifelse(r$E8 == "Yes", "purchased quality seed", "other"),
		fertilizer_used = r$E13 == "Yes"
	)
	d21 <- data.frame(
		hhid = as.character(r[["Data ID"]]),
		planting_date = "2020",
		harvest = r$C6,
		cropland_used = r$C10x * decimal,
		variable_cost = r$C10,
		crop_price = r$C13,
		sold = r$F2,
		storage_loss = r$C15,
		credit_access = r$E3 == "Yes",
		seed_source = ifelse(r$E9 == "Yes", "purchased quality seed", "other"),
		fertilizer_used = r$E14 == "Yes"
	)
	d <- carobiner::bindr(d19, d21)
	d <- d[!is.na(d$harvest), ]

	d$crop <- "potato"
	d$season <- "rabi"
	d$yield <- d$harvest / d$cropland_used
	d$yield[d$yield < 2000 | d$yield > 65000] <- NA
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$variable_cost <- d$variable_cost / d$cropland_used
	d$variable_cost[d$variable_cost < 10000 | d$variable_cost > 1500000] <- NA
	d$percentage_sold <- 100 * d$sold / d$harvest
	d$percentage_sold[d$percentage_sold > 100] <- NA
	d$crop_price[d$crop_price %in% c(0, 9999)] <- NA
	d$storage_loss[d$storage_loss == 100] <- NA
	d$currency <- "BDT"
	d$harvest <- d$sold <- NULL
	## this area can't be right (more than the farm, and hardly any harvest)
	d$cropland_used[d$cropland_used > 50] <- NA

	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
