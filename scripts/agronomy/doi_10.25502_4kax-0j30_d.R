# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Optimal planting and harvest time for cassava in Nigeria and Tanzania

ACAI is a 5 year Bill & Melinda Gates Foundation funded project in 5 countries in Africa (Nigeria and Tanzania) providing tailored agronomic advice to small scale cassava growers in the target countries. The project delivers agronomic solutions to improve cassava root yield and quality and the necessary knowledge base and applications for accessing this knowledge to cassava scaling partners and ultimately farmers in the target countries while instituting the necessary capacity and skills for national system scientists to engage in transformative cassava agronomy.
"

issues <- "
	SPT-6 (919 Tanzania rows) lacks fertilizer treatments (blank or misplaced variety name Mkombozi or Mkuranga1); N/P/K left NA.
	Likely raw-data unit/decimal errors (grams or 10x in root FW) produce 14 rows > 150,000 kg/ha (up to 514,522.5); kept as reported.
	106 Tanzania plot_IDs appear under both SPT-3 and SPT-6 with identical root weights but conflicting treatment/plot-size labels; kept as reported.
"

notes <- "
	Exact duplicate rows in spt_ckan.csv removed with unique() (4067 -> 3576 rows).
	Harvestmonth typo '63 months after planting' (3 rows, trt_name SPT-3_V1F1-3mapIH) fixed to 3 months; planting_date estimated from harvest_date - Harvestmonth * 30.42.
	ACAI NPK rates (75:20:90, 75:20:135, 75:20:180) are elemental N:P:K kg/ha; variety spellings standardized (TME 419, TMS 581).
	SPT-7 (NG-IITA-campus) georeferenced to IITA Ibadan (geo_from_source = FALSE, on_farm = FALSE); Nigeria SPT-1,2,4,5 are on-farm researcher-managed trials.
	Missing: latitude, longitude (except SPT-7), yield_moisture (not reported in source files).
	Not processed: tuberizedRootsFWss, tuberizedSmallRootsFWss, tuberizedMarketableRootsFWss (subsample fresh weights without corresponding dry weights).
"

	uri <- "doi:10.25502/4kax-0j30/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "ACAI",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield;yield_marketable",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-07-18",
		carob_completion = 90,
		carob_effort = 5
	)

	f <- ff[basename(ff) == "spt_ckan.csv"]

	r <- read.csv(f)
	r <- unique(r) # remove exact duplicate rows in raw data

	plot_area <- ifelse(trimws(r$Net_plot_size) == "5m by 4m", 20, 25)
	prod_cols <- c("tuberizedDiseasedRootsFW", "tuberizedSmallRootsFW", "tuberizedMarketableRootsFW")
	all_na <- rowSums(!is.na(r[, prod_cols])) == 0
	prod_fw_kg <- ifelse(!is.na(r$tuberizedRootsFW),
		r$tuberizedRootsFW,
		ifelse(all_na, NA_real_, rowSums(r[, prod_cols], na.rm = TRUE)))

	# parse harvest months after planting; trt_name SPT-3_V1F1-3mapIH confirms 63 is a typo for 3
	harv <- as.numeric(trimws(gsub("months after planting|sub-plot harvest at|Harvest at", "", r$Harvestmonth)))
	harv[harv == 63] <- 3
	hdate <- as.Date(r$harvestDate, format = "%d/%m/%Y")

	# derive elemental N:P:K kg/ha from ACAI Fertilizer labels; SPT-6 has blank or misplaced variety names
	fert_raw <- trimws(r$Fertilizer)
	fert_clean <- sub(" NPK$", "", fert_raw)
	fert_clean[fert_raw == "control"] <- "0:0:0"
	fert_clean[fert_clean %in% c("", "Mkombozi or Mkuranga1")] <- "NA:NA:NA"
	npk <- read.table(text = fert_clean, sep = ":", fill = TRUE, col.names = c("N", "P", "K"))

	d <- data.frame(
		country = r$country,
		trial_id = r$trial_ID,
		plot_id = r$plot_ID,
		treatment = r$trt_name,
		planting_date = as.character(hdate - round(harv * 30.42)),
		harvest_date = as.character(hdate),
		harvest_days = round(harv * 30.42),
		plot_area = plot_area,
		crop = "cassava",
		variety = carobiner::replace_values(trimws(r$Variety), c("TME  419", "TMS581"), c("TME 419", "TMS 581")),
		N_fertilizer = as.numeric(npk$N),
		P_fertilizer = as.numeric(npk$P),
		K_fertilizer = as.numeric(npk$K),
		fertilizer_used = npk$N > 0,
		fertilizer_type = ifelse(is.na(npk$N), NA_character_, ifelse(fert_raw == "control", "none", "NPK")),
		irrigated = ifelse(trimws(r$Rainfed_Irrigation) == "", NA, tolower(trimws(r$Rainfed_Irrigation)) == "irrigation supplemented"),
		plant_density = (as.numeric(r$num_of_plant) / plot_area) * 10000,
		yield = (prod_fw_kg / plot_area) * 10000,
		yield_marketable = (as.numeric(r$tuberizedMarketableRootsFW) / plot_area) * 10000,
		yield_part = "roots",
		yield_isfresh = TRUE
	)

	# trial type and coordinates from column_dictionary (SPT-7 = NG-IITA-campus; Nigeria SPT-1,2,4,5 = on-farm)
	d$on_farm <- NA
	d$on_farm[r$country == "Nigeria" & r$trial_Code %in% c("SPT-1", "SPT-2", "SPT-4", "SPT-5")] <- TRUE
	d$on_farm[r$trial_Code == "SPT-7"] <- FALSE
	d$is_survey <- FALSE

	d$adm1 <- ifelse(r$trial_Code == "SPT-7", "Oyo", NA_character_)
	d$adm2 <- ifelse(r$trial_Code == "SPT-7", "Ibadan", NA_character_)
	d$location <- ifelse(r$trial_Code == "SPT-7", "IITA HQ, Ibadan", NA_character_)
	d$latitude <- ifelse(r$trial_Code == "SPT-7", 7.49, NA_real_)
	d$longitude <- ifelse(r$trial_Code == "SPT-7", 3.90, NA_real_)
	d$geo_from_source <- ifelse(r$trial_Code == "SPT-7", FALSE, NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

