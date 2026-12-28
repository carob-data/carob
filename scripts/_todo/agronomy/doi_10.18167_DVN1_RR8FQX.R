# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# source_type: "Review" (literature) or "eRcane" (trial network in Réunion)
# ratoon_number: crop cycle (0 = plant cane, 1 = first ratoon, ...)
# start_year: year in which the crop cycle started
# rep_n: number of replicates of the reported mean
# intercrop_variety: variety of the intercrop, as named in the data
# intercrop_row_ratio: number of sugarcane rows : number of legume rows
# intercrop_years: number of years with the intercrop
# intercrop_planting_days: planting of the legume, days after planting or ratooning of sugarcane
# intercrop_end_days: end of the legume, days after planting or ratooning of sugarcane
# intercrop_duration: time that sugarcane and legume grew together, days
# rain_annual_mean: long-term mean annual rainfall, mm
# temp_annual_mean: long-term mean annual temperature, C


carob_script <- function(path) {

"
Sugarcane yield response to legume intercropped: data from experimental network and review

Intercropping with legumes has attracted much attention worldwide, regarded as a sustainable alternative to chemical N-fertilizer. Many studies have investigated the effects of introducing legumes into sugarcane systems. However, how agro-environmental conditions influence the effect of legumes on sugarcane yield is still unclear. These data were compiled to performed a meta-analysis which i) quantify the effect of legume intercropping on sugarcane yield, ii) assess how agro-environmental and management conditions influence the response of sugarcane yield to intercropping, and iii) assess the influence of legumes in interaction with weeds on sugarcane yield. We combined data from a systematic literature review and experimental data from a network of trials conducted in the tropical island of La Reunion.
"

issues <- "
	It is not clear if Applied_N_R is the N given to both the sole and the intercropped sugarcane.
	eRcane: rainfall and temperature of the crop cycle (Actual_*) differ within a trial and year; not used.
	eRcane: end and duration of the intercrop do not match for many records; removed if they differ by over 31 days.
	Souza1985: two pairs of records are the same in all variables; they may be from different treatments.
	SD is missing for 86 sole crop and 88 intercrop means.
	eRcane: the trial 'Crescence' (2014) is in Sainte-Marie here, but the same yields are for Saint-Paul in doi:10.18167/DVN1/NVW8ZV.
"

notes <- "
	Treatment means from a literature review (239 pairs) and from the eRcane network in Réunion (76 pairs).
	The sole crop is repeated in the data for each legume it is compared with; it is included once.
	duplicate_of: 9 records of P41 (2014, 2015) and Crescence (2014) are means of plots in doi:10.18167/DVN1/NVW8ZV, and the 2 records of P12 in 2018 are from doi:10.18167/DVN1/0LKVJU.
	planting_date is the year, for plant cane only; start_year has the first year of all crop cycles.
	Row_Arr was changed to time by Excel (\"01:02:00\" is 1:2, sugarcane rows : legume rows).
	Different spellings of sugarcane variety names were merged.
	\"Vigna unguiculata Rangai\" is kept as cowpea, but Rongai is a well known variety of lablab.
	The Average_Temp of eRcane is not used; it is that of single years.

	NOT PROCESSED: Actual_rainfall, Actual_Temp (eRcane only; mixed up between years).
	NOT PROCESSED: effect sizes and recovery indices (I_PDS, I_MH, Ratio_PDS, Rec) and climate classes.
"

	uri <- "doi:10.18167/DVN1/RR8FQX"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; eRcane",
		publication = "doi:10.1016/j.fcr.2023.108882",
		project = NA,
		related_to = "overlaps:doi_10.18167_DVN1_NVW8ZV;overlaps:doi_10.18167_DVN1_0LKVJU",
		design = NA,
		data_type = "compilation",
		treatment_vars = "intercrops;intercrop_variety;intercrop_planting_days;intercrop_row_ratio",
		response_vars = "yield",
		carob_LLM = "Claude Opus 5.6",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "DB_VF.csv"]
	r <- read.csv(f, fileEncoding="windows-1252")
	i <- sapply(r, is.character)
	r[i] <- lapply(r[i], trimws)

	## legumes
	crops <- data.frame(
		Crop = c("Mucuna pruriens", "Cajanus cajan", "Canavalia ensiformis", "Arachis hypogaea", "Phaseolus lunatus", "Phaseolus vulgaris", "Glycine max", "Sesbania rostrata", "Vigna radiata", "Cyamopsis tetragonoloba", "Vigna mungo", "Cicer arietinum", "Lens culinaris", "Pisum sativum", "Desmodium intortum", "Crotolaria juncea", "Crotolaria spectabilis", "Crotolaria ochroleuca", "Crotolaria mucronata", "Crotolaria brevifolia", "Vigna unguiculata", "Vigna unguiculata 40j", "Vigna unguiculata rouge", "Vigna unguiculata Black Stalion", "Vigna unguiculata Rangai"),
		intercrops = c("velvet bean", "pigeon pea", "jack bean", "groundnut", "lima bean", "common bean", "soybean", "sesbania", "mung bean", "guar", "black gram", "chickpea", "lentil", "pea", "desmodium", "sunn hemp", "crotalaria", "crotalaria", "crotalaria", "crotalaria", "cowpea", "cowpea", "cowpea", "cowpea", "cowpea"),
		intercrop_variety = c(rep(NA, 21), "40j", "rouge", "Black Stalion", "Rangai")
	)
	r <- merge(r, crops, by="Crop", all.x=TRUE)

	## locations, estimated from the names of the towns and regions
	geo <- data.frame(
		Localisation = c(
			"Burdekin region. Australia", "Sunshine Coast. Australia",
			"Campos dos Goytacazes. Brazil", "Campos. Brazil", "Piracicaba. Brazil",
			"Santa Cruz. Brazil", "Seropédica. Brazil",
			"Dingdang town. China", "Guangzhou. China", "Wuming. China", "Xixiangtang. China",
			"Assayta. Ethiopia",
			"Ariyalur disctrict. India", "Coimbatore. India", "Dapoli. India", "Jalandhar. India",
			"Karnal. India", "Ludhiana. India", "Sameerwadi. India", "Vuyyuru. Krishna District. India",
			"Tabasco.México", "Badeggi. Nigeria",
			"Faisabaland. Pakistan", "Faisalabad. Pakistan", "Islamabad. Pakistan", "Sargodha. Pakistan",
			"Crescence. Sainte-Marie. Reunion", "Fontaine. Saint-Benoît",
			"P25 Montagne. Sainte-Marie. Reunion", "P25. Sainte-Marie. Reunion",
			"P25ITK. Sainte-Marie. Reunion", "P41. Sainte-Marie. Reunion",
			"Amatikulu. South-Africa", "Boschfontein. South-Africa",
			"Eston. South-Africa", "Sezela. South-Africa"
		),
		latitude = c(
			-19.58, -26.65,
			-21.75, -21.75, -22.73,
			-22.92, -22.74,
			23.17, 23.13, 23.16, 22.84,
			11.57,
			11.14, 11.02, 17.76, 31.33,
			29.69, 30.90, 16.33, 16.37,
			17.99, 9.06,
			31.45, 31.45, 33.68, 32.08,
			-20.90, -21.03,
			-20.90, -20.90,
			-20.90, -20.90,
			-29.05, -25.73,
			-29.88, -30.40
		),
		longitude = c(
			147.41, 153.07,
			-41.32, -41.32, -47.65,
			-43.69, -43.71,
			108.00, 113.26, 108.28, 108.31,
			41.44,
			79.08, 76.96, 73.19, 75.58,
			76.99, 75.86, 75.11, 80.85,
			-92.93, 6.14,
			73.14, 73.14, 73.05, 72.67,
			55.53, 55.71,
			55.53, 55.53,
			55.53, 55.53,
			31.53, 31.65,
			30.52, 30.68
		)
	)

	r <- merge(r, geo, by="Localisation", all.x=TRUE)

	variety <- gsub("\u2013", "-", r$SC_Cultivar)
	variety <- gsub("^Co[jJ]", "CoJ", variety)
	variety[variety == "RB-72-454"] <- "RB 72-454"
	variety[variety == "Yuetang00-236"] <- "Yuetang 00-236"
	country <- gsub("-", " ", r$Country)
	country[country == "Reunion"] <- "Réunion"
	location <- gsub("\\. ?", ", ", r$Localisation)
	location <- gsub("disctrict", "district", gsub("Faisabaland", "Faisalabad", location))
	location <- gsub(", (Australia|Brazil|China|Ethiopia|India|México|Nigeria|Pakistan|Reunion|South-Africa)$", "", location)

	base <- data.frame(
		trial_id = paste(gsub("\\.xlsx$", "", r$Data_source), r$Trial, r$Year, sep="_"),
		reference = gsub("\\.xlsx$", "", r$Data_source),
		source_type = r$Type_Source,
		country = country,
		location = location,
		latitude = r$latitude,
		longitude = r$longitude,
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 15000,
		elevation = r$Altitude,
		crop = "sugarcane",
		variety = variety,
		ratoon_number = as.integer(gsub("P", "0", gsub("R", "", r$Cycle))),
		start_year = r$Year,
		planting_date = ifelse(r$Cycle == "P", as.character(r$Year), NA),
		row_spacing = r$Row_Distance * 100,
		N_fertilizer = r$Applied_N_R,
		soil_SOC = r$Initial_soil_C / 10,       # g/kg to %
		soil_texture = tolower(r$Texture),
		rain_annual_mean = r$Average_rainfall,
		temp_annual_mean = ifelse(r$Type_Source == "Review", r$Average_Temp, NA),
		on_farm = r$Study_type == "on-farm",
		is_survey = FALSE,
		irrigated = r$Irrigation == "Y",
		yield_part = "stems",
		yield_isfresh = TRUE
	)

	## sole sugarcane; the same record is repeated for each legume
	d1 <- data.frame(base,
		treatment = "sole crop",
		intercrops = "none",
		intercropped = FALSE,
		yield = r$Yield_SC_Mono * 1000,
		uncertainty = r$SD_Yield_SC_Mono * 1000,
		rep_n = r$n_Mono
	)
	d1$elevation[d1$elevation == 546] <- 545     # Rasool2011; 545 on the other record
	d1 <- unique(d1)

	## sugarcane with a legume
	d2 <- data.frame(base,
		treatment = paste("intercrop", r$Crop),
		intercrops = r$intercrops,
		intercrop_variety = r$intercrop_variety,
		intercropped = TRUE,
		intercrop_type = "row",
		intercrop_row_ratio = gsub("0(\\d)", "\\1", substr(r$Row_Arr, 1, 5)),
		intercrop_years = r$Years_IC,
		intercrop_planting_days = r$Planting_DAP,
		intercrop_end_days = r$Destruction_DAP,
		intercrop_duration = r$Cohabitation,
		yield = r$Yield_SC_IC * 1000,
		uncertainty = r$SD_Yield_SC_IC * 1000,
		rep_n = r$n_IC
	)

	i <- which(abs(d2$intercrop_end_days - d2$intercrop_planting_days - d2$intercrop_duration) > 31)
	d2$intercrop_end_days[i] <- d2$intercrop_duration[i] <- NA

	d <- carobiner::bindr(d1, d2)
	d$uncertainty_type <- ifelse(is.na(d$uncertainty), NA, "SD")
	d$record_id <- 1:nrow(d)

	# found by comparing the yields with the mean yields of the plots in the two datasets, that are the same
	nvw <- c(135333, 104478, 126622, 141933, 128408, 124125, 129162, 134713, 137621)
	i <- d$trial_id %in% c("eRcane_Crescence_45_2014", "eRcane_P41_40_2014", "eRcane_P41_40_2015") & round(d$yield) %in% nvw
	d$duplicate_of <- ifelse(i, "doi_10.18167_DVN1_NVW8ZV", ifelse(d$trial_id == "eRcane_P12_47_2018", "doi_10.18167_DVN1_0LKVJU", NA))
	# keep these records when compiling, because the experiment is not complete without them
	d$duplicate_keep <- ifelse(i, TRUE, NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
