# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# advisory_tool: digital tool that was used to get fertilizer advice ("RiceAdvice Lite" or "none")
# advisory_tool_seasons: number of seasons that the tool was used
# fertilizer_advice: source(s) of advice on fertilizer
# fertilizer_decision: who decides about fertilizer
# information_source: source(s) of information about rice production
# training: did the farmer receive training on rice production?
# owns_phone, owns_smartphone, mobile_data_access, uses_agri_apps: access to digital tools
# production_constraint: constraints to rice production, according to the farmer

carob_script <- function(path) {

"
Gender-disaggregated constraints to the adoption and yield impact of RiceAdvice Lite in Nigeria

This dataset aims to assess farmers' access to digital tool, and adoption constraints/opportunities for RiceAdvice Lite — a digital advisory tool for rice production. The survey enables evaluation of farmer decision-making, gender dynamics, digital inclusion, and performance outcomes with and without the tool.
"

issues <- "
	Most farmers (540 of 628) say that they use NPK 20-20-20, and 99 say that they use NPK 15-15-15. But the amount of NPK in the source is for NPK 15-15-15 only, and N, P2O5 and K2O were computed from it (P2O5 = K2O = 0.15 * NPK). If NPK 20-20-20 was used, the P and K rates should be 33% higher. Kept as reported.
	The source does not say to which yield the current seed and fertilizer rates belong. It was assumed that they are for the yield with RiceAdvice Lite if the farmer used it.
	Four farmers do not use fertilizer according to one question, but have fertilizer rates. The rates are NA for these farmers.
	The year of the yields is not given. 366 farmers grow rice in both seasons, and the season of their yields is not known.
"

notes <- "
	There are two records for each farmer who used RiceAdvice Lite (556): the yield with and without it. For the 72 farmers who never used it there is one record. For these farmers the source also has a yield with RiceAdvice Lite, which was not included.
	hhid and trial_id are the farmer (barcode_household). Many of these codes are also in doi_10.7910_DVN_NDL2T3, but for other farmers (age and state differ), so hhid cannot be used to merge these datasets.
	Set to NA, yield of zero without RiceAdvice Lite: farmers ATHHNG00067, ATHHNG00195, ATHHNG00319, ATHHNG00428 and ATHHNG00627.
	Set to NA, yield that is far too low (150 to 450 kg/ha without, and 3200 to 6750 kg/ha with RiceAdvice Lite): ATHHNG00222 (160), ATHHNG00223 (240), ATHHNG00480 (225), ATHHNG00481 (450) and ATHHNG00545 (150).
	Set to NA, yield of 12000 kg/ha or more: ATHHNG00115 (15000), ATHHNG00112 (16800), ATHHNG00118 (12000), ATHHNG00119 (12000), ATHHNG00137 (12000), ATHHNG00138 (12000), ATHHNG00139 (15000) and ATHHNG00214 (12000) with, and ATHHNG00615 (15000) and ATHHNG00621 (14250) without RiceAdvice Lite. The first eight are fields of 0.4 or 0.5 ha in Nasarawa. The yield may have been divided by the area twice.
	An elevation of 0 (89 records) was set to NA.
	age, sex and education are those of the household head.
	interview_date is the day that the form was submitted.
	The field coordinates are often the same for several villages, so some may be the place of the interview.
	NOT PROCESSED
	socio_constraints_8 and socio_constraints_9: the dictionary has the same description for both (irrigation and drainage).
	Opinions about RiceAdvice Lite: benefits, rating, constraints, barriers, critical factors, solutions and needs (many are open text).
	Who decides about land, field operations, new practices and extension; gender information gap.
"

	uri <- "doi:10.7910/DVN/VRLH8P"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "AfricaRice",
		publication = NA,
		project = NA,
		carob_date = "2026-03-04",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 60,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "data.xls"]
	r <- carobiner::read.excel(f, sheet="Data")

	# one column with "yes" or "no" (or 1 or 0) for each option
	combine <- function(x, options) {
		out <- apply(x, 1, \(i) paste(options[which(i %in% c("yes", "1", "TRUE"))], collapse=";"))
		out[out == ""] <- "none"
		out
	}
	info <- c(radio="radio", extension="extension agent", NGOs="NGO", newspapers="newspaper", farmer_group="farmer group", friends="friends", research="research institute")
	advice <- c(riceadvice="RiceAdvice", extension="extension agent", dealer="input dealer", other="other")
	fert <- c(urea="urea", NPK_15_15_15="NPK", NPK_20_20_20="NPK", DAP="DAP")
	constraints <- c("1"="land", "2"="labour", "3"="finance", "4"="land preparation equipment", "5"="planting equipment", "6"="seed quality", "7"="weeding", "10"="pesticides", "11"="harvesting equipment", "12"="extension", "13"="market access", "14"="price variability", "15"="other")

	d <- data.frame(
		hhid = r$barcode_household,
		trial_id = r$barcode_household,
		interview_date = substr(r$`_submission_time`, 1, 10),
		country = "Nigeria",
		adm1 = carobiner::fix_name(trimws(r$state), "title"),
		location = carobiner::fix_name(trimws(r$village), "title"),
		longitude = r$longitude,
		latitude = r$latitude,
		elevation = ifelse(r$altitude == 0, NA, r$altitude),
		geo_from_source = TRUE,
		geo_source = "GPS",
		age = as.numeric(r$age_HH_head),
		sex = r$gender_HH_head,
		is_head = TRUE,
		education = r$HH_education,
		land_tenure = r$land_tenure,
		field_size = r$rice_land_size,
		landscape_position = ifelse(r$production_env == "rainfed_upland", "upland", "lowland"),
		irrigated = r$production_env == "irrigated_lowland",
		season = c("both"="wet;dry", "wet season"="wet", "dry season"="dry")[r$rice_season],
		training = r$rice_training == "yes",
		information_source = combine(r[, paste0("rice_info_sources_", names(info))], info),
		fertilizer_advice = combine(r[, paste0("fert_advisory_source_", names(advice))], advice),
		fertilizer_decision = r$fert_decision,
		owns_phone = r$digital_tools_own_phone == "yes",
		owns_smartphone = r$digital_tools_use_smartphone == "yes",
		mobile_data_access = r$digital_tools_access_mobile_data == "yes",
		uses_agri_apps = r$digital_tools_use_agri_apps == "yes",
		production_constraint = combine(r[, paste0("socio_constraints_", names(constraints))], constraints),
		crop = "rice",
		planting_method = r$planting_method,
		planting_date = as.character(NA),
		seed_rate = r$seed_current_kgha,
		fertilizer_used = r$agronomic_practices_apply_fertilizer == "yes",
		fertilizer_type = combine(r[, paste0("fertilizer_type_", names(fert))], fert),
		N_splits = as.integer(r$fert_splits),
		fertilizer_amount = r$`current_fert_amount_npk_15-15-15` + r$current_fert_amount_urea,
		N_fertilizer = r$`current_N_applied kgha`,
		P_fertilizer = r$current_P2O5_applied_kgha / 2.29,
		K_fertilizer = r$current_K2O_applied_kgha / 1.2051,
		yield_part = "grain",
		yield_moisture = as.numeric(NA),
		yield_isfresh = TRUE,
		on_farm = TRUE,
		is_survey = TRUE
	)
	d$fertilizer_type <- gsub("NPK;NPK", "NPK", d$fertilizer_type)
	d$location[d$location == "Hadejjia"] <- "Hadejia"
	d$location[d$location %in% c("Dankwallik", "Danwalli", "Dankalli")] <- "Dankwalli"
	d$production_constraint[is.na(r$socio_constraints_1)] <- NA

	# "does not use fertilizer", but there are amounts
	management <- c("seed_rate", "fertilizer_used", "fertilizer_type", "N_splits", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")
	d[!d$fertilizer_used, c("N_splits", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA

	used <- r$digital_tools_used_ral == "yes"
	# with RiceAdvice Lite
	d1 <- d[used, ]
	d1$advisory_tool <- "RiceAdvice Lite"
	d1$advisory_tool_seasons <- as.integer(r$number_season_use[used])
	d1$yield <- as.numeric(r$ral_yield_kgha[used])
	# without it. The current management is assumed to be with the tool, if that was used
	d2 <- d
	d2[used, management] <- NA
	d2$advisory_tool <- "none"
	d2$yield <- as.numeric(r$No_ral_yield_kgha)

	d <- carobiner::bindr(d1, d2)

	# clear errors, see notes
	d$yield[d$yield < 500 | d$yield >= 12000] <- NA

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
