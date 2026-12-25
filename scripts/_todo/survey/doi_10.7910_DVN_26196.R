# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# adopted_3R3G: TRUE if the farmer reduced one or more of seed, fertilizer and pesticide as recommended ("Three Reductions, Three Gains")
# adopted_seed_reduction: TRUE if the farmer adopted the lower seed rate
# adopted_fertilizer_reduction: TRUE if the farmer adopted the lower fertilizer rate
# adopted_pesticide_reduction: TRUE if the farmer adopted the lower use of pesticides
# molluscicide_amount: amount of molluscicide used, active ingredient (kg/ha)

carob_script <- function(path) {

"
Impact Assessment of Three Reductions  - Three Gains in South Vietnam

Measure awareness and adoption of 3R3G in the Mekong Delta Region and assess differences in input use, productivity, farm costs and incomes between adopters and non-adopters.
"

issues <- "
	The project description mentions 596 farms, but the data have 507.
	The code manual gives kg/ha for yield, but the values (such as 6.2) are taken to be t/ha.
	Respondent 1199 is not in the list of villages; it is taken to be in Dao Huu Canh.
	Coordinates are approximate, for the district. Names of districts were not checked against GADM.
"

notes <- "
	Survey of 507 farms in An Giang, Can Tho and Soc Trang (Mekong Delta) in 2006 and 2007, with adopters and non-adopters of 'Three Reductions, Three Gains'.
	One record for each farm and season, for one parcel. Six farmers reported on another parcel in the second season.
	The dry season harvest is of 2006 in An Giang and Can Tho, and of 2007 in Soc Trang. The wet season is of 2006 everywhere.
	The dry season crop is often sown at the end of the year before, so that planting_date is missing for the dry season.
	The village and district are from the ranges of respondent numbers in the code manual.
	Amounts and costs were given per ha. N, P and K were already given as elements.
	Fertilizer amounts of up to 1920 kg/ha are kept, as they agree with the N, P and K rates and the costs.
	labour_cost and variable_cost are totals that include the costs of the separate activities. harvest_cost includes threshing and drying.
	Molluscicide amounts of 15 kg/ha or more (3 records) were set to NA.
	Fungicide was not used where the number of applications is missing, as the amount and cost are 0 (16 records).
	A parcel area of 0 was set to NA for 9 farmers. For 5 farmers the farming experience is NA, as they would have started before the age of 8.
	Spellings of varieties were made the same. Ham Trau is OM 576, and 504 and 404 are IR 50404. Names that could not be interpreted were kept.
	MISSING: the types of fertilizer and the pesticides that were used, and the moisture content of the grain.
	NOT PROCESSED: prices of fertilizer, costs of snail picking, income per person and sources of information.
"

	uri <- "doi:10.7910/DVN/26196"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Impact Assessment of Three R and Three G.xls"]
	r1 <- carobiner::read.excel(f, sheet="DS", skip=3)
	r2 <- carobiner::read.excel(f, sheet="WS", skip=3)
	r3 <- carobiner::read.excel(f, sheet="CY", skip=3)
	names(r2) <- gsub("-", "", names(r2))
	names(r1) <- gsub("-", "", names(r1))
	r1$season <- "dry"
	r2$season <- "wet"
	r <- carobiner::bindr(r1, r2)

	# number of applications was left empty if no fungicide was used
	r$FNGFrq[is.na(r$FNGFrq)] <- 0

	variety <- trimws(gsub("\\(.*\\)", "", r$Variety))
	fixes <- c("0"=NA, "Jasmine"="Jasmine 85", "OM1490/Jasmine"="OM 1490;Jasmine 85", "MTL 393; OM 2718"="MTL 393;OM 2718", "OM 1576; DH"="OM 1576;DH",
		"Ham Trau"="OM 576", "Ham Trau OM 576, 325"="OM 576;MTL 325", "325"="MTL 325", "393"="MTL 393", "L274"="MTL 274", "MLT274"="MTL 274",
		"1723"="AG 24", "AG 1723"="AG 24", "AG1723"="AG 24", "504"="IR 50404", "404"="IR 50404", "504 Normal"="IR 50404", "504 Standard"="IR 50404",
		"IR504"="IR 50404", "IR 404"="IR 50404", "OM504"="IR 50404", "5 Thoi"="Nam Thoi", "2395"="OM 2395", "3536"="OM 3536", "4495"="OM 4495",
		"4088"="OM 4088", "1940"="OM 1940", "3242"="OM 3242", "656"="OM 656", "96"="OM 96")
	i <- variety %in% names(fixes)
	variety[i] <- fixes[variety[i]]
	variety <- gsub("^(OMCS|CS) *", "OMCS ", variety)
	variety <- gsub("^(OM|IR|MTL|AG|VND) *([0-9])", "\\1 \\2", variety)

	farm <- data.frame(
		ResNo = r3$ResNo,
		age = r3$Age,
		farming_experience = ifelse(r3$YrsFarm > r3$Age - 8, NA, r3$YrsFarm),
		education_years = r3$Educ,
		farmland = r3$TFArea,
		hh_size = r3$HHSize
	)

	# first respondent of each series in a village
	villages <- data.frame(
		start = c(1001, 1030, 1059, 1082, 1124, 1153, 1181, 1189, 1195, 1199, 2001, 2013, 2024, 2035, 2065, 2091, 2114, 2147, 2173,
			3001, 3013, 3023, 3033, 3044, 3057, 3080, 3105, 3130, 3150, 3175),
		location = c("Vinh Binh", "Vinh Nhuan", "Vinh Hanh", "O Long Vi", "Dao Huu Canh", "Binh Phu", "Vinh Te", "Vinh Chau", "Chau Phu B", "Dao Huu Canh",
			"Trung Nhut", "Trung Thanh", "Thuan Hung", "Thoi Dong", "Truong Xuan A", "Dong Hiep", "Trung Hung", "Thanh An", "Thanh Thang",
			"Long Hung", "Thuan Hung", "My Phuoc", "Dai Hai", "Ke An", "Long Hung", "Thuan Hung", "My Phuoc", "Dai Hai", "Ke An", "Thanh Thai An"),
		adm2 = c(rep(c("Chau Thanh", "Chau Phu", "Chau Doc", "Chau Phu"), c(3, 3, 3, 1)), rep(c("Thot Not", "Co Do", "Vinh Thanh"), each=3),
			rep(c("My Tu", "Ke Sach", "My Tu", "Ke Sach", "My Xuyen"), c(3, 2, 3, 2, 1)))
	)
	geo <- data.frame(
		adm2 = c("Chau Thanh", "Chau Phu", "Chau Doc", "Thot Not", "Co Do", "Vinh Thanh", "My Tu", "Ke Sach", "My Xuyen"),
		latitude = c(10.440, 10.560, 10.700, 10.267, 10.095, 10.220, 9.633, 9.770, 9.555),
		longitude = c(105.330, 105.230, 105.110, 105.533, 105.430, 105.400, 105.800, 105.980, 105.985)
	)

	d <- data.frame(
		start = villages$start[findInterval(r$ResNo, villages$start)],
		ResNo = r$ResNo,
		trial_id = as.character(r$ResNo),
		hhid = as.character(r$ResNo),
		country = "Vietnam",
		adm1 = as.vector(c(AG="An Giang", CT="Can Tho", ST="Soc Trang")[r$Province]),
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 12000,
		on_farm = TRUE,
		is_survey = TRUE,
		field_id = as.character(r$ParcNo),
		field_size = ifelse(r$ParcArea == 0, NA, r$ParcArea),
		crop = "rice",
		season = r$season,
		planting_date = ifelse(r$season == "wet", "2006", NA),
		harvest_date = ifelse(r$season == "dry" & r$Province == "ST", "2007", "2006"),
		variety = variety,
		yield_part = "grain",
		yield = r$Yield * 1000,
		yield_isfresh = TRUE,
		adopted_3R3G = r$Adpt3R == 1,
		adopted_seed_reduction = r$AdptS == 1,
		adopted_fertilizer_reduction = r$AdptF == 1,
		adopted_pesticide_reduction = r$AdptP == 1,
		seed_source = c("certified", "own", "neighbour", "local seed farm", NA)[r$SdSrc],
		seed_rate = r$SdRate,
		seed_price = r$SdPrc / 1000,
		seed_cost = r$SdCst,
		land_prep_cost = r$LPLbrC,
		planting_cost = r$CELbrC,
		fertilizer_used = r$FRTGrWt > 0,
		fertilizer_amount = r$FRTGrWt,
		N_fertilizer = r$KgN,
		P_fertilizer = r$KgP,
		K_fertilizer = r$KgK,
		fertilizer_cost = r$FRTCst,
		fertilizer_app_cost = r$FRTLbrC,
		weeding_labour_cost = r$HWLbrC,
		herbicide_used = r$HRBFrq > 0,
		herbicide_times = as.integer(r$HRBFrq),
		herbicide_amount = r$HRBAI,
		herbicide_cost = r$HRBCst,
		herbicide_app_cost = r$HRBLbrC,
		insecticide_used = r$INSFrq > 0,
		insecticide_times = as.integer(r$INSFrq),
		insecticide_amount = r$INSAI,
		insecticide_cost = r$INSCst,
		insecticide_app_cost = r$INSLbrC,
		fungicide_used = r$FNGFrq > 0,
		fungicide_times = as.integer(r$FNGFrq),
		fungicide_amount = r$FNGAI,
		fungicide_cost = r$FNGCst,
		fungicide_app_cost = r$FNGLbrC,
		molluscicide_used = r$MOLCst > 0,
		molluscicide_amount = ifelse(r$MOLAI > 10, NA, r$MOLAI),
		molluscicide_cost = r$MOLCst,
		irrigation_cost = r$H2OCst,
		harvest_cost = r$HTDLbrC,
		labour_cost = r$TotLbrC,
		variable_cost = r$TotCst,
		crop_price = r$Price / 1000,
		crop_value = r$GrInc,
		net_benefit = r$NetInc,
		currency = "USD"
	)
	d <- merge(d, farm, by="ResNo", all.x=TRUE)
	d <- merge(d, villages, by="start", all.x=TRUE)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$ResNo <- d$start <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
