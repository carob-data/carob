# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# social_category: caste or other social group of the household (as in the other surveys)
# off_farm_income: income of the household from outside the farm; currency/year (as in hdl_11529_10548919)

carob_script <- function(path) {

"
Maize Producers (Households Participated) in MCM Activities in Nepal

The dataset used in this study was collected as part of the evaluation of the Maize Commercialization Model (MCM) in Nepal, implemented under the Nepal Seed and Fertilizer (NSAF) project led by CIMMYT and funded by USAID. The dataset comprises survey responses from 493 smallholder households across five districts—Banke, Bardiya, Kailali (MCM intervention areas), and Dang, Kanchanpur (non-MCM comparison areas). The survey utilized a multistage random sampling approach, ensuring adequate representation of both male- and female-headed households (MHH and FHH). Key variables include demographic characteristics, agricultural practices, access to resources, maize productivity, and market participation. The dataset enables gender-disaggregated analysis of the impact of bundled agricultural interventions on commercialization outcomes. Data collection was conducted through structured household interviews, ensuring consistency and reliability. The dataset is anonymized to protect respondent confidentiality and is available in CSV and STATA formats for further analysis.

design: unitOfAnalysis: Household; targetSampleSize: list(targetSampleActualSize = list(typeName = targetSampleActualSize, multiple = FALSE, typeClass = primitive, value = 493)); collectionMode: Face to face interviews; researchInstrument: Survey questionnaire
"

issues <- "
	The description has 493 households, but the file has 735 (554 grew maize in the spring of 2022).
	The amounts of seed, fertilizer and manure, and the production, are totals for the area of the main maize variety. They were used as if they were per ha
	(seed_rate, N_fertilizer, P_fertilizer, K_fertilizer, OM_amount); they are now divided by that area.
	Three seed rates above 500 kg/ha (4430, 1969 and 591 kg/ha; 1500 or 200 kg of seed for 10 or 3 kattha) were set to NA.
	Four yields are below 50 kg/ha (4 to 7 kg from 4 or 5 kattha, and 100 kg from 60 kattha). They were kept; the unit could be wrong (quintal), or the crop failed.
	One household has 133333 pigs; this was set to NA. Values that were kept: 3500 ducks and 3000 chickens.
	One household applied urea 32 times; N_splits was set to NA.
	The question on the variety type is for 'the main variety in 2020 (2078)' in the codebook, but the variable is used for the production of 2022 in the file (maize_var_2022, tot_production_maize_2022).
	The codebook has 'adult' males and females in the household, but their sum is the total number of members.
	The elevation from the GPS (-6 to 286 m) was removed.
"

notes <- "
	Survey of December 2022 on the Maize Commercialization Model (MCM). One record per household; 181 households did not grow maize in the spring of 2022 and have no crop data.
	The crop data are for the main variety of spring maize of 2022 (2079). A kattha is 0.03386 ha (the file uses 1/30 ha for its computed variables).
	harvest_date is the western month in which the Nepali month of harvest ends (Jestha 2079 is 15 May to 14 June 2022).
	The fertilizer amounts are zero for maize growers who did not use that fertilizer. previous_crop are the winter crops grown before the spring maize.
	irrigated is from the question on the practices used for maize in 2022 (not asked to all).
	sex, age and education_years are of the head of the household. hh_income is the income from crops, livestock and from outside the farm (tot_income2022).
	Banke, Bardiya and Kailali are the districts of the project; in these, there are participants and non-participants (not processed).
	The animals are in the long format.
	NOT PROCESSED: participation in the project and its activities, the varieties of 2020 and 2021, sources of seed and information, problems, climate, 
	insurance and loans, time and method of the fertilizer applications, amounts and cost of pesticides, labour days and wages, machines (hours and cost),
	sales of 2021 and 2022 and their cost, decisions by men and women, knowledge and use of practices, and use of the income.
"

	uri <- "hdl:11529/10549225"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "NSFP",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield", 
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-07-02",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,	
		carob_effort = 16
	)

	f <- ff[basename(ff) == "MCM_Nepal_2022_NoPII.xlsx"]
	r <- carobiner::read.excel(f, sheet="Main Sheet")

	# kattha to ha 
	kattha <- 0.03386
	# area of the main maize variety (ha); missing if no maize was grown
	area <- r$MainVar_Area * kattha
	maize <- !is.na(area)

	# amounts are missing if not used
	urea <- ifelse(is.na(r$Urea_Total_Qty), 0, r$Urea_Total_Qty) / area
	dap <- ifelse(is.na(r$DAP_Total_Qty), 0, r$DAP_Total_Qty) / area
	mop <- ifelse(is.na(r$MOP_Total_Qty), 0, r$MOP_Total_Qty) / area
	fym <- ifelse(is.na(r$FertApp_FYM_Kg), 0, r$FertApp_FYM_Kg) / area

	owned <- cbind(r$LowLand_Irrg_Area, r$LowLand_NonIrrg_Area, r$Upland_Irrg_Area, r$Upland_NonIrrg_Area)
	irrig <- cbind(r$LowLand_Irrg_Area, r$Upland_Irrg_Area)

	month <- c(Magh="2022-02", Baishak="2022-05", Jestha="2022-06", Ashadh="2022-07", Shrawan="2022-08", Bhadra="2022-09", Kartik="2022-11")
	ftype <- gsub("Other ferilizers", "unknown", r$Apply_ChemFert)
	ftype <- gsub("MOP", "KCl", gsub("Urea", "urea", gsub("None", "none", ftype)))

	d <- data.frame(
		hhid = as.character(r$HH_ID...731),
		trial_id = as.character(r$HH_ID...731),
		interview_date = as.character(r$Date),
		country = "Nepal",
		adm1 = ifelse(r$District %in% c("Kailali", "Kanchanpur"), "Sudurpashchim", "Lumbini"),
		adm2 = gsub("Baridya", "Bardiya", r$District),
		adm4 = as.character(r$Ward),
		latitude = r$GPS_Lat,
		longitude = r$GPS_Long,
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE,
		# of the head of the household
		sex = tolower(r$HHH_Sex),
		age = r$age_hh_head,
		education_years = r$HHH_Educn,
		is_head = r$Resp_HHH == "Yes",
		social_category = tolower(gsub("Brahim", "Brahmin", r$Resp_Caste)),
		hh_adult_men = r$HH_Male_Num...34,
		hh_adult_women = r$HH_Female_Num,
		hh_size = r$HH_TotalMemb_Num,
		hh_elders = r$HH_65Above_Num,
		# km
		market_distance = r$HH_Dist_AgriMrkt,
		cooperative_member = r$HH_Memb_FarmCoop == "Yes",
		hh_income_source = tolower(r$HH_Income_Src),
		hh_income = r$tot_income2022,
		off_farm_income = r$Total_NonAgriInc,
		currency = "NPR",
		land_irrigated = rowSums(irrig, na.rm=TRUE) * kattha,
		cropland_owned = rowSums(owned, na.rm=TRUE) * kattha,
		cropland_rentedin = ifelse(is.na(r$AgriLand_Rent_Area), 0, r$AgriLand_Rent_Area) * kattha,
		crop = ifelse(maize, "maize", NA),
		season = ifelse(maize, "spring", NA),
		variety_type = c("Hybrid  (RH10 and others)"="hybrid", "OP (RC/A2)"="open pollinated", Local="local")[r$Maize_MainVar_2020],
		previous_crop = gsub(" ", ";", gsub("- ", "", tolower(r$Prev_Crop))),
		field_size = area,
		harvest_date = month[r$Maize_Harv_Mnth_2022],
		seed_rate = r$Maize_Seed_Amnt / area,
		seed_price = r$Maize_Seed_Cost,
		fertilizer_type = gsub(" ", ";", ftype),
		N_fertilizer = urea * 0.46 + dap * 0.18,
		P_fertilizer = dap * 0.2007,
		K_fertilizer = mop * 0.4981,
		N_splits = as.integer(r$Urea_App_Freq),
		OM_used = r$FertApp_FYM == 1,
		OM_amount = fym,
		herbicide_used = r$FertApp_Herbicide == 1,
		insecticide_used = r$PestApp_ChemInsect == 1,
		fungicide_used = r$PestApp_ChemDisease == 1,
		irrigated = r$TechApp_Irrig_2022 == 1,
		yield = r$Prod_MainVar_Kg / area,
		percentage_sold = r$Maize_SellMrkt_Perc,
		crop_price = r$MaizeSold_Price_22
	)
	d$previous_crop[!maize] <- NA
	d$OM_type <- ifelse(d$OM_used, "farmyard manure", NA)
	d$seed_rate[d$seed_rate > 500] <- NA
	d$N_splits[d$N_splits > 5] <- NA
	d$N_splits[maize & is.na(r$Urea_Total_Qty)] <- 0L
	d$yield_part <- ifelse(maize, "grain", NA)
	d$yield_isfresh <- NA

	animals <- c(cattle="Livstck_Num_Cattle", buffalo="Livstck_Num_Buffalo", sheep="Livstck_Num_Sheep", goat="Livstck_Num_Goat", 
			pig="Livstck_Num_Pig", chicken="Livstck_Num_Poultry", duck="Livstck_Num_Duck")
	x <- lapply(names(animals), function(a) data.frame(hhid=d$hhid, animal=a, heads=r[[animals[a]]]))
	x <- do.call(rbind, x)
	x$heads[x$heads > 100000] <- NA

	carobiner::write_files(path, meta, d, long=x, issues=issues, notes=notes)
}
