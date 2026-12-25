# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# landslide [logical]: was the crop damaged by a landslide?

carob_script <- function(path) {

"
Maize, Migration and Gender Dynamics in Nepal

The gender dimension of the maize-based farming system is extremely important. The phenomenon of male out-migration has greatly impacted the dynamics of agricultural labor, leading to more complex gender roles and relationships within households. It is worth noting that almost 90% of migrants are men, which means that women, the elderly, and children are left to handle agricultural and household responsibilities. The feminization of agriculture has been a subject of research for quite some time, but there is a significant lack of research studies focusing on the critical issues surrounding maize cultivation in the current scholarship of agricultural R4D in South Asia. This research aims to fill this knowledge gap by examining the gendered relationship between maize producers and labor out-migration in Nepal's three agro-ecological regions, namely the mountain, hill, and terai areas.
"

issues <- "
	7 households have a maize area of less than 50 m2 in at least one year. The yields and fertilizer rates of these areas are NA.
	The same Form_ID was used for more than one household (78 numbers); these have a suffix (e.g. '.1').
	7 interview dates are not in September to December 2020 and were set to NA.
	The coordinates in the data are empty. Coordinates are the approximate center of the rural municipality.
	The unit in which the farmer reported the harvest is in the data, but the harvests have been converted to 100 kg (codebook).
	Some product names are not of a herbicide or insecticide ('Ammonium Sulphate') or can not be identified ('Kingstar'); not used.
"

notes <- "
	Survey of maize growing households in 3 rural municipalities (Gandaki, Panchpokhari Thangpal, Ichchhyakamana) from September to December 2020.
	Records are for the maize harvests of 2020 (BS 2077), and what the farmer remembered for 2019, 2018 and 2015 (the year of the Gorkha earthquake).
	Yield is the harvest (in 100 kg) divided by the maize area. Zero harvests, and yields below 10 or above 15000 kg/ha are NA.
	Variety, inputs, dates and damage are only known for 2020.
	'Local', 'Hybrid' and 'Composite' are types of maize, not names; these are not in variety.
	Planting and harvest months are Nepali months (e.g. Falgun, mid February to mid March); the second month is used.
	The long data have the number of animals of each household.
	NOT PROCESSED: migration, remittances, gender roles, labor hours per day, Covid-19, food consumption and housing.
	MISSING: names of most varieties, coordinates, seed rate.
"

	uri <- "hdl:11529/10549020"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "CRP_Maize_NEPAL_HH_DATA_Excel.xlsx"]
	r <- carobiner::read.excel(f, sheet="CRPmaize_Data_Nepal", na=c("", "NA", "-"), guess_max=2000)

	hhid <- make.unique(r$Form_ID)
	idate <- as.character(r$Interview_Date)
	idate[idate < "2020-09-01" | idate > "2020-12-31"] <- NA

	hh <- data.frame(
		hhid = hhid,
		country = "Nepal",
		adm1 = c("West", "Central", "Central")[r$Palika],
		adm2 = c("Gandaki", "Bagmati", "Narayani")[r$Palika],
		adm3 = c("Gorkha", "Sindhupalchok", "Chitawan")[r$Palika],
		location = c("Gandaki", "Panchpokhari Thangpal", "Ichchhyakamana")[r$Palika],
		longitude = c(84.725, 85.643, 84.648)[r$Palika],
		latitude = c(27.848, 27.968, 27.835)[r$Palika],
		geo_uncertainty = c(10000, 15000, 12000)[r$Palika],
		geo_source = "LLM memory",
		geo_from_source = FALSE,
		on_farm = TRUE,
		is_survey = TRUE,
		interview_date = idate,
		survey_year = 2020L,
		is_head = r$HH_Head_Yn == 1,
		age = r$Resp_Age,
		sex = c("male", "female")[r$Resp_Sex],
		civil_status = c("unmarried", "married", "widowed", "separated", "divorced")[r$Resp_Marital],
		education_years = r$Resp_Education,
		hh_size = r$Tot_FamMem_Num,
		hh_child_5 = r$Less5_Mem_Num,
		farmland = r$Cultivable_Khetland + r$Cultivable_Bariland,
		land_ownedby = c("men", "women", "both")[r$LandOwn_Who],
		cooperative_member = c(TRUE, FALSE)[r$Hold_Group_Members]
	)

	maize <- data.frame(
		hhid = hhid,
		planting_date = rep(c("2020", "2019", "2018", "2015"), each=nrow(r)),
		field_size = c(r$PlanArea_Maize2077, r$PlanArea_Maize2076, r$PlanArea_Maize2075, r$PlanArea_Maize2072),
		harvest = 100 * c(r$MaizeProd_ThisYr, r$MaizeProd_2076, r$MaizeProd_2075, r$MaizeProd_2072)
	)
	maize$yield <- ifelse(maize$field_size < 0.005, NA, maize$harvest / maize$field_size)
	maize$yield[maize$yield < 10 | maize$yield > 15000] <- NA

	## information for 2020
	month <- c("Magh (January/ February)"="02", "Falgun (February/ March)"="03", "Chaitra (March/ April)"="04",
		"Baishak (April/ May)"="05", "Ashar (June/ July)"="07", "Shrawan (July/ August)"="08",
		"Bhadra (August/ September)"="09", "Ashoj (September/ October)"="10")
	sow <- month[r$Recent_Maize_SowMonth]
	sow[sow > "05"] <- NA
	harv <- month[r$Recent_Maize_HarvMonth]
	harv[harv < "07"] <- NA

	v <- cbind(r$NameVar_Maize1, r$NameVar_Maize2, r$NameVar_Maize3)
	v <- gsub("^Local \\(|^Hybrid \\(|\\)$", "", gsub(" (Line)", " line", v, fixed=TRUE))
	v[v %in% c("Local", "Hybrid", "Composite", "Improved varieties", "No maize cultivation", "No maize cultivation / No idea")] <- NA
	v <- gsub("Pahelo", "pahelo", gsub("Rampure", "Rampur", v))
	v <- apply(v, 1, function(i) paste(unique(stats::na.omit(i)), collapse=";"))

	type <- cbind(ifelse(r$MaizeType_ThisYr_Loc == 1, "local", NA), ifelse(r$MaizeType_ThisYr_Imp == 1, "improved", NA),
		ifelse(r$MaizeType_ThisYr_Hyb == 1, "hybrid", NA))
	type <- apply(type, 1, function(i) paste(stats::na.omit(i), collapse=";"))

	fert <- cbind(ifelse(r$Fert_MaizeUse_Urea == 1, "urea", NA), ifelse(r$Fert_MaizeUse_DAP == 1, "DAP", NA),
		ifelse(r$Fert_MaizeUse_Pot == 1, "KCl", NA))
	fert <- apply(fert, 1, function(i) paste(stats::na.omit(i), collapse=";"))

	om <- cbind(ifelse(r$Fert_MaizeUse_FYM == 1, "farmyard manure", NA), ifelse(r$Fert_MaizeUse_Comp == 1, "vermicompost", NA))
	om <- apply(om, 1, function(i) paste(stats::na.omit(i), collapse=";"))

	urea <- ifelse(r$Fert_MaizeUse_Urea == 1, r$AmtUsed_Urea, 0)
	dap <- ifelse(r$Fert_MaizeUse_DAP == 1, r$AmtUsed_DAP, 0)
	kcl <- ifelse(r$Fert_MaizeUse_Pot == 1, r$AmtUsed_Pot, 0)
	ha <- ifelse(r$PlanArea_Maize2077 < 0.005, NA, r$PlanArea_Maize2077)

	inputs <- data.frame(
		hhid = hhid,
		planting_date = "2020",
		sow = sow,
		harvest_date = ifelse(is.na(harv), NA, paste0("2020-", harv)),
		variety = ifelse(v == "", NA, v),
		variety_type = ifelse(type == "", NA, type),
		irrigated = r$IrrgnSource_Maize != "1",
		irrigation_source = c("1"="none", "1 3"="canal", "1 4"="groundwater", "1 7"="unknown")[r$IrrgnSource_Maize],
		fertilizer_used = fert != "",
		fertilizer_type = ifelse(fert == "", "none", fert),
		N_fertilizer = (urea * 0.46 + dap * 0.18) / ha,
		P_fertilizer = dap * 0.201 / ha,
		K_fertilizer = kcl * 0.498 / ha,
		OM_used = om != "",
		OM_type = ifelse(om == "", "none", om),
		herbicide_used = r$Weedi_MaizeUse == 1,
		herbicide_product = c("2,4-D"="2,4-D", "Round up"="glyphosate", "D-quat"="diquat dibromide",
			"Gramex"="paraquat dichloride")[r$Weedi_MaizeUse_Name],
		biocide_used = r$Pesti_MaizeUse == 1,
		flood = r$OthDamage_ByMonsoon_Flood == 1,
		drought = r$OthDamage_ByMonsoon_Drought == 1,
		landslide = r$OthDamage_ByMonsoon_LSlide == 1
	)
	inputs$herbicide_product[!inputs$herbicide_used] <- "none"
	inputs$N_fertilizer[inputs$N_fertilizer > 600] <- NA

	d <- merge(maize, inputs, by=c("hhid", "planting_date"), all.x=TRUE)
	i <- !is.na(d$sow)
	d$planting_date[i] <- paste0("2020-", d$sow[i])
	d <- d[!is.na(d$field_size) & d$field_size > 0, ]
	d$sow <- d$harvest <- NULL
	d <- merge(hh, d, by="hhid")
	d$trial_id <- d$hhid
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE

	animals <- data.frame(
		hhid = hhid,
		animal = rep(c("cattle", "buffalo", "goat", "pig", "poultry", "sheep", "rabbit"), each=nrow(r)),
		heads = c(r$Cow_Num + r$Ox_Num, r$Buffalo_Num, r$Goat_Num, r$Pig_Num, r$Poultry_Num, r$Sheep_Num, r$Rabbit_Num)
	)
	animals <- animals[!is.na(animals$heads) & animals$heads > 0 & animals$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=animals, issues=issues, notes=notes)
}
