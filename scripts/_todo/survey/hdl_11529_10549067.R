# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Gender and Household Seed Security in Nepal

The study of women's involvement and responsibilities within seed systems in Nepal is scarce, despite the widely held belief that women possess extensive knowledge regarding seed selection and preservation, especially concerning maize and wheat, which are vital staple grains in remote mountain communities. Women play various crucial roles in maize and wheat farming, yet major decisions regarding crops management, such as variety selection, are predominantly made by men. Given the rising trend of male out-migration and the resulting feminization of agriculture, it is imperative to examine women's access to seeds and address the gender biases and limitations faced by women farmers.
"

issues <- "
	The coordinates are not in the data. Coordinates are the approximate center of the municipality.
	The dates of the crops are not in the data. The survey was in 2021 and asked for the last harvest; maize is assumed to be planted in 2021 and wheat in 2020.
	The unit of the harvest is not always known: one wheat harvest has no unit and one has no number (yield is NA).
"

notes <- "
	Survey of 250 households that grow maize or wheat in Mandan Deupur and Panchpokhari Thangpal in 2021.
	Each household has a record for maize and one for wheat, if it grew the crop.
	Areas are in ropani (508.74 m2). Harvests are in kg or in local units.
	Maize: 1 muri is 60 kg, 1 pathi 3 kg, 1 doko 8 kg, 1 bhari 10 kg. These follow from the harvests in the CIMMYT survey hdl:11529/10549020 (same region).
	Wheat: 1 muri (20 pathi) is 68 kg (https://www.fao.org/4/x5673e/x5673e06.htm).
	The weight of a sack (bora) of wheat is not known; the yield of these harvests is NA.
	Yields below 10 or above 15000 kg/ha (wheat 10000), and seed rates above 300 kg/ha are NA.
	Variety, seed source and germination are only known for one crop per household. The answers of the first respondent were used.
	Names that are a type or color (e.g. 'Seto makai', white maize) are kept as the name of the variety; 'No idea' is NA.
	The long data have the number of animals of each household.
	NOT PROCESSED: answers of the second respondent, diet, gender, opinions about seed quality, seed bought and borrowed.
	MISSING: planting and harvest dates, fertilizer and other inputs, coordinates.
"

	uri <- "hdl:11529/10549067"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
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

	f <- ff[basename(ff) == "Seed Security Nepal.xlsx"]
	r <- carobiner::read.excel(f, sheet="Main Data", col_types="text", na=c("", "NA", "n/a"))

	mandan <- r$Municipal_Name == "Mandan Deupur"

	hh <- data.frame(
		hhid = r$HH_ID,
		trial_id = r$HH_ID,
		country = "Nepal",
		adm1 = "Central",
		adm2 = "Bagmati",
		adm3 = ifelse(mandan, "Kavrepalanchok", "Sindhupalchok"),
		location = r$Municipal_Name,
		longitude = ifelse(mandan, 85.605, 85.643),
		latitude = ifelse(mandan, 27.710, 27.968),
		geo_uncertainty = ifelse(mandan, 12000, 15000),
		geo_source = "LLM memory",
		geo_from_source = FALSE,
		on_farm = TRUE,
		is_survey = TRUE,
		survey_year = 2021L,
		is_head = r$Resp1_HHH_Yn == "Yes",
		age = as.numeric(r$Resp1_Age),
		sex = tolower(r$Resp1_Sex),
		education_years = as.numeric(r$Resp1_Edcn),
		civil_status = c("Unmarried"="unmarried", "Married"="married", "Widow / Widower"="widowed",
			"Seperated"="separated", "Divorce"="divorced")[r$Resp1_Marriage],
		hh_size = as.numeric(r$Tot_Mem_Num),
		hh_child_5 = as.numeric(r$HHM_Less5),
		farmland = as.numeric(r$Tot_AgriLand_Area) * 0.050874,
		land_ownedby = tolower(r$Owner_Land),
		electricity = r$HH_GridLine_Yn == "Yes",
		credit_access = r$R1_Loan_AbleYn == "Yes"
	)

	maize <- data.frame(
		hhid = r$HH_ID,
		crop = "maize",
		planting_date = "2021",
		field_size = (as.numeric(r$KhetLand_Maize) + as.numeric(r$BariLand_Maize)) * 0.050874,
		harvest = r$Tot_MaizePrdn,
		seed = as.numeric(r$Tot_MaizeSeed_Used)
	)
	unit <- gsub("[0-9. ]", "", maize$harvest)
	kg <- c(kg=1, muri=60, pathi=3, doko=8, bhari=10)[unit]
	maize$yield <- as.numeric(gsub("[a-z ]", "", maize$harvest)) * kg / maize$field_size

	wheat <- data.frame(
		hhid = r$HH_ID,
		crop = "wheat",
		planting_date = "2020",
		field_size = (as.numeric(r$KhetLand_Wheat) + as.numeric(r$BariLand_Wheat)) * 0.050874,
		harvest = r$Tot_WheatPrdn,
		seed = as.numeric(r$Tot_WheatSeed_Used)
	)
	unit <- gsub("[0-9. ]", "", wheat$harvest)
	kg <- c(kg=1, muri=68, pathi=3.4)[unit]
	wheat$yield <- as.numeric(gsub("[a-z ]", "", wheat$harvest)) * kg / wheat$field_size

	d <- rbind(maize, wheat)
	d <- d[!is.na(d$field_size) & d$field_size > 0, ]
	d$seed_rate <- d$seed / d$field_size
	d$seed_rate[d$seed_rate > 300] <- NA
	d$yield[d$yield < 10 | d$yield > ifelse(d$crop == "wheat", 10000, 15000)] <- NA
	d$harvest <- d$seed <- NULL

	## seed of one crop per household
	v <- tolower(trimws(r$R1_VarietyA_Name))
	v[v %in% c("no", "no idea", "o", "hybrid", "local", "purano baje/baju dekhi paloko", "ghar kai purano")] <- NA
	v[grepl("^cp.?808", v)] <- "CP-808"
	v[v == "cp"] <- "CP"
	v[grepl("^k.*mal ?tar", v)] <- "Khumaltar"
	v[grepl("^rampur.* pa?hi?e?lo", v)] <- "Rampur pahelo"
	v[grepl("^rampur", v)] <- "Rampur"
	v[v %in% c("lekali", "niraula", "kanchan", "desi", "sathiya")] <- carobiner::fix_name(v[v %in% c("lekali", "niraula", "kanchan", "desi", "sathiya")], "title")
	v[grepl("^ga.*[ut]", v)] <- "Gautam"
	v[grepl("^pasan", v)] <- "Pasang Lhamu"
	v[grepl("^r+ ?-?21", v)] <- "RR-21"
	v[grepl("^64", v)] <- "64"
	white <- grepl("^s[ea]to|white", v)
	v[white] <- ifelse(r$R1_Crop_Select[white] == "MAIZE", "Seto makai", "Seto gahu")
	v[v %in% c("rato", "rato makai")] <- "Rato makai"
	v[v == "pahelo"] <- "Pahelo makai"

	src <- cbind(
		ifelse(r$R1_Source_Market == "Yes", "local market", NA),
		ifelse(r$R1_Source_City == "Yes", "distant market", NA),
		ifelse(r$R1_Source_FarmGrp == "Yes", "farmers group", NA),
		ifelse(r$R1_Source_Coop == "Yes", "cooperative", NA),
		ifelse(r$R1_Source_Exchange == "Yes", "exchange with neighbors", NA),
		ifelse(r$R1_Source_BuyNeighbr == "Yes", "bought from neighbors", NA),
		ifelse(r$R1_Source_Relative == "Yes", "relatives", NA),
		ifelse(r$R1_Source_SeedAid == "Yes", "seed aid", NA),
		ifelse(r$R1_Source_OwnSaved == "Yes", "own", NA),
		ifelse(r$R1_Source_NonFormal == "Yes", "informal supplier", NA),
		ifelse(r$R1_Source_Oth == "Yes", "other", NA)
	)

	seed <- data.frame(
		hhid = r$HH_ID,
		crop = tolower(r$R1_Crop_Select),
		variety = v,
		seed_source = apply(src, 1, function(i) paste(stats::na.omit(i), collapse=";")),
		germination_rate = as.numeric(r$R1_Germn_Rate)
	)

	d <- merge(d, seed, by=c("hhid", "crop"), all.x=TRUE)
	d <- merge(hh, d, by="hhid")
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE

	animals <- data.frame(
		hhid = r$HH_ID,
		animal = rep(c("cattle", "buffalo", "goat", "pig", "poultry", "rabbit"), each=nrow(r)),
		heads = c(as.numeric(r$Cow_Num) + as.numeric(r$Ox_Num), as.numeric(r$Buffalo_Num), as.numeric(r$Goat_Num),
			as.numeric(r$Pig_Num), as.numeric(r$Poultry_Num), as.numeric(r$Rabbit_Num))
	)
	animals <- animals[!is.na(animals$heads) & animals$heads > 0 & animals$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=animals, issues=issues, notes=notes)
}
