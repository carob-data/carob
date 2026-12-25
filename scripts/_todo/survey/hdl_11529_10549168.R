# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Gender Intentional Wheat Seed Delivery Pathways

This was a survey data collected from Ethiopia to assess the preference of men and women farmers for wheat traits and the sources of seeds in wheat production systems.
"

issues <- "
	The months of sowing and harvest are 10 to 12 and 2 to 5. These are months of the Ethiopian calendar, although the label says 'of 2020'; they were converted.
	88 households have coordinates that are missing or more than 0.3 degrees from the other households in the district. These have the center of the other households.
	The label of the harvest is 'if not harvested, expected yield'. The interviews were after the harvest of the 2020 meher season.
	The labels give the amounts of fertilizer in quintals (100 kg), but the values are in kg.
	Some names of fertilizers are not of a fertilizer ('24D'); N and P are NA if a product is not known.
"

notes <- "
	Survey of 1088 wheat growing households in Oromia, Amhara and the southern region (SNNP) in June to August 2021.
	The data are for the largest wheat plot of each household in the meher season of 2020.
	The area is in local units; each household has the number of units per ha.
	Yields above 10 t/ha, seed rates above 600 kg/ha, and N above 600 or P above 300 kg/ha are NA.
	NPS has 19% N, 16.6% P and 7% S.
	Planting and harvest dates are the middle of the reported week.
	Different spellings of the names of varieties and products were combined.
	NOT PROCESSED: labor and wages per operation, amounts of manure, lime and pesticides, prices of inputs, decision making by men and women.
	NOT PROCESSED: other plots (without yields), diet, assets, social networks, and the file with annual rainfall.
"

	uri <- "hdl:11529/10549168"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "AGG",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "AGG_HH_Wheat_Survey_2021_Ethiopia.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="1", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="1.3", col_types="text")
	r3 <- carobiner::read.excel(f, sheet="2.1b", col_types="text")
	r <- carobiner::read.excel(f, sheet="2.2.a", col_types="text")

	zone <- trimws(gsub(" +", " ", r1$Zone))
	district <- trimws(r1$District)
	adm2 <- c("ARSI"="Arsi", "WEST ARSI"="Mirab Arsi", "EAST SHOA"="Misraq Shewa", "NORTH SHOA"="North Shewa",
		"SOUTH WEST SHOA"="Debub Mirab Shewa", "WEST SHOA"="Mirab Shewa", "FINFINE ZURIA"="North Shewa", "JIMMA"="Jimma",
		"EAST GOJAM"="Misraq Gojjam", "AWI"="Agew Awi", "SOUTH WOLLO"="Debub Wollo", "GURAGE"="Gurage", "HADIYA"="Hadiya",
		"KAMBATA TEMBARO"="Kembata Tembaro", "SIDAMA"="Sidama", "SPECIAL"="Yem")[zone]
	adm2[district == "HALABA S/DISTRICT"] <- "Alaba"

	adm3 <- carobiner::fix_name(district, "title")
	names3 <- c("ANKASHA GUAGUSA"="Ankasha", "HULETEJ ENESE"="Hulet Ej Enese", "BASONA WERANA"="Basona Worena",
		"MENZ GERA MEDER"="Menz Gera Midir", "MENZ MAMA MIDER"="Menz Mama Midir", "ARSI-ROBE"="Robe",
		"LIMUNA BILBILO"="Limu Bilbilo", "MUNESA"="Munessa", "ADAMI TULU JIDO KOMB"="Adami Tulu Jido Kombolcha",
		"ADEA"="Ada'a", "LOMME"="Lome", "WONCHI"="Wenchi", "SHASHEMENE"="Shashemene Zuria", "HEBAN ARSI"="Arsi Negele",
		"ADEA BERGA"="Adda Berga", "KEDIDA GAMELA"="Kediada Gambela", "HULA"="Hulla", "HALABA S/DISTRICT"="Alaba",
		"YEM SPECIAL DISTRICT"="Yem")
	i <- district %in% names(names3)
	adm3[i] <- names3[district[i]]

	## coordinates that are not in the district; Kuyu has more wrong than good ones
	latitude <- as.numeric(r1$GPS_Lat)
	longitude <- as.numeric(r1$GPS_Long)
	longitude[r1$HH_Id == "383"] <- 37.872341 # was 27.872341
	latitude[latitude > 15] <- NA
	lat_mid <- stats::ave(latitude, district, FUN=function(i) stats::median(i, na.rm=TRUE))
	lon_mid <- stats::ave(longitude, district, FUN=function(i) stats::median(i, na.rm=TRUE))
	lat_mid[district == "KUYU"] <- 9.815
	lon_mid[district == "KUYU"] <- 38.412
	bad <- is.na(latitude) | is.na(longitude) | abs(latitude - lat_mid) > 0.3 | abs(longitude - lon_mid) > 0.3
	latitude[bad] <- lat_mid[bad]
	longitude[bad] <- lon_mid[bad]

	edu <- r1$HHH_Edcn
	edu[edu == "None/Illiterate"] <- "0"
	edu[edu == "Adult education or 1 year of education"] <- "1"
	edu[edu == "DEGREE"] <- "16"

	idate <- as.Date(r1$Interview_Date, "%d%m%Y")
	idate[idate < as.Date("2021-06-01")] <- NA

	hh <- data.frame(
		hhid = r1$HH_Id,
		trial_id = r1$HH_Id,
		country = "Ethiopia",
		adm1 = c("OROMIIA"="Oromia", "AMHARA"="Amhara", "SNNP"="Southern Nations, Nationalities")[r1$Region],
		adm2 = unname(adm2),
		adm3 = adm3,
		location = carobiner::fix_name(r1$Village, "title"),
		latitude = latitude,
		longitude = longitude,
		geo_from_source = !bad,
		geo_uncertainty = ifelse(bad, 20000, NA),
		geo_source = ifelse(bad, "median of the district", NA),
		on_farm = TRUE,
		is_survey = TRUE,
		interview_date = as.character(idate),
		hh_size = as.numeric(r1$Num_HH_Memb) + as.numeric(r1$Num_HH_Boys) + as.numeric(r1$Num_HH_Girl),
		sex = tolower(r1$HHH_Sex),
		age = as.numeric(r1$HHH_Age),
		education_years = as.numeric(edu)
	)

	units <- as.numeric(r2$LU_Convrsn_Rate)
	land <- data.frame(
		hhid = r2$HH_Id,
		units = units,
		farmland_owned = as.numeric(r2$Total_Cult_Area) / units,
		cropland_used = as.numeric(r2$Total_CultArea_Meher) / units
	)

	soil <- data.frame(
		hhid = r3$HH_Id,
		plot_id = r3$Plot_Id,
		soil_texture = c("clay", "loam", "sand")[as.integer(r3$Plot_Soil_Type)],
		land_tenure = c("owned", "shared in", "leased in", "other")[as.integer(r3$Plot_Tenure_Stat)],
		irrigated = r3$Plot_Irrgn_Yn != "0",
		irrigation_source = c("river", "pond", "groundwater", "canal", "dam", "unknown")[as.integer(r3$Plot_Irrgn_Src)]
	)
	soil$irrigation_source[!soil$irrigated] <- "none"

	## Ethiopian months; first day of months 9 to 12 of 2012 and of months 2 to 7 of 2013
	sow <- as.Date(c("9"="2020-05-09", "10"="2020-06-08", "11"="2020-07-08", "12"="2020-08-07"))
	harv <- as.Date(c("2"="2020-10-11", "3"="2020-11-10", "4"="2020-12-10", "5"="2021-01-09", "6"="2021-02-08", "7"="2021-03-10"))

	previous <- c("0"="none", "1"="rice", "2"="wheat", "3"="maize", "4"="sorghum", "5"="pulse", "6"="millet", "7"="mustard",
		"8"="soybean", "9"="groundnut", "12"="vegetable", "14"="forage crop", "15"="potato", "19"="teff")[r$Plot_MainCrop_PrevSeason]
	other <- toupper(trimws(r$Plot_MainCrop_PS_Othr))
	previous[other %in% c("TEFF", "TEF")] <- "teff"
	previous[other %in% c("BARLEY", "BARELY", "BERLEY")] <- "barley"
	previous[other %in% c("BEAN", "BEANS")] <- "pulse"
	previous[other %in% "HARICOT BEAN"] <- "common bean"
	previous[other %in% c("CHICK PEA", "CHICKPEA")] <- "chickpea"
	previous[other %in% "LENTIL"] <- "lentil"
	previous[other %in% "GRASS PEA"] <- "grass pea"
	previous[other %in% "PEA"] <- "pea"

	v <- toupper(trimws(r$Plot_Wheat_Var))
	type <- ifelse(grepl("LOCAL", v), "local", ifelse(grepl("IMPROV", v), "improved", NA))
	v <- gsub("^IMPROVED ?\\(|\\(.*|\\)$", "", v)
	v <- trimws(v)
	v[grepl("KNOW|IMPROV|LOCAL|^[0-9-]+$|^UREA$|^REKSIDO$|^DK$|^NA$|^$", v)] <- NA
	v[grepl("^K[AE]A?K?[AE]?B[AE]|^D[AH]*[AEKQ]+[AE]*B[AE]$", v)] <- "KAKABA"
	v[grepl("^OG[EO]?L[EIO]?[CT]H?[IO]*E?$", v)] <- "OGOLCHO"
	v[grepl("^D[AE]+N?D[AE]+|^DAN?D[AEY]|^DENDYA|^DENIDEA|^DENDA", v)] <- "DANDA'A"
	v[grepl("^D[AE]?[AM]*N?M?A?[NM]?[FP]H?[EIO]+$|^DANANFE|^DENIFE|^DEMPHA", v)] <- "DANPHE"
	v[grepl("^H[EI]?DA?[ES]?S+[EI]+", v)] <- "HIDASE"
	v[grepl("^HUI?[LK]?U[KQ]", v)] <- "HULUKA"
	v[grepl("^DIG[AE]L[OU]$", v)] <- "DIGELU"
	v[grepl("^[KQ][IU]BE?SS?A$|KUBSA", v)] <- "KUBSA"
	v[grepl("^D[AE]S[AH]?[HNEI]", v)] <- "DASHEN"
	v[grepl("^KING", v)] <- "KINGBIRD"
	v[v == "WANI"] <- "WANE"
	v[grepl("^SHOR", v)] <- "SHORIMA"
	v[grepl("^LEMM?U$", v)] <- "LEMU"
	v[grepl("^SHEM?A?M", v) | v == "SHAMAME"] <- "SHEMAME"
	v[grepl("^KOM[AO]CH", v)] <- "KOMOCHORI"
	v[grepl("^F[AES]+[BF][AE]N", v)] <- "FABENI"
	v[grepl("^MAN[IG]+U?DO$", v)] <- "MANGUDO"
	v[v == "GELOBAL"] <- "GLOBAL"
	v[v == "MIRTE"] <- "MIRT ZER"
	v[v == "LEGAM" | v == "LEGEMO"] <- "LEGAMO"
	v <- carobiner::fix_name(v, "title")
	v[grepl("^Ogolcho and", v, ignore.case=TRUE)] <- "Ogolcho;Digelu"
	v[v == ""] <- NA

	fert <- toupper(trimws(cbind(r$Input3_Name_1, r$Input3_Name_2, r$Input3_Name_3)))
	fert[fert %in% c("UREA", "URIA", "URA", "URAY", "URYA", "URIYA")] <- "urea"
	fert[fert %in% c("DUP", "ADP")] <- "DAP"
	fert[fert == "NPS ZINK"] <- "NPS"
	fert[!is.na(fert) & !(fert %in% c("urea", "DAP", "NPS"))] <- "unknown"
	kg <- cbind(as.numeric(r$Input3_Qnt_1), as.numeric(r$Input3_Qnt_2), as.numeric(r$Input3_Qnt_3))
	N <- c(urea=0.46, DAP=0.18, NPS=0.19)[fert] * kg
	P <- c(urea=0, DAP=0.201, NPS=0.166)[fert] * kg
	S <- c(urea=0, DAP=0, NPS=0.07)[fert] * kg
	N[is.na(fert)] <- P[is.na(fert)] <- S[is.na(fert)] <- 0
	type3 <- apply(fert, 1, function(i) paste(sort(unique(stats::na.omit(i))), collapse=";"))

	herb <- toupper(gsub("[ .,;-]", "", paste(r$Input4_Name_1, r$Input4_Name_2, r$Input5_Name_1, r$Input5_Name_2, sep="/")))
	herbicide <- cbind(
		ifelse(grepl("2?4D|T[OW]+W?FOU?R?D|2FORD|TFORD", herb), "2,4-D", NA),
		ifelse(grepl("PALA|PALL|PLASI|PILAS", herb), "pyroxsulam", NA)
	)
	herbicide <- apply(herbicide, 1, function(i) paste(stats::na.omit(i), collapse=";"))

	d <- data.frame(
		hhid = r$HH_Id,
		plot_id = r$Plot_Id,
		area = as.numeric(r$Plot_Area),
		harvest = as.numeric(r$Plot_GrainYield_Qnt),
		crop = "wheat",
		variety = v,
		variety_type = type,
		previous_crop = unname(previous),
		planting_date = as.character(sow[r$Sowing_Month_2020] + as.integer(r$Sowing_Week_2020) * 7 - 4),
		harvest_date = as.character(harv[r$Harvest_Month] + as.integer(r$Harvest_Week) * 7 - 4),
		seed_source = c("own", "neighbors or relatives", "local market", "agro-dealer or cooperative", "community seed group",
			"government", "NGO", "contract grower", "other")[as.integer(r$Main_Seed_Src)],
		seed_rate = as.numeric(r$Plot_Seed_Use),
		fertilizer_used = r$Input3_ChemFert_1 == "1" | r$Input3_ChemFert_2 == "1",
		fertilizer_type = ifelse(type3 == "", "none", type3),
		N_fertilizer = rowSums(N),
		P_fertilizer = rowSums(P),
		K_fertilizer = ifelse(is.na(rowSums(N)), NA, 0),
		S_fertilizer = rowSums(S),
		OM_used = r$Input1_Manure_PlantRes == "1" | r$Input2_AnimalWaste == "1",
		lime_used = r$Input6_Lime == "1",
		herbicide_used = r$Input4_Herbicide_1 == "1" | r$Input4_Herbicide_2 == "1" | herbicide != "",
		herbicide_product = herbicide,
		biocide_used = r$Input5_OthrPesticide_1 == "1",
		crop_price = as.numeric(r$Avg_Selling_Price),
		currency = "ETB"
	)
	d$herbicide_product[d$herbicide_product == ""] <- ifelse(d$herbicide_used, "unknown", "none")[d$herbicide_product == ""]
	d$crop_price[d$crop_price <= 0 | d$crop_price > 60] <- NA

	d <- merge(d, land, by="hhid")
	d <- merge(d, soil, by=c("hhid", "plot_id"), all.x=TRUE)
	d <- merge(hh, d, by="hhid")

	d$field_size <- d$area / d$units
	d$yield <- d$harvest / d$field_size
	d$yield[d$yield > 10000] <- NA
	d$seed_rate <- d$seed_rate / d$field_size
	d$seed_rate[d$seed_rate > 600] <- NA
	d$N_fertilizer <- d$N_fertilizer / d$field_size
	d$N_fertilizer[d$N_fertilizer > 600] <- NA
	d$P_fertilizer <- d$P_fertilizer / d$field_size
	d$P_fertilizer[d$P_fertilizer > 300] <- NA
	d$S_fertilizer <- d$S_fertilizer / d$field_size
	d$area <- d$units <- d$harvest <- NULL
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
