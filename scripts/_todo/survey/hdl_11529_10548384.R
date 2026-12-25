# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None.

carob_script <- function(path) {

"
10.1-Socioeconomic survey data-SRFSI Project-ACIAR-CIMMYT

Under SRFSI project objective 1, various socio-economic surveys to understand farmers' socio-cultural settings, gender roles, issues and constraints, constraints to surface and groundwater availability, market structure and dynamics, constraints to machinery availability, existence and role of local and regional government and non-government organization partners in technology generation and dissemination, etc. were conducted using focus group discussions (FGDs); literature review, and formal and informal interviews and questionnaire, which helped identifying, designing and implementing various kinds of interventions in fields were also part of Objective 1. From the initial inception meeting, gender mainstreaming remained a key aspect of project. A multi-pronged approach was used to achieve gender mainstreaming objective across all activities
"

issues <- "
	The year of the survey is not in the data. The questionnaire has the date February 2015 and the Bihar data September 2015.
	The survey asked for the most recent harvests; the monsoon and winter crops are assumed to be planted in 2014 and the summer crop in 2015.
	The column with maize yield per hectare for Bihar has 2 units (kg/ha and 100 kg/ha); all yields are computed from the harvest and area.
	Harvests of betel leaf in Bangladesh are probably numbers of leaves; not included.
	Harvests of 'pulses' in Nepal and India have no species name.
	The code for Aman, BRRI or Boro rice in Bangladesh is not a variety name and was not used.
"

notes <- "
	Crops on each plot, for 1600 households in Bangladesh (Rangpur, Dinajpur, Rajshahi, Nawabganj), India (Bihar, West Bengal) and Nepal (Terai).
	Yield is the harvest divided by the area planted with the crop. For Nepal the yield per ha is in the data, not the harvest.
	A crop is included if it has a harvest; a harvest of 0 is NA.
	Yields that are not possible are NA (above 14 t/ha for rice, 15 for maize, 10 for wheat, 5 for pulses, oilseeds, tobacco and jute, 60 for others).
	Yields below 10 kg/ha are also NA.
	Bangladesh areas are in decimals (0.00404686 ha).
	The 'pulses' and 'vegetables' in Bangladesh have the name of the crop, such as mustard, lentil and potato.
	Records with more than one crop, or with an unclear name (e.g. 'pan?'), were removed.
	Households in Bihar can have several plots with the same size, crop and harvest. These agree with the number of plots in the household table.
	Coordinates are the center of the district.
	NOT PROCESSED: migration, income, machinery, landlords, and the household totals per crop.
	NOT PROCESSED: the report on decision making and risk perceptions (another survey, without data).
	MISSING: fertilizer and other inputs, names of maize and wheat varieties, coordinates.
"

	uri <- "hdl:11529/10548384"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT;IWMI;CURTIN",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "1-SRFSI-HH survey-Bangladesh-IWMI.xlsm"]
	f2 <- ff[basename(ff) == "2-SRFSI-HH survey-Bihar -IWMI.xlsx"]
	f3 <- ff[basename(ff) == "3-SRFSI HH survey-Westbengal-IWMI.xls"]
	f4 <- ff[basename(ff) == "4-SRFSI-HH survey-Nepal-IWMI.xls"]

	na <- c("", "-", "NA", "n/a", "N/A", "Flood", "1-1.5")
	r1 <- carobiner::read.excel(f1, sheet="Plots", col_types="text", na=na)
	r2 <- carobiner::read.excel(f2, sheet="plot", col_types="text", na=na)
	r3 <- carobiner::read.excel(f3, sheet="plot", col_types="text", na=na)
	r4 <- carobiner::read.excel(f4, sheet="plot", col_types="text", na=na)
	h1 <- carobiner::read.excel(f1, sheet="HHs ", skip=1, col_types="text", na=na)
	h2 <- carobiner::read.excel(f2, sheet="hh", col_types="text", na=na)
	h3 <- carobiner::read.excel(f3, sheet="hh", col_types="text", na=na)
	h4 <- carobiner::read.excel(f4, sheet="hh", col_types="text", na=na)

	## Bangladesh. The names of the columns start with the crop
	names(r1) <- trimws(gsub("[ \r\n]+", " ", names(r1)))
	names(r1) <- gsub("Vegetables/ ?fuit", "Vegetables", names(r1))
	decimal <- 0.00404686
	d1 <- lapply(c("Monsoon Rice", "Wheat", "Maize", "Pulses", "Vegetables", "Tobacco", "Jute", "Winter Paddy", "Summer paddy"), function(p) {
		x <- r1[, startsWith(names(r1), p)]
		column <- function(s) {
			i <- grep(s, names(x))
			## remove text such as "(plot 3)", and the second number of a range
			if (length(i) == 0) NA else if (grepl("ariety", s)) x[[i[1]]] else gsub("[ /-].*", "", x[[i[1]]])
		}
		data.frame(
			country = "Bangladesh",
			adm2 = r1$District,
			location = r1$Village,
			hhid = paste0("BD-", r1$Respondent),
			plot_id = gsub("[^0-9]", "", r1[["plot no"]]),
			land_tenure = ifelse(!is.na(r1[["Tenure for rented land (1=sharecropped)"]]), "sharecropped",
				ifelse(!is.na(r1[["Tenure for rented land (2=fixed crop amount/tekka)"]]), "fixed rent",
				ifelse(!is.na(r1[["Ownership (1=owned and cultivated)"]]), "owned", NA))),
			crop = p,
			name = tolower(column("[Vv]ariety")),
			season = ifelse(!is.na(column("Season \\(1")), "kharif", ifelse(!is.na(column("Season \\(2")), "rabi",
				ifelse(!is.na(column("Season \\(3")), "summer", NA))),
			field_size = as.numeric(column("area cultivated")) * decimal,
			harvest = as.numeric(column("yield of")),
			irrigation_source = ifelse(!is.na(column("1=tubewell")), "groundwater", ifelse(!is.na(column("2=pond")), "pond",
				ifelse(!is.na(column("3=canal")), "canal", ifelse(!is.na(column("4=none")), "none", NA)))),
			irrigation_number = as.numeric(column("no of water applications"))
		)
	})
	d1 <- do.call(rbind, d1)
	d1$season[d1$crop == "Monsoon Rice"] <- "kharif"
	d1$season[d1$crop == "Winter Paddy"] <- "boro"
	d1$season[d1$crop == "Summer paddy"] <- "summer"

	## variety of rice and wheat
	i <- grepl("Rice|Paddy|paddy|Wheat", d1$crop)
	variety <- c("sorna"="Swarna", "sarna"="Swarna", "goti sorna"="Guti Swarna", "guti"="Guti Swarna", "votan"="Votan", "aci"="ACI",
		"jira"="Jira", "zira"="Jira", "minicut paddy"="Miniket", "khato"="Khato", "hira"="Hira", "pariza"="Pariza",
		"prodip"="Prodip", "kamchan"="Kanchan", "hazar-8"="Hazar-8", "local"="local", "local aromatic"="local aromatic")
	d1$variety <- ifelse(i, variety[d1$name], NA)

	## crops with a name
	i <- d1$crop %in% c("Pulses", "Vegetables")
	crops <- c("mustard"="mustard", "mustard oil"="mustard", "mustard?"="mustard", "lentil"="lentil", "chickpea"="chickpea",
		"ground nut"="groundnut", "nuts"="groundnut", "nut"="groundnut", "blackgram"="black gram", "cowpea"="cowpea", "mung"="mung bean",
		"millets"="millet", "pulse"="pulse", "sesame"="sesame", "turmeric"="tumeric", "cucumber"="cucumber", "pariza"="rice",
		"potato"="potato", "chilli"="chili pepper", "mango"="mango", "onion"="onion", "brinjal"="eggplant", "garlic"="garlic",
		"papaya"="papaya", "tomato"="tomato", "bitter gourd"="bitter gourd", "bittergourd"="bitter gourd", "karela (bitter melon?)"="bitter gourd",
		"corn"="maize", "palwal"="pointed gourd", "pointed gourd"="pointed gourd")
	d1$crop[i] <- crops[d1$name[i]]
	d1$name <- NULL

	## Bihar and West Bengal, with the area and harvest (kg) of each crop
	india <- function(r, state, id, plot, area, harvest, crop, season, source, number, variety) {
		data.frame(
			country = "India",
			adm1 = state,
			adm2 = r$Nameofdistricts,
			location = r$Nodes,
			hhid = paste0(id, r$respondentno),
			plot_id = plot,
			land_tenure = r$tenure_of_plot,
			crop = crop,
			variety = variety,
			season = season,
			field_size = as.numeric(r[[area]]),
			harvest = as.numeric(r[[harvest]]),
			irrigation_source = r[[source]],
			irrigation_number = as.numeric(r[[number]])
		)
	}
	d2 <- rbind(
		india(r2, "Bihar", "BR-", NA, "areacultivatedmonsoonricehectare", "totalyieldmonsoonrice", "rice", "kharif",
			"irrigationforrice", "noofwaterapplications_RiceCultiv", gsub("^3-|\\(.*|^[03]$|[^ -~].*", "", r2$varietyofrice)),
		india(r2, "Bihar", "BR-", NA, "areacultivatedwheathectares", "totalyieldofwheat", "wheat", "rabi",
			"irrigationforwheat", "noofwaterapplications_Wheatculti", gsub("^[0-9]$", "", r2$varietyofwheat)),
		india(r2, "Bihar", "BR-", NA, "areacultivatedmaizehectare", "totalyieldofmaize", "maize", NA,
			"irrigationforMaize", "noofwaterapplications_Maizeculti", NA),
		india(r2, "Bihar", "BR-", NA, "areacultivatedpulseshectares", "totalyieldofpulses", "pulse", NA,
			"irrigationforpulses", "noofwaterapplications_Pulses", NA),
		india(r2, "Bihar", "BR-", NA, "areacultivatedsummerpaddyhectare", "totalyieldofsummerpaddy", "rice", "summer",
			"irrigation_SummerPaddy", "noofwaterapplications_SummerPadd", NA),
		india(r3, "West Bengal", "WB-", r3$plotno, "Totalareacultivatedmonsoonricehe", "totalyieldofricekg", "rice", "kharif",
			"irrigationfoMonsoonrrice", "noofwaterapplicationsfoMonsoonrr", tolower(r3$varietyofrice1kanchimansulirada1)),
		india(r3, "West Bengal", "WB-", r3$plotno, "totalareacultivatedhweatinhectar", "totalyieldofwheat", "wheat", "rabi",
			"irrigationforwheat", "noofwaterapplications_forwheat", NA),
		india(r3, "West Bengal", "WB-", r3$plotno, "TotalareacultivatedMaize", "totalyieldofmaize", "maize", NA,
			"irrigationforMaize", "noofwaterapplications_forMaize", NA),
		india(r3, "West Bengal", "WB-", r3$plotno, "totalareacultiavtedpulses", "totalyieldofpulses", "pulse", NA,
			"irrigationforpulses", "noofwaterapplications_forpulses", NA),
		india(r3, "West Bengal", "WB-", r3$plotno, "totalareacultivatedSummerPaddy", "totalyieldofsummerpaddy", "rice", "summer",
			"irrigationforSummerPaddy", "noofwaterapplications_forSummerP", tolower(r3$varietyofsummmerpaddy))
	)
	## two households in Bihar have the maize area in kattha
	i <- (d2$crop == "maize") & (d2$field_size > 5)
	i[is.na(i)] <- FALSE
	d2$field_size[i] <- d2$field_size[i] * 0.018
	d2$variety <- gsub("^(sub-1|s-i|sub-i|swarna sub-i|swarna masuri s-i|s\\.sub-i|swarna sub-1)$", "Swarna Sub1", d2$variety)
	d2$variety <- gsub("^br-11swarna$", "BR11", gsub("^br-11$", "BR11", gsub("^bri-28$", "BRRI dhan28", d2$variety)))
	d2$variety <- gsub("^swarna(-m| masuri)?$", "Swarna", d2$variety)
	d2$variety[d2$variety %in% c("", "1", "amon", "boro")] <- NA
	d2$variety <- trimws(d2$variety)

	## Nepal, with the yield in kg/ha
	nepal <- function(yield, area, crop, season, source, number) {
		data.frame(
			country = "Nepal",
			adm3 = carobiner::fix_name(gsub("dhanusha", "dhanusa", r4$Districts), "title"),
			location = r4$Nodes,
			hhid = paste0("NP-", r4$form_no),
			land_tenure = r4$tenure_of_plot,
			crop = crop,
			season = season,
			field_size = as.numeric(r4[[area]]),
			yield = as.numeric(r4[[yield]]),
			irrigation_source = r4[[source]],
			irrigation_number = as.numeric(number)
		)
	}
	d4 <- rbind(
		nepal("yieldofricekgperha", "areacultivatedmonsoonriceinha", "rice", "kharif", "irrigationforrice", r4$no_water_applications),
		nepal("Yieldofwheatkgperha", "areaofwheatcultivatedha", "wheat", "rabi", "irrigation_for_wheat", NA),
		nepal("yield_pulses_ha", "area_winter_pulses", "pulse", "rabi", "irrig_for_pulses", NA)
	)
	d4$adm1 <- c(Dhanusa="Central", Sunsari="East")[d4$adm3]
	d4$adm2 <- c(Dhanusa="Janakpur", Sunsari="Koshi")[d4$adm3]
	d4$harvest <- d4$yield

	d <- carobiner::bindr(d1, d2, d4)
	d <- d[!is.na(d$harvest) & !is.na(d$crop) & !is.na(d$location) & !is.na(d$field_size) & (d$field_size > 0), ]
	i <- is.na(d$yield)
	d$yield[i] <- d$harvest[i] / d$field_size[i]
	d$harvest <- NULL

	## no plot numbers in Bihar and Nepal; add numbers to separate plots with the same size, crop and harvest
	i <- is.na(d$plot_id)
	d$plot_id[i] <- ave(which(i), paste(d$hhid, d$crop, d$season)[i], FUN=seq_along)

	i <- match(d$crop, c("Monsoon Rice", "Winter Paddy", "Summer paddy", "Wheat", "Maize", "Tobacco", "Jute"))
	d$crop <- ifelse(is.na(i), d$crop, c("rice", "rice", "rice", "wheat", "maize", "tobacco", "jute")[i])

	high <- c("rice"=14000, "wheat"=10000, "maize"=15000, "tobacco"=5000, "jute"=5000, "pulse"=5000, "mustard"=5000, "lentil"=5000,
		"chickpea"=5000, "groundnut"=5000, "black gram"=5000, "cowpea"=5000, "mung bean"=5000, "millet"=5000, "sesame"=5000)
	high <- ifelse(d$crop %in% names(high), high[d$crop], 60000)
	d$yield[(d$yield < 10) | (d$yield > high)] <- NA

	d$yield_part <- "seed"
	d$yield_part[d$crop %in% c("rice", "wheat", "maize", "millet")] <- "grain"
	d$yield_part[d$crop == "tobacco"] <- "leaves"
	d$yield_part[d$crop == "jute"] <- "stems"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "tumeric"] <- "rhizome"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop %in% c("cucumber", "chili pepper", "mango", "eggplant", "papaya", "tomato", "bitter gourd", "pointed gourd")] <- "fruit"
	d$yield_isfresh <- TRUE

	d$planting_date <- ifelse(d$season %in% "summer", "2015", "2014")

	s <- tolower(d$irrigation_source)
	d$irrigation_source <- c("groundwater"="groundwater", "tubewell"="groundwater", "tube"="groundwater", "12"="groundwater;pond",
		"13"="groundwater;canal", "23"="pond;canal", "canal"="canal", "pond"="pond", "none"="none", "no irrigation"="none")[s]
	d$irrigated <- ifelse(is.na(s) | (s == "0"), NA, s != "none" & s != "no irrigation")
	d$irrigation_number[d$irrigated %in% FALSE] <- 0
	d$irrigation_number <- as.integer(round(ifelse(d$irrigated, d$irrigation_number, NA)))
	d$land_tenure[d$land_tenure %in% "0"] <- NA

	## household
	hh <- rbind(
		data.frame(hhid=paste0("BD-", h1$Resp_No), sex=h1$Gender, hh_size=NA, farmland_owned=as.numeric(h1[["total area of land owned"]]) * decimal),
		data.frame(hhid=paste0("BR-", h2$respondentno), sex=h2$GenderoftheHouseholdHead, hh_size=h2$Totalnofamilymembers, farmland_owned=h2$TotalareoflandownedHectares),
		data.frame(hhid=paste0("WB-", h3$respondentno), sex=h3$GenderoftheHouseholdHead, hh_size=h3$Totalnofamilymembers, farmland_owned=h3$LandownedHecatres),
		data.frame(hhid=paste0("NP-", h4$form_no), sex=h4$GenderoftheHouseholdHead, hh_size=h4$Totalnofamilymembers, farmland_owned=h4$totalareaoflandownedHectares)
	)
	i <- match(d$hhid, hh$hhid)
	d$sex <- tolower(hh$sex[i])
	d$hh_size <- as.numeric(hh$hh_size[i])
	d$farmland_owned <- as.numeric(hh$farmland_owned[i])

	districts <- c("Chapai Nawabgonj"="Nawabganj", "Purnea"="Purnia", "Cooch Behar"="Koch Bihar", "Malda"="Maldah")
	d$adm2 <- ifelse(d$adm2 %in% names(districts), districts[d$adm2], d$adm2)
	d$adm1[d$adm2 %in% c("Nawabganj", "Rajshahi")] <- "Rajshahi"
	d$adm1[d$adm2 %in% c("Dinajpur", "Rangpur")] <- "Rangpur"
	d$location <- carobiner::fix_name(d$location, "title")

	geo <- data.frame(
		district = c("Nawabganj", "Dinajpur", "Rajshahi", "Rangpur", "Madhubani", "Purnia", "Koch Bihar", "Maldah", "Dhanusa", "Sunsari"),
		latitude = c(24.596, 25.622, 24.374, 25.744, 26.353, 25.777, 26.324, 25.011, 26.727, 26.627),
		longitude = c(88.277, 88.633, 88.604, 89.275, 86.071, 87.475, 89.446, 88.141, 85.925, 87.176)
	)
	i <- match(ifelse(is.na(d$adm3), d$adm2, d$adm3), geo$district)
	d$latitude <- geo$latitude[i]
	d$longitude <- geo$longitude[i]
	d$geo_uncertainty <- 35000
	d$geo_source <- "center of the district"
	d$geo_from_source <- FALSE

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
