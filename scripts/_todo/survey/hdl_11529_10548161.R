# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None.

## NEW VALUES
# land_prep_implement: "traditional plough" (checked: chisel plough, mouldboard plough)

carob_script <- function(path) {

"
Livelihood Impacts of Commercial Maize Production in the Plateau Ecology of Odisha, India.

Large tracts of land in the upland plateau ecology of Odisha are not suitable for rice production and are largely left fallow. In Mayurbhanj district of the plateau area, nearly half of the total cultivable area (43%) falls into the upland category that is not very suitable for growing rice. The tribal farming population either leave this land fallow or grow short duration rice during rainy season with very low productivity. Some farmers also grow traditional maize varieties with low yields and mostly for household consumption.
Since 2013, CSISA has been engaged in efforts to sustainably intensify maize production in Mayurbhanj district, working towards enhancing farmers' access to modern inputs (especially hybrid seed and machinery services for line-sowing), providing training on best agronomic practices, and linking them with output markets, especially poultry feed mills located in the coastal area of Odisha.
While there is evidence that the number of farmers engaged in commercial maize production is rapidly growing, there has been no systematic and representative assessment of farmers' maize growing practices and the impacts that commercial maize production has had on farmers' livelihoods.
The objectives of this study are: (1) current maize growing practices, (2) marketing practices and profitability of maize production, and (3) livelihood impacts of commercial maize production in a remote tribal area of Odisha.
"

issues <- "
	68 of the 234 plots in 2017 and 144 of 421 earlier records had both dry grain and green cobs from the same area; yield is NA.
	9 plots and 21 records of earlier years have an area in 'mana', which varies between places; per hectare values are NA.
	The grade of the NPK fertilizer (9 plots) and the type of zinc sulfate (3 plots) are not known.
	Five altitudes below 50 m are not possible in Mayurbhanj and were set to NA.
	The coordinates of one household are in Andhra Pradesh; the coordinates of the village were used.
"

notes <- "
	Maize of households in Mayurbhanj district. 2017 has the main maize plot of each household, with crop management.
	2015 and 2016 have the total maize area and harvest of the household by type of variety and planting method.
	Most of the maize was harvested as green cobs. yield is for grain, or for fresh cobs if only cobs were harvested (see yield_part).
	fwy_cobs is the weight of the green cobs, also if there was a dry grain harvest from the same area.
	The table with the maize plots has wheat in its name and in some labels because the questionnaire was made for wheat.
	Areas were in acre, decimal (1/100 acre) and guntha (1/40 acre). Harvests were in kg or quintal (100 kg).
	Labour was in hours; a day is taken as 8 hours. Costs are for the plot, divided by the area.
	The coordinates of the village were used for households without coordinates.
	NOT PROCESSED: amount of manure (in carts), shelling and drying, food consumption, income, credit, assets, opinions about machinery.
	NOT PROCESSED: other crops (only the name of the crop on each plot is in the data, without a harvest).
	MISSING: plant density, irrigation of the maize.
"

	uri <- "hdl:11529/10548161"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "CSISA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;fwy_cobs",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	r1 <- carobiner::read.dta(ff[basename(ff) == "MaizeAgronomy.dta"])
	r2 <- carobiner::read.dta(ff[basename(ff) == "WheatPlot.dta"])
	r3 <- carobiner::read.dta(ff[basename(ff) == "HH_Plots - Blurred.dta"])
	r4 <- carobiner::read.dta(ff[basename(ff) == "MaizeAdopt, shared - Blurred.dta"])
	r5 <- carobiner::read.dta(ff[basename(ff) == "LandInfo.dta"])
	r6 <- carobiner::read.dta(ff[basename(ff) == "HH_Member - Blurred.dta"])
	r7 <- carobiner::read.dta(ff[basename(ff) == "Sampling_Frame.dta"])

	## ha per unit; "Mana" and "Other" are NA
	units <- c(Acre=0.4046863, Decimal=0.004046863, Guntha=0.4046863 / 40)

	## 2015 and 2016, for each type of variety and planting method
	systems <- c("ManLocal", "ManHyb", "LSLocal", "LSHybrid")
	d1 <- lapply(systems, function(s) {
		x <- r1[, paste0(s, c("_TotalMzArea", "_LandUnit", "_GrnCobSoldQty", "_GrnCobConsQty", "_DryGrainSoldQty", "_DryGrainConsQty", "_DryGrainSoldAmt"))]
		names(x) <- c("area", "unit", "cob_sold", "cob_kept", "grain_sold", "grain_kept", "amount")
		data.frame(
			hhid = as.character(r1$Respondent_ID),
			planting_date = gsub("Kharif ", "", r1$MaizeAgronomyID),
			variety_type = ifelse(grepl("Local", s), "local", "hybrid"),
			planting_method = ifelse(grepl("^LS", s), "line sowing", "manual"),
			field_size = x$area * units[x$unit],
			grain = 100 * (x$grain_sold + x$grain_kept),
			cobs = 100 * (x$cob_sold + x$cob_kept),
			crop_amount_sold = 100 * x$grain_sold,
			crop_price = ifelse(x$grain_sold > 0, x$amount / (100 * x$grain_sold), NA)
		)[!is.na(x$area), ]
	})
	d1 <- do.call(rbind, d1)
	price <- d1[(d1$planting_date == "2017") & !is.na(d1$crop_price), ]
	d1 <- d1[d1$planting_date != "2017", ]

	## main maize plot in 2017
	r2 <- r2[!is.na(r2$WheatArea), ]
	ha <- as.vector(r2$WheatArea * units[r2$WheatPlot_LandUnit])
	month <- c(June=6, July=7, August=8, October=10, November=11, December=12)

	## costs, labour and inputs are NA if they were not used
	v <- grep("Expense$|Exp$|Hours$|Quant$|Labor$", names(r2), value=TRUE)
	x <- r2[, v]
	x[is.na(x)] <- 0

	fert <- data.frame(urea=r2$WhtUreaYN == "Yes", DAP=r2$WhtDAPYN == "Yes", NPK=r2$WhtNPKYN == "Yes", KCl=r2$WhtMOPYN == "Yes", ZnSO4=r2$WhtZincYN == "Yes")
	om <- data.frame(r2$WhtGreenYN == "Yes", r2$WhtManureYN == "Yes", r2$WhtPoultryYN == "Yes", r2$WhtCompostYN == "Yes")
	names(om) <- c("green manure", "farmyard manure", "poultry manure", "vermicompost")
	labour_hh <- x$WhtSoilPrepManHours + x$WhtSowManHours + x$WhtFertManHours + x$WhtWeedManHours + x$WhtPestManHours + x$WhtHarvManHours
	labour_hired <- x$WhtHiredSoilLabor + x$WhtHireSowHours + x$WhtFertHireHours + x$WhtWeedHireHours + x$WhtPestHireHours + x$WhtHarvHireHours
	crops <- c("Fallow"="none", "Paddy"="rice", "Pulses"="pulse", "Vegetables"="vegetable", "Maize"="maize", "Groundnuts"="groundnut", "Wheat"="wheat", "Mustard"="mustard")
	fallow <- r2$PrecedRabi16_17 == "Fallow"
	residue <- ifelse(fallow, r2$PrecedResKharif16, r2$PrecedResRabi16_17)

	d2 <- data.frame(
		hhid = as.character(r2$Respondent_ID),
		field_id = as.character(r2$WhtPlot),
		variety = gsub(" \\(.*", "", ifelse(r2$WheatVariety == "Other (specify)", trimws(r2$WheatVariety_other), r2$WheatVariety)),
		variety_type = ifelse(grepl("^Desi", r2$WheatVariety), "local", "hybrid"),
		planting_date = paste0("2017-", sprintf("%02d", month[r2$WheatMonth]), "-", sprintf("%02d", r2$WheatDay)),
		planting_method = c("Traditional manual sowing"="manual", "Manual line-sowing using rope marker"="line sowing",
			"Line-sowing using seed drill"="mechanized line sowing")[r2$WheatSowMethod],
		harvest_date = paste0("2017-", month[r2$WheatHarvMonth], "-", sprintf("%02d", r2$WheatHarvDay)),
		field_size = ha,
		grain = r2$WheatGrainQuant_drycompl * ifelse(r2$WheatHarvUnit_drycompl %in% "quintals dry grains", 100, 1),
		cobs = r2$WheatGrainQuant_cobcompl * ifelse(r2$WheatHarvUnit_cobcompl %in% "quintals green cobs", 100, 1),
		seed_rate = r2$WheatSeedAmount / ha,
		seed_price = r2$WheatSeedPrice,
		fertilizer_used = rowSums(fert) > 0,
		fertilizer_type = apply(fert, 1, function(i) paste(names(fert)[i], collapse=";")),
		N_fertilizer = ifelse(fert$NPK, NA, (x$WhtUreaQuant * 0.46 + x$WhtDAPQuant * 0.18) / ha),
		P_fertilizer = ifelse(fert$NPK, NA, x$WhtDAPQuant * 0.201 / ha),
		K_fertilizer = ifelse(fert$NPK, NA, x$WhtMOPQuant * 0.498 / ha),
		Zn_fertilizer = ifelse(fert$ZnSO4, NA, 0),
		fertilizer_amount = (x$WhtUreaQuant + x$WhtDAPQuant + x$WhtNPKQuant + x$WhtMOPQuant + x$WhtZincQuant) / ha,
		N_splits = as.integer(ifelse(is.na(r2$WhtUreaNumber), 0, r2$WhtUreaNumber)),
		lime_used = r2$WhtLimeYN == "Yes",
		OM_used = rowSums(om) > 0,
		OM_type = apply(om, 1, function(i) paste(names(om)[i], collapse=";")),
		OM_transp_cost = x$WhtOrgTranspExp / ha,
		land_prep_traction = c("2-wheel tractor"="2 wheel tractor", "4-wheel tractor"="4 wheel tractor", "Animal traction"="animal",
			"Manual labor (using hand hoe)"="manual")[r2$WheatTillPower],
		land_prep_implement = c("Cultivator"="cultivator", "Handhoe"="hoe", "Rotavator"="rotovator",
			"Traditional plough"="traditional plough")[r2$WheatTillimplementcompl],
		land_prep_cost = (x$WheatTillExpense + x$WheatTillFuelExp + x$WhtHiredSoilExpense) / ha,
		planting_cost = (x$WheatSowExpense + x$WheatSowFuelExp + x$WhtHireSowExpense) / ha,
		previous_crop = crops[ifelse(fallow, r2$PrecedKharif16, r2$PrecedRabi16_17)],
		previous_crop_residue_management = c("Incorporated them into the soil"="incorporated", "Burned them on the plot"="burned",
			"Let animals graze on them"="grazed", "Removed them from the field"="removed", "Left residue on the field"="retained")[residue],
		previous_crop_burnt = residue == "Burned them on the plot",
		weeding_done = r2$WheatWeedingNum > 0,
		weeding_times = as.integer(r2$WheatWeedingNum),
		weeding_method = ifelse(r2$WheatWeedingNum == 0, "none", c("Herbicides"="herbicide", "Manual weeding"="manual",
			"Mechanical weeding (power weeder)"="mechanical")[r2$WheatWeeding1]),
		weeding_labour = (x$WhtWeedManHours + x$WhtWeedHireHours) / 8 / ha,
		weeding_labour_cost = x$WhtWeedHireExpense / ha,
		fertilizer_labour = (x$WhtFertManHours + x$WhtFertHireHours) / 8 / ha,
		labour = (labour_hh + labour_hired) / 8 / ha,
		plot_labour_hh = labour_hh / 8,
		plot_labour_hired = labour_hired / 8,
		herbicide_used = r2$WheatWeeding1 %in% "Herbicides",
		herbicide_cost = x$WheatHerbicideExp / ha,
		fungicide_used = r2$WheatPesticideYN == "Yes",
		fungicide_cost = x$WheatPesticideExp / ha,
		insecticide_used = r2$WheatInsecticideYN == "Yes",
		insecticide_cost = x$WheatInsecticideExp / ha,
		harvest_cost = x$WhtHarvHireExpense / ha
	)
	d2$fertilizer_type[!d2$fertilizer_used] <- "none"
	d2$OM_type[!d2$OM_used] <- "none"
	d2$variety[grepl("^Desi", d2$variety)] <- "Desi maka"
	d2$crop_price <- price$crop_price[match(d2$hhid, price$hhid)]

	## the main cause of damage to the crop
	cause <- tolower(ifelse(r2$DamageCause %in% "Other (specify)", r2$DamageCause_other, r2$DamageCause))
	d2$stress <- NA
	d2$stress[r2$WheatDamageYN == "No"] <- "none"
	d2$stress[grepl("storm", cause)] <- "wind"
	d2$stress[grepl("bird", cause)] <- "birds"
	d2$stress[grepl("animal", cause)] <- "birds;wild animals"
	d2$stress[grepl("rats", cause)] <- "rodents"
	d2$stress[grepl("parrot", cause)] <- "birds;rodents"
	d2$stress[grepl("pest", cause)] <- "pests"
	d2$stress[grepl("rain", cause)] <- "drought"
	d2$stress[grepl("water|pani", cause)] <- "excess water" # "pani jyada ho gaya": too much water

	d3 <- data.frame(
		hhid = as.character(r3$Respondent_ID),
		field_id = as.character(r3$HH_PlotsID),
		soil_texture = gsub("sandy$", "sand", tolower(r3$HH_PlotSoil)),
		landscape_position = tolower(r3$HH_PlotType),
		land_tenure = tolower(r3$HH_PlotTenureStatus)
	)
	d2 <- merge(d2, d3, by=c("hhid", "field_id"), all.x=TRUE)

	d <- carobiner::bindr(d1, d2)

	## grain, or cobs if there was no dry grain
	d$fwy_cobs <- d$cobs / d$field_size
	d$yield <- ifelse(d$grain > 0, d$grain, d$cobs) / d$field_size
	d$yield_part <- ifelse(d$grain > 0 | d$cobs == 0, "grain", "cob")
	d$yield_isfresh <- TRUE
	d$yield[((d$grain > 0) & (d$cobs > 0)) | (d$yield == 0)] <- NA
	d$grain <- d$cobs <- NULL

	## household
	i <- match(d$hhid, r4$Respondent_ID)
	d$location <- carobiner::fix_name(r4$Village[i], "title")
	d$interview_date <- as.character(as.Date(substr(r4$SurveyStart[i], 1, 10), "%d/%m/%Y"))
	d$hh_size <- r4$totalhhmem[i]
	d$electricity <- r4$HH_electricity[i] == "Yes"
	i <- match(d$hhid, r5$Respondent_ID)
	d$farmland_owned <- as.vector((r5$HH_TotalOwned * units[r5$LandUnit])[i])
	d$cropland <- as.vector((r5$HH_CultivatedArea * units[r5$LandUnit])[i])
	r6 <- r6[r6$member_relation == "Household head", ]
	i <- match(d$hhid, r6$Respondent_ID)
	d$sex <- tolower(r6$gender_code[i])
	d$age <- r6$member_age[i]
	edu <- r6$HHMem_Education[i]
	d$education_years <- as.integer(ifelse(edu == "No schooling completed", 0, gsub("[^0-9]", "", edu)))

	i <- match(d$hhid, r7$Respondent_ID)
	d$latitude <- as.numeric(r7$SF__GPS_location_latitude[i])
	d$longitude <- as.numeric(r7$SF__GPS_location_longitude[i])
	d$elevation <- as.numeric(r7$SF__GPS_location_altitude[i])
	d$elevation[d$elevation < 50] <- NA
	d$geo_uncertainty <- r7$SF__GPS_location_precision_num[i]
	## no coordinates, or not in Mayurbhanj
	j <- is.na(d$latitude) | (d$latitude < 21)
	d$latitude[j] <- r7$SF_gpslatitude_surveybe[i[j]]
	d$longitude[j] <- r7$SF_gpslongitude_surveybe[i[j]]
	d$geo_uncertainty[j] <- 2000
	d$elevation[j] <- NA
	d$geo_from_source <- TRUE

	d$country <- "India"
	d$adm1 <- "Odisha"
	d$adm2 <- "Mayurbhanj"
	d$crop <- "maize"
	d$season <- "kharif"
	d$currency <- "INR"
	d$trial_id <- paste0(d$hhid, "-", substr(d$planting_date, 1, 4))
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
