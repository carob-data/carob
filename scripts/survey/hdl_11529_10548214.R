# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# input_distance: distance from the farm to the input dealer, km (checked: market_distance, field_distance)
# slope_class: slope of the field as a class; gentle, medium, steep (checked: land_slope = degrees, landscape_position)
# house_rooms: number of rooms in the house (checked: housing_quality, hh_size)
# farm_equipment: farm tools owned by the household (checked: land_prep_implement = tool used on this field)
# trainings: number of agronomic trainings the farmer had (checked: none)
# extension_trust: trust of the farmer in the extension service (checked: none)
# residue_cover: soil covered by crop residue, % (checked: previous_crop_residue_perc = % of the residue)
# grain_moisture: moisture of the grain sample, % (checked: yield_moisture)

## NEW VALUES
# animal: ox, cow, calf (checked: cattle; the survey counts them separately)

carob_script <- function(path) {

"Crop cut survey in 2015 conducted by EIAR and CIMMYT. Replicated crop cuts of 16m2 in farmers fields along with additional data on nutrient use and variety, and soil sample. There are two linked files for early and mid-season data. (2015)"

issues <- "
	Two-product amounts such as \"NPS,Urea 50.10\" were read as 50 kg NPS and 100 kg urea.
	This is an interpretation: it gives the recommended 300 kg/ha for most fields (see notes).
	The metadata say that yields were adjusted to 12.5% moisture, but the formulas in the file do not do that.
	They use dry cob weight * 0.81. yield_moisture is therefore the measured grain moisture (10-14%).
	Plot 44.1 has 0.15 kg DAP on 0.375 ha; set to NA. Plot 71 has 350 kg on 0.3 ha; kept.
	One house has 70 rooms (probably 7); set to NA.
	The unit of 8 organic fertilizer amounts is \"Bags\" of unknown weight; not used.
"

notes <- "
	The xls file is a copy of the xlsx file; only the xlsx is used now. Each record was in the output twice.
	The summary rows below the data (without plot ID) were also in the output, with made-up coordinates; removed.
	Fertilizer amounts are kg per field (codebook); divided by the field size. The median is 300 kg/ha.
	In the raw data a trailing zero of a two-product amount is lost: 50.1 is 50 and 100, 25.5 is 25 and 50, 30.2 is 30 and 20.
	With this reading most rates are 100 kg/ha NPS or DAP and 200 kg/ha urea, like the records that have a normal total.
	N, P and K are only given if the amount of each product is known, and for DAP and urea only.
	Farm size is the size of the maize field (codebook), so it is field_size and not farmland.
	d has the mean of two quadrats of 16 m2; the long table has the quadrats (rep) and the livestock (animal, heads).
	Five plots have only one quadrat. In plot 12.2 the mean was typed in (6098); it is now the yield of quadrat 1 (6009).
	Plot 2.1: the yield of quadrat 1 and the mean were blank; computed from the weights with the formula of the other plots.
	No yield for 27 plots; kept, because they have management, soil and field observations.
	Soil EC is given in dS/m but has values of 20-100; these must be uS/cm, and were divided by 1000.
	Soil nutrients are taken as Mehlich-3, the method of the TAMASA project; the file does not state it.
	The yield data were collected 16-30 November 2015.
	NOT PROCESSED: names of input dealers, unnamed other animals.
	duplicate_in: all 100 records are also in hdl:11529/10548305, with rounded coordinates and fewer variables.
"

	uri <- "hdl:11529/10548214"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "EIAR;CIMMYT",
		publication = NA,
		related_to = "overlaps:hdl_11529_10548305",
		project = "TAMASA",
		data_type = "crop-cuts",
		design = NA,
		response_vars = "yield",
		treatment_vars = "none", 
		carob_contributor = "Shumirai Manzvera",
		carob_date = "2024-05-23",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)
	
	f <- ff[basename(ff) == "ET_BAko agronomy data.xlsx"]
	r <- carobiner::read.excel(f, sheet="Raw_Data", na=c("", "n/a", "."))
	r <- r[!is.na(r$`plot ID`), ]

	d <- data.frame(
		record_id = 1:nrow(r),
		hhid = as.character(r$`plot ID`),
		trial_id = as.character(r$`plot ID`),
		country = "Ethiopia",
		adm1 = "Oromia",
		adm2 = "West Shewa",
		location = gsub("[\r\n]+", " ", trimws(r$`Name of the Village`)),
		latitude = r$Latitude,
		longitude = r$Longitude,
		elevation = r$Altitude,
		geo_from_source = TRUE,
		is_survey = TRUE,
		on_farm = TRUE,
		crop_cut = !is.na(r$`grainyield_survey/quadrats[1]/fresh_wt_quadrat`),
		plot_area = 16,
		sex = tolower(r$Sex),
		age = r$Age,
		house_rooms = ifelse(r$`Household Rooms` == 70, NA, r$`Household Rooms`),
		housing_quality = paste0("wall: ", r$`Household Wall type`, "; floor: ", r$`Household Floor  type`, "; roof: ", r$`Household Roof  type`),
		farm_equipment = gsub(", ", ";", tolower(r$`Fram equipment owned`)),
		trainings = ifelse(r$`whether had  Agronomic training` == "No", 0, r$`Number of agronomy training obtained`),
		extension_trust = tolower(r$`Level trust for extension service`),
		input_distance = r$`Distance to Input (km)`,
		market_distance = r$`Distance to Market (km)`,
		field_distance = r$`Farm Distance to Home`,
		field_size = r$`Farm size (ha)`,
		land_tenure = r$`Land Tenure`,
		slope_class = gsub("_slope", "", tolower(r$`Farm Slope`)),
		soil_color = tolower(r$`Soil colour`),
		soil_texture = tolower(gsub("_", " ", r$`Soil type`)),
		crop = "maize",
		variety = trimws(r$`Type of Variety`),
		variety_type = gsub("_seeds", "", r$`Seed type (Local vs Improved)`),
		planting_date = as.character(as.Date(r$`Planting Date`)),
		harvest_date = "2015-11",
		planting_method = "line sowing",
		land_prep_method = "ploughing",
		land_prep_traction = "animal",
		intercrops = ifelse(r$`Cropping System` == "intercrop", "common bean", "none"),
		previous_crop = tolower(r$`Previous/precursor crop`),
		crop_rotation = tolower(r$`Crop Rotation with`),
		fertilizer_used = r$`Section_D/inorg_fertilizer` == "Yes",
		fertilizer_type = tolower(r$`Type of Inorganic Fertilizer`),
		fertilizer_times = ifelse(r$`Section_D/inorg_date/at_knee_high` == "TRUE", 2L, 1L),
		OM_used = r$`Apply Organic Fertilizer ?` == "Yes",
		OM_type = ifelse(r$`Apply Organic Fertilizer ?` == "Yes", "farmyard manure", "none"),
		OM_amount = ifelse(r$`Unit for Organic Fertilizer` == "Kg", r$`Amount of  Organic Fertilizer applied` / r$`Farm size (ha)`, NA),
		plant_density = r$`Average Number of crop stand /16m2` * 625,
		weed_cover = r$`Average % weed cover`,
		yield_part = "grain",
		yield_isfresh = TRUE,
		soil_C_total = r$`Carbon (%)`,
		soil_N_total = r$`Nitrogen (%)` * 10000, # from % to mg/kg
		soil_pH = r$pH,
		soil_EC = r$`EC.S (dS/m)` / 1000, # uS/cm to mS/cm, see notes
		soil_P = r$`P (mg kg-1)`,
		soil_K = r$`K (mg kg-1)`,
		soil_Ca = r$`Ca (mg kg-1)`,
		soil_Mg = r$`Mg (mg kg-1)`,
		soil_Na = r$`Na (mg kg-1)`,
		soil_S = r$`S (mg kg-1)`,
		soil_Al = r$`Al (mg kg-1)`,
		soil_B = r$`Boron (mg kg-1)`,
		soil_Fe = r$`Fe (mg kg-1)`,
		soil_Mn = r$`Mn (mg kg-1)`,
		soil_Zn = r$`Zn (mg kg-1)`
	)

	d$housing_quality <- tolower(gsub("_", " ", d$housing_quality))
	d$farm_equipment <- gsub("_", " ", d$farm_equipment)
	d$soil_color[d$soil_color == "other"] <- NA
	d$soil_texture <- gsub("clay sandy", "sandy clay", d$soil_texture)
	d$soil_texture <- gsub("loam soil", "loam", d$soil_texture)

	d$variety <- gsub("-", "", d$variety)
	d$variety <- gsub(", ?", ";", d$variety)
	d$variety <- gsub("(^|;)540", "\\1BH540", d$variety)
	d$variety <- gsub("Limmu", "Limu", d$variety)

	d$crop_rotation <- gsub(", ", ";", d$crop_rotation)
	d$crop_rotation <- ifelse(r$`If crop rotation is practiced` == "No", "none", d$crop_rotation)
	for (v in c("previous_crop", "crop_rotation")) {
		d[[v]] <- gsub("beans", "common bean", d[[v]])
		d[[v]] <- gsub("other", "unknown", d[[v]])
		d[[v]] <- gsub("vegetables", "vegetable", d[[v]])
		# hot pepper (Capsicum), not black pepper
		d[[v]] <- gsub("pepper", "chili pepper", d[[v]])
	}

	# sort the names so that "Urea,DAP" and "DAP & urea" become the same
	nps <- grepl("nps|nsp|sps", d$fertilizer_type)
	dap <- grepl("dap", d$fertilizer_type)
	urea <- grepl("ure", d$fertilizer_type)
	d$fertilizer_type <- ifelse(!d$fertilizer_used, "none", ifelse(nps, "NPS;urea", ifelse(urea, "DAP;urea", "DAP")))

	# Two enumerators wrote the amounts of two products as "first.second"
	kg <- as.numeric(r$`Amount of Inorganic Fertilizer (kg)`)
	two <- urea & (kg %% 1 != 0) & (r$Enumerator %in% c("Wondimu WB", "Soruma Gerbi"))
	second <- data.frame(
		code = c("1", "2", "3", "5", "8", "05", "25", "35"),
		kg = c(100, 20, 30, 50, 80, 50, 25, 35)
	)
	kg1 <- floor(kg)
	kg2 <- second$kg[match(sub("^[0-9]*\\.", "", as.character(kg)), second$code)]
	# 100.2 is 100 and 200; 30.2 and 13.2 have 20
	kg2[which(kg == 100.2)] <- 200
	total <- ifelse(two, kg1 + kg2, kg)
	total[!d$fertilizer_used] <- 0
	total[d$hhid == "44.1"] <- NA
	d$fertilizer_amount <- total / d$field_size
	d$OM_amount[!d$OM_used] <- 0

	# kg of each product; the first name in the raw data goes with the first number
	urea_first <- grepl("^ure", tolower(r$`Type of Inorganic Fertilizer`))
	kg_urea <- ifelse(two, ifelse(urea_first, kg1, kg2), ifelse(urea, NA, 0))
	kg_dap <- ifelse(two & dap, ifelse(urea_first, kg2, kg1), ifelse(dap & !urea, total, NA))
	kg_urea[!d$fertilizer_used] <- 0
	kg_dap[!d$fertilizer_used] <- 0
	d$N_fertilizer <- (kg_urea * 0.46 + kg_dap * 0.18) / d$field_size
	d$P_fertilizer <- kg_dap * 0.201 / d$field_size
	d$K_fertilizer <- ifelse(d$fertilizer_type %in% c("none", "DAP", "DAP;urea"), 0, NA)

	# the two quadrats
	w1 <- r$`grainyield_survey/quadrats[1]/fresh_wt_quadrat`
	# 0 means not measured (plot 12.2)
	w2 <- as.numeric(r$`grainyield_survey/quadrats[2]/fresh_wt_quadrat`)
	s1 <- r$`grainyield_survey/quadrats[1]/fresh_wt_subsample`
	s2 <- as.numeric(r$`grainyield_survey/quadrats[2]/fresh_wt_subsample`)
	w2[w2 == 0] <- NA
	q1 <- data.frame(
		record_id = d$record_id,
		rep = 1L,
		plant_density = r$`Number of crop stand /16m2 Q1` * 625,
		cob_density = r$`grainyield_survey/quadrats[1]/num_cobs` * 625,
		fwy_cobs = w1 * 625,
		# as in the raw data, but also for plot 2.1
		yield = w1 * r$`Dry weight Q1` / s1 * 0.81 * 625,
		grain_moisture = r$`Moisture content...99`,
		weed_cover = r$`% weed cover Q1`,
		residue_cover = ifelse(r$`if Crop residue is maintained Q1` == "No", 0, r$`% crop residue cover Q1`),
		disease_severity = ifelse(r$`Disease incidence Q1` == "No", 0, r$`% Disease Q1...86`),
		pest_severity = ifelse(r$`Insect pest incidence Q1...89` == "No", 0, r$`Insect pest incidence Q1...91`)
	)
	q2 <- data.frame(
		record_id = d$record_id,
		rep = 2L,
		plant_density = r$`Number of crop stand Q2/16m2` * 625,
		cob_density = as.numeric(NA),
		fwy_cobs = w2 * 625,
		yield = w2 * as.numeric(r$`Dry weight Q2`) / s2 * 0.81 * 625,
		grain_moisture = as.numeric(r$`Moisture content...111`),
		weed_cover = r$`% weed cover Q2`,
		residue_cover = ifelse(r$`if Crop residue is maintained Q2` == "No", 0, r$`% crop residue cover Q2`),
		disease_severity = ifelse(r$`Disease incidence Q2` == "No", 0, r$`% Disease Q1...87`),
		pest_severity = ifelse(r$`Insect pest incidence Q2` == "No", 0, r$`% Insect pest Q2`)
	)
	q1$grain_moisture[q1$grain_moisture == 0] <- NA
	q2$grain_moisture[q2$grain_moisture == 0] <- NA

	d$yield <- rowMeans(cbind(q1$yield, q2$yield), na.rm=TRUE)
	d$yield[is.nan(d$yield)] <- NA
	d$fwy_cobs <- rowMeans(cbind(q1$fwy_cobs, q2$fwy_cobs), na.rm=TRUE)
	d$fwy_cobs[is.nan(d$fwy_cobs)] <- NA
	d$yield_moisture <- rowMeans(cbind(q1$grain_moisture, q2$grain_moisture), na.rm=TRUE)
	d$yield_moisture[is.nan(d$yield_moisture)] <- NA

	quad <- rbind(q1, q2)
	quad$disease_severity <- ifelse(is.na(quad$disease_severity), NA, paste0(quad$disease_severity, "%"))
	quad$pest_severity <- ifelse(is.na(quad$pest_severity), NA, paste0(quad$pest_severity, "%"))

	# livestock; an empty cell means none
	herd <- data.frame(
		ox = r$`Number of Oxen owned`,
		cow = r$`Number of cows owned`,
		calf = r$`Number of calfs owned`,
		goat = r$`Number of Goats owned`,
		donkey = r$`Number of Donkeysowned`,
		sheep = r$`Number of sheeps owned`,
		horse = r$`Number of Horse owned`,
		chicken = r$`Number of Chikens owned`
	)
	animals <- data.frame(
		record_id = d$record_id,
		animal = rep(names(herd), each=nrow(herd)),
		heads = unlist(herd, use.names=FALSE)
	)
	animals$heads[is.na(animals$heads)] <- 0

	dlong <- carobiner::bindr(quad, animals)

	soilmeta <- data.frame(
		variable = c("soil_P", "soil_K", "soil_Ca", "soil_Mg", "soil_Na", "soil_S", "soil_Al", "soil_B", "soil_Fe", "soil_Mn", "soil_Zn"),
		method = "Mehlich-3"
	)

	# the same fields are in 10548305, with rounded coordinates
	d$duplicate_in <- "hdl_11529_10548305"

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}
