# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leaf_Ti: titanium content in leaf (mg/g)
# leaf_Cl: chlorine content in leaf (mg/g)
# leaf_Rb: rubidium content in leaf (mg/g)
# leaf_Sr: strontium content in leaf (mg/g)

carob_script <- function(path) {

"
Dataset for supporting the net agronomic assessment of yield limiting factors in maize production in Machakos county, Kenya

This dataset is used for a holistic analysis of the costs, benefits, and risks of on-farm soil and plant health management. The dataset was produced in 2017 by a combination of field measurements and farmer surveys. It was collected for a research study aimed at identifying and testing accurate, consistent, and cost-effective measurement tools and methodologies for evaluating the outcomes of agricultural projects. Soils data was analysed by wet spectral methods to generate estimates of the Nitrogen (N), Phosphorus (K), and Potassium (P) levels in the soils which was then used as inputs for a stochastic crop production model. The decision model consisted of two main sections targeting interactions between biotic factors (rainfall variability, availability of soil nutrients, risk of drought and temperature) and abiotic factors (farm management practices/intensity of farm management). With the two datasets, we ran a risk-return model to project the productivity of maize production and highlight yield-limiting factors.  The project was funded by Bill & Melinda Gates Foundation and TechnoServe under the Innovation in Outcome Measurement (IOM) program


unitOfAnalysis: Farm scale; 
dataCollector: World Agroforestry (ICRAF); 

samplingProcedure: We conducted a household survey to collect primary qualitative and quantitative information. A structured questionnaire which was pretested to evaluate the questions that covered a wide range of relevant agronomic and soil management topics was dispensed. A total of 134 households, comprising 58 females (43%) and 76 males (57%) were interviewed.; 

collectionMode: To clarify the decision problem and identify variables of interest in soil and plant health management, stakeholder engagement targeted Machakos county government officials, officials from fertilizer companies, agricultural research organizations and other development partners in a stakeholder workshop held in Nairobi on the 8-9 march, 2017. We used the insights generated during this workshop to design both the household survey used to collect sample data and the conceptual model used to project the decision’s outcomes.  The model was scripted in R programming language and ran using the ‘decisionSupport’ package. We ran 100,000 monte carlo iterations to produce distributions of output variables i.e. actual yield, projected yield and farm profits.; 

researchInstrument: Structured questionnaire and interviews
"

issues <- "
	The method behind the calculated yield (area, moisture content) is not described.
	The codebook does not say which plant part was sampled; the nutrient contents fit leaves.
	The three plots with a grain sample but a calculated yield of zero have no yield.
"

notes <- "
	yield is the calculated yield per plot; it was the farmer-reported yield before.
	The farmer-reported yield is the same for all plots of a farm; zeros were set to NA.
	A calculated yield of zero (43 plots; 40 without grain sample) was set to NA, as was one of 23 kg/ha.
	Farmer names in the raw data were replaced by anonymous household codes.
	field_size was in acres and was converted to ha; two zeros were set to NA.
	Electrical conductivity is labelled uS/cm, but the values (0.04 to 1.3) fit mS/cm.
	Nutrients measured by two laboratories are in the long format, with the method.
	Values below the detection limit ('<llq' and 0.001) were set to NA.
	Coordinates that were outside the reported sub-county were replaced.
	NOT PROCESSED: maize production input table, legend and R code (model inputs, not observations).
	NOT PROCESSED: youth and children (age limits not given), production purpose, source of finance.
	NOT PROCESSED: organic N, soil clusters, and elements that were never or rarely detected.
"

	uri <- "doi:10.34725/DVN/KKHVOF"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRAF",
		publication = NA,
		project = "Innovation in Outcome Measurement",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;yield_farmer",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2025-12-08",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "SoilTissueGrainYieldHS4_Soil agronomy.csv"]

	r <- read.csv(f, fileEncoding="UTF-8-BOM", na.strings=c("", "NA", "<llq"))
	r <- r[!is.na(r$County), ] # remove empty rows

	# farms with two plots have " Plot 1" or " Plot 2" after the farmer's name
	farmer <- trimws(gsub(" *plot.*", "", r$Farmer.Name, ignore.case=TRUE))
	acre <- 0.4046863

	d <- data.frame(
		record_id = 1:nrow(r),
		hhid = as.character(match(farmer, unique(farmer))),
		field_id = r$SSN,
		country = "Kenya",
		adm1 = r$County,
		adm2 = r$Sub.County,
		location = paste0(r$Sub.Location, " (", r$Location, ")"),
		site = r$Village,
		elevation = r$Altitude,
		is_survey = TRUE,
		on_farm = TRUE,
		survey_year = 2017L,
		# only the year of the survey is known
		planting_date = "2017",
		farmer_gender = c(F="female", M="male")[r$Gender],
		hh_size = r$Household,
		hh_adult_men = r$Adult.Male,
		hh_adult_women = r$Adult.Female,
		field_size = r$Estimate.Field.Size..Acres. * acre,
		irrigated = grepl("Irrigation", r$Source.of.Water),
		fertilizer_used = r$FarmNutrientInput == "Fertilizer",
		OM_used = r$FarmNutrientInput == "Manure",
		OM_type = ifelse(r$FarmNutrientInput == "Manure", "farmyard manure", "none"),
		market_type = tolower(gsub(" and ", ";", r$Market)),
		crop = "maize",
		yield = r$Calculated.Yield.Kg.Acre. / acre,
		yield_farmer = r$Reported.Yield.Kg.Acre. / acre,
		yield_part = "grain",
		yield_isfresh = TRUE,
		soil_color = r$color,
		soil_texture = r$Soil.Texture,
		soil_sand = r$Sand,
		soil_silt = r$Silt,
		soil_clay = r$Clay,
		soil_pH = r$pH,
		soil_EC = r$ECd,
		soil_SOC = r$OC,
		soil_C_total = r$TC_S,
		soil_CEC = r$CEC,
		soil_ex_acidity = r$Ex_Ac,
		soil_exch_bases = r$Ex_Bas,
		soil_Ca_exch = r$ExCa,
		soil_K_exch = r$Ex_K,
		soil_Mg_exch = r$ExMg,
		soil_Na_exch = r$ExNa,
		soil_PSI = r$PSI,
		soil_P = r$m3_P_S,
		soil_B = r$m3_B_S,
		soil_Cu = r$m3_Cu_S,
		soil_S = r$m3_S_S,
		soil_Mn = r$m3_Mn_S,
		soil_Zn = r$m3_Zn_S,
		soil_Fe = r$m3_Fe,
		soil_Al = r$m3_Al,
		soil_Al_total = r$Al_S,
		soil_Cr_total = r$Cr_S,
		soil_Fe_total = r$Fe_S,
		soil_Mn_total = r$Mn_S,
		soil_Ni_total = r$Ni_S,
		soil_P_total = r$P_S,
		soil_Ti_total = r$Ti_S,
		soil_Zn_total = r$Zn_S
	)

	d$field_size[d$field_size == 0] <- NA
	d$yield_farmer[d$yield_farmer == 0] <- NA
	# zeros are plots that were not measured; 23 kg/ha is too low to be a measured maize yield
	d$yield[d$yield < 50] <- NA

	# colors are not a texture. Keep "Red Soil" and "Black Soil" for soil_color only
	d$soil_texture <- c("Sandy Red Soil"="sand", "Sandy Black Soil"="sand", "Sandy Soil"="sand", "Sandy"="sand",
		"Sandy Loam"="sandy loam", "Loamy Red Soil"="loam", "Loamy Soil"="loam")[d$soil_texture]
	d$soil_color <- tolower(gsub(" Soil", "", d$soil_color))

	# N, C: % -> mg/g (x 10) or mg/kg (x 10,000). ICRAF: ppm -> mg/g
	dlong1 <- data.frame(
		record_id = d$record_id,
		method = "ICRAF; combustion (C, N), X-ray fluorescence (other elements)",
		soil_N_total = r$TN_S * 10000,
		leaf_C = r$TC_Pl * 10,
		leaf_N = r$TN_Pl * 10,
		leaf_P = r$P_Pl / 1000,
		leaf_K = r$K_Pl / 1000,
		leaf_S = r$S_Pl / 1000,
		leaf_Ca = r$Ca_Pl / 1000,
		leaf_Mg = r$Mg_Pl / 1000,
		leaf_Fe = r$Fe_Pl / 1000,
		leaf_Mn = r$Mn_Pl / 1000,
		leaf_Zn = r$Zn_Pl / 1000,
		leaf_Cu = r$Cu_Pl / 1000,
		leaf_Mo = r$Mo_Pl / 1000,
		leaf_Na = r$Na_Pl / 1000,
		leaf_B = NA,
		leaf_Al = r$Al_Pl / 1000,
		leaf_Cl = r$Cl_Pl / 1000,
		leaf_Ti = r$Ti_Pl / 1000,
		leaf_Rb = r$Rb_Pl / 1000,
		leaf_Sr = r$Sr_Pl / 1000,
		grain_C = r$TC_Gr * 10,
		grain_N = r$TN_Gr * 10,
		grain_P = r$P_Gr / 1000,
		grain_K = r$K_Gr / 1000,
		grain_S = r$S_Gr / 1000,
		grain_Mg = r$Mg_Gr / 1000,
		grain_Fe = r$Fe_Gr / 1000,
		grain_Mn = r$Mn_Gr / 1000,
		grain_Zn = r$Zn_Gr / 1000,
		grain_Cu = r$Cu_Gr / 1000,
		grain_Mo = r$Mo_Gr / 1000,
		grain_Na = NA,
		grain_B = NA,
		grain_Rb = r$Rb_Gr / 1000,
		grain_Cd = r$Cd_Gr / 1000,
		grain_Co = r$Co_Gr / 1000
	)

	# CROPNUTS: P, K, S, Ca, Mg in % (x 10 for mg/g), other elements in mg/kg
	# grain Ca is not used because it was always below the detection limit
	dlong2 <- data.frame(
		record_id = d$record_id,
		method = "CROPNUTS; Kjeldahl (N), Mehlich 3 (other elements)",
		soil_N_total = r$CNLS_N_S * 10000,
		leaf_C = NA,
		leaf_N = r$CNLS_N_Pl * 10,
		leaf_P = r$m3_P_Pl * 10,
		leaf_K = r$m3_K_Pl * 10,
		leaf_S = r$m3_S_Pl * 10,
		leaf_Ca = r$m3_Ca_Pl * 10,
		leaf_Mg = r$m3_Mg_Pl * 10,
		leaf_Fe = r$m3_Fe_Pl / 1000,
		leaf_Mn = r$m3_Mn_Pl / 1000,
		leaf_Zn = r$m3_Zn_Pl / 1000,
		leaf_Cu = r$m3_Cu_Pl / 1000,
		leaf_Mo = replace(r$m3_Mo_Pl, r$m3_Mo_Pl == 0.001, NA) / 1000,
		leaf_Na = r$m3_Na_Pl / 1000,
		leaf_B = r$m3_B_Pl / 1000,
		leaf_Al = NA,
		leaf_Cl = NA,
		leaf_Ti = NA,
		leaf_Rb = NA,
		leaf_Sr = NA,
		grain_C = NA,
		grain_N = r$CNLS_N_Gr * 10,
		grain_P = r$m3_P_Gr * 10,
		grain_K = r$m3_K_Gr * 10,
		grain_S = r$m3_S_Gr * 10,
		grain_Mg = r$m3_Mg_Gr * 10,
		grain_Fe = r$m3_Fe_Gr / 1000,
		grain_Mn = r$m3_Mn_Gr / 1000,
		grain_Zn = r$m3_Zn_Gr / 1000,
		grain_Cu = r$m3_Cu_Gr / 1000,
		grain_Mo = replace(r$m3_Mo_Gr, r$m3_Mo_Gr == 0.001, NA) / 1000,
		grain_Na = r$m3_Na_Gr / 1000,
		grain_B = r$m3_B_Gr / 1000,
		grain_Rb = NA,
		grain_Cd = NA,
		grain_Co = NA
	)
	dlong <- rbind(dlong1, dlong2)

	# Most villages are not on any map; the sub-location is used unless the village was found near it.
	# Points with source "unknown" are from the earlier version of this script. They were kept if they are
	# in the reported sub-county. The others are from Overture Maps: a town, a ward, or the sub-county.
	overture <- "Overture Maps divisions 2026-12-16"
	geo <- data.frame(
		sublocation = c("Ekalakala", "Ikaatini", "Kamwala", "Katitu", "Kibau", "Kikambuani", "Kithimani", "Kyawango", "Kyevaluki", "Mango", "Matetani", "Mathingau", "Matuu", "Mbusyani", "Mumbuni", "Myanyani", "Ndalani", "Ngumuti"),
		longitude = c(37.47, 37.557, 37.4771, 37.3796, 37.4771, 37.3473, 37.4547, 37.487, 37.343, 37.4771, 37.3473, 37.5851, 37.5485, 37.3796, 37.4207, 37.442, 37.423, 37.369),
		latitude = c(-0.968, -1.079, -1.3448, -1.3632, -1.3448, -1.3034, -1.1787, -1.311, -1.394, -1.3448, -1.3034, -1.2441, -1.1438, -1.3632, -1.2343, -1.328, -1.116, -1.342),
		geo_uncertainty = c(5000, 5000, 15000, 7000, 15000, 5000, 5000, 5000, 5000, 15000, 5000, 25000, 5000, 7000, 10000, 5000, 5000, 5000),
		geo_source = c("unknown", "unknown", overture, overture, overture, overture, overture, "unknown", "unknown", overture, overture, overture, overture, overture, overture, "unknown", "unknown", "unknown")
	)
	d$sublocation <- r$Sub.Location
	d <- merge(d, geo, by="sublocation", all.x=TRUE)
	d$sublocation <- NULL
	d$geo_from_source <- FALSE

	soilmeta <- data.frame(
		variable = c("soil_P", "soil_B", "soil_Cu", "soil_S", "soil_Mn", "soil_Zn", "soil_Fe", "soil_Al", "soil_K_exch", "soil_exch_bases",
			"soil_Al_total", "soil_Cr_total", "soil_Fe_total", "soil_Mn_total", "soil_Ni_total", "soil_P_total", "soil_Ti_total", "soil_Zn_total",
			"soil_PSI"),
		method = c(rep("Mehlich 3", 10), rep("X-ray fluorescence", 8), "Bache and Williams (1971)")
	)

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}
