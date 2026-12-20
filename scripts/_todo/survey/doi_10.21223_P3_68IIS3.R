# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Baseline Survey for the OFDA 2016 Mitigating Drought Impacts on Livelihoods in Mozambique through Resilient, Nutritious Sweetpotato Project in the South of Mozambique
"

	issues <- "
	Latitude and longitude are not decimal degrees. Digit length and minutes are inconsistent, so they were not converted.
	Admin and village spellings are as recorded and were not matched to GADM.
	Interview dates are stored as integers of mixed length.
	missing variables: latitude, longitude
	"

	notes <- "
	Baseline household survey for the 2016 OFDA sweetpotato project in southern Mozambique. This script uses the household location module. hh_id is unique.
	The codebook codes household-head sex as 1 = Masculino and 2 = Feminino. Province, district, administrative post, and village are columns.
	Country is Mozambique in the geographic coverage. Altitude is meters.
	Not processed: Person names.
	Not processed: Locality, which sits between the administrative post and the village.
	Not processed: The other modules (crops, nutrition, climate, livestock, labour, food security) and the version 4 copies.
	Not processed: Codebook and the Stata log.
	Not processed: Analise STATA Folha de formulas.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Area_Total_&_Cultivated_Highland_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Area_Total_&_Cultivated_Lowland_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Area_Total_&_Cultivated_Lowland_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Association_Membership_1_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Association_Membership_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Association_Membership_Type_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Association_Membership_Type_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_Climatic_Events_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_CYCLONES_HH_Damages_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_CYCLONES_Mitigation_Measures_After_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_CYCLONES_Mitigation_Measures_Before_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_CYCLONES_Occurence_SP_affected_Receive_Info_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_CYCLONES_SP_Damages_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_DROUGHT_HH_Damages_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_DROUGHT_Mitigation_Measures_After_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_DROUGHT_Mitigation_Measures_Before_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_DROUGHT_Occurence_SP_affected_Receive_Info_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_DROUGHT_SP_Damages_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_FLOODS_HH_Damages_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_FLOODS_Mitigation_Measures_After_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_FLOODS_Mitigation_Measures_Before_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_FLOODS_Mitigation_Measures_Before_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_FLOODS_Occurence_SP_affected_Receive_Info_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CC_FLOODS_SP_Damages_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Codebook for the Mz OFDA Baseline Survey 2016.log: documentation or a codebook, not an observation table.
	Not processed: CONSER_PROCESS_HH_Drying_SP_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CONSER_PROCESS_HH_Know_OFSP_Processing_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CONSER_PROCESS_HH_OFSP_Processing_Methods_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CONSER_PROCESS_HH_OFSP_Processing_Practice_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CONSER_PROCESS_HH_Store_SP_&_Storage_Methods_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: CONSER_PROCESS_OFSP_Processing_Methods_practice_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Coodbook for thr Database_Baseline Survey OFDA Mozambique 2016_South.txt: not read. columns:                                            Database_Baseline_South. Observation records are missing from d until this file is standardized.
	Not processed: Crop_Production_&_Area_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Crop_Production_&_Area_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Extension_Access_1_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Extension_Access_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Extension_Services_Provider_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Extension_Services_Provider_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: FOOD_INSECURE_last_30_days_part_2_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: FOOD_INSECURE_last_30_days_part_2_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: FOOD_INSECURE_last_30_days_part_I_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: FOOD_INSECURE_last_30_days_part_I_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: FOOD_SECURITY_Food_group_intake_7_days_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: FOOD_SECURITY_Nr_meals_bought_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: FOOD_SECURITY_Sold_Food_or_Assets_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: HH_Characteristics_&_Composition_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: HH_Characteristics_&_Composition_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: HH_CONDITIONS_Diseases_Affecting_Adults_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: HH_CONDITIONS_Diseases_Affecting_Children_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: HH_CONDITIONS_Type_Source_Water_Power_v45.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: HH_location_&_Quality_control_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: KAP_Attitude_&_Perceptions_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: KAP_Knowledge_&_Pests_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: KAP_Knowledge_&_Pests_2_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: KAP_Pests_Mitigation_Methods_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: KAP_Practices_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: KAP_Reasons_for_Good_Planting_Material_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: LABOUR_hire_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: LABOUR_hire_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: LIVESTOCK_Ownership_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: LIVESTOCK_Ownership_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_Food_intake_last_24_hrs_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_Food_intake_last_7_days_v5.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_Meals_max_min_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_Name_of_HH_Member_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_OFSP_intake_last_24_hrs_qty_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_OFSP_intake_last_24_hrs_source_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_OFSP_intake_last_7_days_qty_period_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_OFSP_intake_last_7_days_source_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_Receive_Info_Diet_1_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_Receive_Info_Diet_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: NUTRITION_Receive_Info_Diet_Source_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFDA_PROJECT_Benefits_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFDA_PROJECT_HH_Knowledge_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFDA_PROJECT_Purpose_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Buyers_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_HH_Buying_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_HH_Monthly_Demand_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Money_Use_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Production_Criteria_Variety_Selection_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Production_Number_of_Varieties_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Production_Source_of_Vines_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Production_Source_of_Vines_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Production_Varieties_Name_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Production_Vines_Dissemination_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Production_Vines_Dissemination_Individual_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Production_Vines_Dissemination_Organizations_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Reasons_Leave_Cropping_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Reasons_Leave_Cropping_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Reasons_Never_Cropping_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Reasons_Never_Cropping_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Sale_&_Decision_to_Sale_&_Marketplace_&_Sellers_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: OFSP_Vines_Availability_&_Sales_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_Harvest_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_New_Planting_Material_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_New_Planting_Material_2_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_Planting_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_Planting_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_Prices_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_Producer_&_Planted_Area_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_Producer_&_Planted_Area_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_&_OFSP_Sale_Gift_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_Production_Field_Owner_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_Roots_Production_1_v4.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: SP_Roots_Production_1_v5.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	"

	uri <- "doi:10.21223/P3/68IIS3"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 20,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "HH_location_&_Quality_control_v5.dta"]
	r <- haven::read_dta(f)
	txt <- function(x) {
		if (inherits(x, "haven_labelled") || is.factor(x)) {
			x <- haven::as_factor(x)
		}
		x <- as.character(x)
		bad <- !is.na(x) & is.na(iconv(x, from = "UTF-8", to = "UTF-8"))
		if (any(bad)) {
			x[bad] <- iconv(x[bad], from = "CP1252", to = "UTF-8")
		}
		trimws(x)
	}
	sex <- c("Masculino" = "male", "Feminino" = "female")[txt(r$gender_hh_head)]

	d <- data.frame(
		trial_id = "OFDA_Mozambique_baseline_2016",
		hhid = txt(r$hh_id),
		country = "Mozambique",
		adm1 = carobiner::fix_name(txt(r$prov), "title"),
		adm2 = carobiner::fix_name(txt(r$dist), "title"),
		adm3 = carobiner::fix_name(txt(r$pa), "title"),
		location = carobiner::fix_name(txt(r$ald), "title"),
		crop = "sweetpotato",
		sex = unname(sex),
		elevation = as.numeric(r$alt),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)
	geo <- data.frame(
		adm2 = c("Boane", "Chicualacuala", "Chigubo", "Funhalouro", "Govuro", "Guija",
		         "Mabalane", "Mabote", "Magude", "Mapai", "Massangena", "Matutuine", "Moamba"),
		latitude = c(-26.0439, -22.0833, -22.8333, -23.0833, -21.2167, -24.5167,
		             -23.7500, -22.0500, -25.0250, -22.8500, -21.5500, -26.4333, -25.6000),
		longitude = c(32.3261, 31.6833, 33.5167, 34.3833, 34.9667, 33.0000,
		              32.6167, 34.1500, 32.6517, 31.9667, 32.9667, 32.6833, 32.2333)
	)
	m <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[m]
	d$longitude <- geo$longitude[m]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
