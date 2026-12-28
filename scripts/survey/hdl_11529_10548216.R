# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Crop cut data collected by CSA in 2015 from 382 fields in West Showa, South West Showa, East and West Wollega, Jimma, Iliababur, East Showa, West and East Gojjam. Name of enumerator, name of farmer, gender, field coordinates (longitude, latitude, altitude), type of maize variety, name of variety, fertilizer use, fertilizer types, quantity (organic/inorganic), GPS location of the quadrant, number of crop stand, number of cobs, field weight of sub-samples, grain weight of sub-sample, weight of remaining cobs, field area (2016)"

issues <- "
	Fertilizer amounts are kg per field (codebook), but 35 of 222 give more than 1000 kg/ha; set to NA.
	The median rate is 238 and the maximum in the paper is 688 kg/ha. Rates between 600 and 1000 kg/ha are kept.
	Perhaps some amounts were already kg/ha: 375 is given for fields of 0.02 to 0.16 ha.
	The original amounts (kg) that are NA, by trial_id:
	6: 778, 9: 163, 24: 154, 58: 55, 129: 255, 138: 300, 161: 125, 180: 1125, 190: 375, 193: 714, 194: 625, 195: 10357,
	199: 8571, 200: 321, 247: 439, 248: 84, 306: 93, 313: 1876, 314: 888, 315: 23765, 317: 375, 318: 1876, 319: 375, 321: 1876,
	322: 936, 337: 375, 346: 568, 348: 625, 351: 292, 354: 73, 361: 1875, 379: 3458, 380: 375, 381: 375, 382: 54167.
	The yield column says \"moisture adjusted\" to 12.5%, but the formula is only fresh weight * air-dry / fresh sample weight.
	There is no moisture correction, and the grain moisture is not given; yield_moisture is therefore not set.
	The weights are taken to be of cobs, so the yield in the raw data was multiplied by 0.81. This is inferred, not stated.
	The protocol has \"weight of remaining cobs\", but the codebook and the column names have \"grain\".
	The 0.81 (grain / cob weight) is from the yield formula of the related survey hdl:11529/10548215.
	That formula is the same but for the 0.81. The codebook there also has \"grain\" for columns that are named \"cobs\".
	Organic amounts in local units (basket, kesha, kimba, kirchat, madaberiya, medebara, joniya) were not used.
	Organic amounts of more than 50 t/ha were set to NA.
	Zones are only listed in the metadata, not by record; adm1 and adm2 are missing.
"

notes <- "
	CSA is the Central Statistical Authority. The xls and xlsx files have the same data. Paper: Balemi et al. 2019.
	Fertilizer amounts are now divided by the field area (median 0.15 ha); they were reported as kg/ha.
	Organic amounts in kg, kuntal (quintal, 100 kg) and sacks of 50 or 100 kg were converted to kg/ha.
	The yields in the paper are the fresh weights (not dried or shelled) of these data. One quadrat of 16 m2 per field.
	Soil EC is given in dS/m but has values of 20-100; these must be uS/cm, and were divided by 1000.
	Soil P is extractable P (Mehlich-3, the method of the TAMASA project; not in the file) and not total P; C and N are total C and N. Depth 0-20 cm.
	Data were collected from 15 October to 30 December 2015.
	Each record is a different farm; the record number is used as hhid.
	MISSING: planting date, fertilizer products.
	duplicate_in: all 382 records are also in hdl:11529/10548305, with rounded coordinates and fewer variables.
"

	uri <- "hdl:11529/10548216"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1, 
		data_organization = "CIMMYT", 
		publication = "doi:10.5897/AJAR2019.14338", 
		related_to = "overlaps:hdl_11529_10548305",
		project = "TAMASA", 
		data_type = "crop-cuts", 
		design = NA,
		response_vars = "yield",
		treatment_vars = "none", 
		carob_contributor = "Cedric Ngakou", 
		carob_date = "2024-07-04",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "ET_Baseline_CSA_2015.xlsx"] 	
	r <- carobiner::read.excel(f, sheet = "Revised_data", na=c("", "."))

	d <- data.frame(
		# in a survey each record is a separate "trial"
		trial_id = as.character(1:nrow(r)),
		hhid = as.character(1:nrow(r)),
		country = "Ethiopia",
		latitude = r$latitude,
		longitude = r$longitude,
		elevation = r$altitude,
		geo_from_source = TRUE,
		is_survey = TRUE,
		on_farm = TRUE,
		crop_cut = TRUE,
		plot_area = 16, #16 m2
		field_size = r$`Field area (ha)`,
		farmer_gender = r$Gender,
		crop = "maize",
		variety = trimws(r$`Name of variety`),
		variety_type = gsub("_variety", "", tolower(r$`Type of variety`)),
		harvest_date = "2015",
		fertilizer_used = r$`Fertilizer type/inorganic` %in% TRUE,
		fertilizer_amount = r$`amount of Inorganic fertilizer` / r$`Field area (ha)`,
		OM_used = r$`Fertilizer type/organic` %in% TRUE,
		plant_density = r$`Number of crop stands /16m2` * 625,
		cob_density = r$`Number of cobs/16m2` * 625,
		yield_part = "grain",
		# inferred to be cob weight; 0.81 is the shelling factor used in hdl:11529/10548215, see issues
		yield = r$`Moisture adjusted grain  yield (kg /ha)` * 0.81,
		fwy_cobs = (r$`Field weight of remaining grain (kg/16m2)` + r$`Field weight of sub-sample grain`) * 625,
		yield_isfresh = TRUE,
		depth_top = 0,
		depth_bottom = 20,
		soil_C_total = r$`Carbon (%)`,
		soil_N_total = r$`Nitrogen (%)` * 10000, # from % to mg/kg
		soil_pH = r$pH,
		soil_EC = r$`EC.S (dS/m)` / 1000, # uS/cm to mS/cm, see notes
		soil_P = r$`P  (mg/kg)`,
		soil_K = r$`K  (mg/kg)`, 
		soil_Ca = r$`Ca  (mg/kg)`, 
		soil_Mg = r$`Mg  (mg/kg)`, 
		soil_Na = r$`Na  (mg/kg)`, 
		soil_S = r$`S  (mg/kg)`,
		soil_Al = r$`Al (mg/kg)`,
		soil_B = r$`Boron  (mg/kg)`,
		soil_Fe = r$`Fe  (mg/kg)`, 
		soil_Mn = r$`Mn  (mg/kg)`,
		soil_Zn = r$`Zn  (mg/kg)`
	)

	v <- d$variety
	v <- gsub("^[BbPp][Hh][ -]*(1|5|6)", "BH\\1", v)
	v <- gsub("^PHB3253$|^Phb3253$", "PHB3253", v)
	v <- gsub("^M[ae]lkasa ?4$", "Melkasa 4", v)
	v <- gsub("^melkasa$|^[Aa]wash melkasa$", "Awash Melkasa", v)
	v <- gsub("^LImu$|^Limat$", "Limu", v)
	v <- gsub("^[Mm]aize shone$|^SHONE$|^shone$|^Chone$", "Shone", v)
	v <- gsub("^Ha?bashe$", "Habesha", v)
	v <- gsub("^orome$|^Oromo Bokolo$", "Orome", v)
	v <- gsub("^[Kk]atumana$|^katomana$|^Kotumana$|^kawutuma$", "Katumani", v)
	v <- gsub("^kenya$", "Kenya", v)
	v[grepl("^Unk|^Local", v)] <- NA
	d$variety <- v

	## taking out the impossible ones. Others are still very high.
	# (round, because 22 kg on 0.022 ha is 1000)
	d$fertilizer_amount[round(d$fertilizer_amount, 3) > 1000] <- NA
	d$fertilizer_amount[!d$fertilizer_used] <- 0
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_used, NA, 0)

	# weight in kg of the units
	units <- data.frame(
		unit = c("Kg", "kg", "Kuntal", "Kunetal", "100 kg Sack container", "50 kg Sack container"),
		weight = c(1, 1, 100, 100, 100, 50)
	)
	i <- match(r$`Unit for Organic fertilizer`, units$unit)
	d$OM_amount <- r$`amount of organic fertilizer` * units$weight[i] / d$field_size
	d$OM_amount[d$OM_amount > 50000] <- NA
	d$OM_amount[!d$OM_used] <- 0

	soilmeta <- data.frame(
		variable = c("soil_P", "soil_K", "soil_Ca", "soil_Mg", "soil_Na", "soil_S", "soil_Al", "soil_B", "soil_Fe", "soil_Mn", "soil_Zn"),
		method = "Mehlich-3"
	)

	# the same fields are in 10548305, with rounded coordinates
	d$duplicate_in <- "hdl_11529_10548305"

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
