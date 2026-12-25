# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
TAMASA Tanzania. Agronomy Panel Survey (APS) 2017. Crop Cut & Soil Sample.

TAMASA Agronomy Panel Survey 2016/17 Season. This file contains the results of soil analysis at 0-20 and 20-50 cm soil depths from approximately 580 maize fields in the Southern Highlands, Northern and Eastern Zones of Tanzania in May-August 2017. Soil data can be linked to associated maize yield and biomass by the common HHID. (2018-11-19)
"

issues <- "
	The coordinates of S06020303, S08010202 and S08020208 are those of each other's villages (80 to 190 km away).
	Either the household codes or the coordinates of these three farms are switched; not changed.
	Ten other farms are 1 to 10 km from the crop cut with the same household code in hdl:11529/10548242.
	The abstract mentions the Eastern Zone, but there are no samples from there.
"

notes <- "
	hhid is the key to merge with the maize yield, stover and pigeon pea data of 2017 (hdl:11529/10548242, 10548237 and
	10548236). All farms with a yield have soil data; 13 of 343 farms are more than 1 km apart (see issues).
	The crop cuts (hdl:11529/10548235) and soil data (hdl:11529/10548218) of 2016 have the same hhid, but not always the same field.
	Household code S08010301 is used for two farms; the one in the north was renamed S08010301_2, as in hdl:11529/10548242.
	Region and district are codes in the raw data; names are from hdl:11529/10548235. location_id is the ward part of hhid.
	EC is in uS/cm and not in dS/m as reported (values up to 249); converted to mS/cm.
	C and N are total C and total N.
	16 samples without results were removed.
	NOT PROCESSED: names of the farmers (private) and comments. Some comments say that the soil was less than 50 cm deep.
"

	uri <- "hdl:11529/10548153"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		response_vars = "none",
		treatment_vars = "none",
		related_to = "survey:hdl_11529_10548242;survey:hdl_11529_10548237;survey:hdl_11529_10548236",
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-08-31",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "TAMASA_TZ_APS_Soil_2017.xlsx"]
	r <- carobiner::read.excel(f, sheet="Revised_Data")
	# remove the summary rows at the bottom and samples without results
	r <- r[(r$Country %in% "Tanzania") & !is.na(r$C), ]

	adm1 <- c(N01="Arusha", N03="Kilimanjaro", N04="Manyara", S02="Iringa", S05="Mbeya", 
		S06="Njombe", S07="Rukwa", S08="Ruvuma", S09="Songwe")
	adm2 <- c(N0101="Arumeru", N0102="Karatu", N0103="Monduli", N0301="Hai", N0302="Moshi Rural", 
		N0303="Mwanga", N0304="Rombo", N0305="Siha", N0401="Babati", N0402="Hanang", N0403="Kiteto", 
		N0404="Mbulu", S0201="Iringa Rural", S0202="Kilolo", S0203="Mufindi", S0501="Mbeya Rural", 
		S0601="Ludewa", S0602="Njombe Urban", S0603="Wanging'ombe", S0701="Nkasi", 
		S0702="Sumbawanga Rural", S0801="Namtumbo", S0802="Songea Rural", S0901="Mbozi", S0902="Momba")

	d <- data.frame(
		country = r$Country,
		region = r$Zone,
		adm1 = adm1[r$Region],
		adm2 = adm2[r$District],
		location_id = substr(r$HHID, 1, 7),
		longitude = r$Longitude,
		latitude = r$Latitude,
		elevation = r$Altitude,
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE,
		date = "2017",
		hhid = r$HHID,
		sample_id = r$SSID,
		depth_top = as.numeric(gsub("-.*", "", r$Depth)),
		depth_bottom = as.numeric(gsub(".*-", "", r$Depth)),
		# total C is in %, total N from % to mg/kg
		soil_C_total = r$C,
		soil_N_total = r$N * 10000,
		soil_pH = r$pH,
		# reported as dS/m, but the values (median 43) are uS/cm
		soil_EC = r$EC.S / 1000,
		soil_P = r$P,
		soil_K = r$K,
		soil_Ca = r$Ca,
		soil_Mg = r$Mg,
		soil_Na = r$Na,
		soil_S = r$S,
		soil_Al = r$Al,
		soil_B = r$B,
		soil_Fe = r$Fe,
		soil_Mn = r$Mn,
		soil_Zn = r$Zn
	)
	d$hhid[d$hhid == "S08010301" & d$latitude > -10.41] <- "S08010301_2"

	# the codebook has "wet method" for Mg
	soilmeta <- data.frame(
		variable = c("soil_P", "soil_K", "soil_Ca", "soil_Na", "soil_S", "soil_Al", "soil_B", "soil_Fe", "soil_Mn", "soil_Zn"),
		method = "Mehlich3"
	)

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
