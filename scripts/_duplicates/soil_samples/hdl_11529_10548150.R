# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of hdl:11529/10548218, which is kept. The same 1145 samples are in hdl:11529/10548218 and in hdl:11529/10548272 (same file as this one).
# 10548218 is kept because it has more household codes (HHID); these are needed to merge the soil samples with the crop cuts
# (hdl:11529/10548235) and the household survey (hdl:11529/10548039). Nothing is lost.
# hdl:11529/10548307 (TAMASA Tanzania compilation) also has the same soil data

carob_script <- function(path) {

"
TAMASA Tanzania. Agronomy Panel Survey (APS) 2016. Crop Cut & Soil data

The 2016 Agronomy Panel Survey (APS) for Tanzania is the first wave of a yearly farm household panel dataset collected under the BMGF-funded project Taking Maize Agronomy to Scale in Africa (TAMASA), in collaboration with the Sustainable Intensification Innovation Lab (SIIL). The APS is a detailed farm household survey with agronomic, yield and soils components for a focal field. This is a yearly panel survey, i.e. data are collected on the same households and fields every year for the duration of the project. The purpose of the data collection is severalfold: 1. To better document spatio-temporal variability in agronomic management and yield outcomes 2. To facilitate research on a. drivers of yield outcomes (i.e. role of alternative agronomic practices), and b. the determinants of farmer decision-making (i.e. in adopting particular agronomic practices) that contribute to observed yield outcomes 3. To test the hypothesis that farm-level socioeconomic data adds value to our understanding of yield outcomes (and, thus, our ability to predict such outcomes in the future, using geospatially explicit approaches) 4. To serve as a baseline for the evaluation of site-specific nutrient management tools, using randomized control experimental approaches, combined with econometric analysis of panel survey data (2018-11-14)
"

issues <- "
	36 sample codes (SSID) are used for two farms, with different results. The results may be switched between these farms.
	Four farms have two samples of the same depth in the same place; both are kept.
	S08010208 (FarmID 1605230201) and S08010307 (FarmID 1605241701) are not in the crop cut data, and their codes belong
	to other farms there. They have the FarmID as hhid.
"

notes <- "
	hhid is the key to merge with the maize crop cuts of 2016 (hdl:11529/10548235): 445 of the 453 farms with a yield have soil data,
	all within 200 m. The crop cuts and soil data of 2017 have the same hhid, but not always the same field.
	The household codes of 39 farms in Ruvuma differ from those in hdl:11529/10548235 for the same FarmID and coordinates.
	The codes of 10548235 are used here. Of the Ruvuma farms that were sampled again in 2017 (hdl:11529/10548153), 56 of 76 are
	then within 200 m of the 2016 location; with the original codes that was 24 of 84.
	55 farms have no household code here; most have one in hdl:11529/10548235 (same FarmID), and that code is used.
	If there is no code at all, hhid is the FarmID, as in hdl:11529/10548235. It is missing for two farms in Rukwa.
	N03020202 is used for two farms; the one in Ngasini is N03020202_2, as in hdl:11529/10548235.
	EC is in uS/cm and not in dS/m as reported (values up to 321); converted to mS/cm.
	C and N are total C and total N. Village and ward were switched.
	9 samples without results were removed.
	Zone is not an administrative unit; it is in region.
	NOT PROCESSED: TAMASA_TZ_APS_CC_2016.xls only has metadata of the crop cuts, no data.
"

	uri <- "hdl:11529/10548150"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		response_vars = "none",
		treatment_vars = "none",
		related_to = "survey:hdl_11529_10548235",
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-09-01",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "TAMASA_TZ_APS_Soil_2016.xlsx"]
	r <- carobiner::read.excel(f, sheet="Data")
	# remove the summary rows at the bottom and samples without results
	r <- r[(r$Country %in% "Tanzania") & !is.na(r$C), ]

	d <- data.frame(
		country = r$Country,
		region = r$Zone,
		adm1 = r$Region,
		adm2 = gsub("_", " ", r$District),
		adm3 = r$Ward,
		location = r$Village,
		site = r$Hamlet,
		longitude = r$Longitude,
		latitude = r$Latitude,
		elevation = r$Altitude,
		geo_uncertainty = r$GPS_Precision,
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE,
		date = "2016",
		hhid = r$HHID,
		sample_id = r$SSID,
		depth_top = as.numeric(gsub("-.*", "", r$Depth)),
		depth_bottom = as.numeric(gsub(".*-", "", r$Depth)),
		# total C is in %, total N from % to mg/kg
		soil_C_total = r$C,
		soil_N_total = r$N * 10000,
		soil_pH = r$pH,
		# reported as dS/m, but the values (median 45) are uS/cm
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

	# household codes from hdl:11529/10548235, by FarmID. First for farms without a code
	ids <- c(
		"FkVBhX8y"="N01010101", "HNSvEyuB"="N01010103", "IXhDcy7M"="N01010205", "R9bZkRmh"="N01010301", "a32t2lXV"="N01010304",
		"6gugn9yf"="N01010305", "UogZfXTQ"="N01010306", "c2UY7OBX"="N01020104", "CNaFj2sp"="N01020205",
		"n7H8PcBP"="N01030101", "waHvmsTw"="N01030103", "QGj3xHJo"="N01030206", "AfUsB7Gx"="N01030302",
		"p3SpBoqi"="N01030304", "KCc4LvoL"="N03010303", "479Q3bIj"="N03010304", "hyYCUjZi"="N03010305",
		"nJXAcok0"="N03020204", "dVZb5ZSn"="N03020305", "OR4v1zav"="N03030205", "2u31lfCx"="N03030306",
		"StZgoj03"="N03030307", "9RFfeDDz"="N03040107", "EwVWIVyF"="N03040206", "NBLoiBPQ"="N03040207",
		"mxdoIIQe"="N03040302", "EmdCP8Si"="N03040305", "gIPJVONf"="N03050206", "7k9odDra"="N04010108",
		"7cvw3Mh5"="N04010301", "VwEZlQnM"="N04020101", "LN1oZsLr"="N04020102", "epNqutjv"="N04020105",
		"pe32kc2o"="N04020106", "BNGbmFna"="N04020206", "JL8BcIG8"="N04020302", "FX23PuPU"="N04020304",
		"1KNswdjC"="N04030108", "dv0ZDIsw"="N04040204", "MRuSybNM"="S02020304", "eEYoe8Xs"="S06010305"
	)
	i <- is.na(r$HHID)
	d$hhid[i] <- ids[gsub("FARMID-", "", r$FarmID[i])]
	# this FarmID is used for two farms
	d$hhid[i & r$FarmID %in% "FARMID-3xLFQJjb"] <- ifelse(r$Latitude[i & r$FarmID %in% "FARMID-3xLFQJjb"] < -4.25, "N04010308", "N04010306")
	d$hhid[grepl("1464677540097", r$FarmID)] <- "S07010303"

	# and for the farms in Ruvuma
	ruvuma <- c(
		"1605262001"="1605262001", "1605232001"="S08010101", "1605230601"="S08010102", "1605240602"="S08010103",
		"1605232401"="S08010104", "1605241902"="S08010106", "1605230501"="S08010107", "1605241901"="S08010108",
		"1605230901"="S08010203", "1605231201"="S08010205", "1605240401"="S08010206", "1605231602"="S08010208",
		"1605231601"="S08010209", "1605241402"="S08010301", "1605231401"="S08010302", "1605230801"="S08010303",
		"1605240101"="S08010304", "1605241401"="S08010306", "1605230101"="S08010307", "1605240201"="S08020104",
		"1605240901"="S08020105", "1605240202"="S08020106", "1605241001"="S08020107", "1605240902"="S08020108",
		"1605261903"="S08020202", "1605260604"="S08020203", "1605250501"="S08020204", "1605260701"="S08020205",
		"1605260201"="S08020206", "1605252001"="S08020207", "1605260502"="S08020208", "1605250603"="S08020302",
		"1605250801"="S08020303", "1605250103"="S08020304", "1605261401"="S08020305", "1605260101"="S08020306_2",
		"1605251401"="S08020307", "1605250102"="S08020308", "1605261702"="S08020309"
	)
	i <- r$Region == "Ruvuma" & r$FarmID %in% names(ruvuma)
	d$hhid[i] <- ruvuma[r$FarmID[i]]
	d$hhid[r$HHID %in% "S08010208"] <- "1605230201"
	d$hhid[r$HHID %in% "S08010307"] <- "1605241701_2"

	d$hhid[r$HHID %in% "N03020202" & r$Village == "Ngasini"] <- "N03020202_2"

	# no household code: use the FarmID (but not if that is a link to a picture)
	i <- is.na(d$hhid) & !grepl("^http|n/a", r$FarmID)
	d$hhid[i] <- r$FarmID[i]

	# the codebook has "wet method" for Mg
	soilmeta <- data.frame(
		variable = c("soil_P", "soil_K", "soil_Ca", "soil_Na", "soil_S", "soil_Al", "soil_B", "soil_Fe", "soil_Mn", "soil_Zn"),
		method = "Mehlich3"
	)

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
