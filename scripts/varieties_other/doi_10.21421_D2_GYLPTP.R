# R script for "carob"
# license: GPL (>=3)

## ISSUES
## 


carob_script <- function(path) {

"
Heat tolerance of chickpea (Cicer arietinum L.) genotypes in thermal zone of Ethiopia, a case of Werer station

This database includes the research work carried out to assess the variability among chickpea genotypes for heat tolerance and high yield potential under thermal zone of Ethiopia by screening at hot spot location. The station is located at 9°20'31' N and 40°10'11' E in the Middle Awash rift valley. The elevation is at about 740 meters above sea level. The long rainy season occurring from July to September accounts for 264 mm rainfall and the short rainy season from February to April accounts 156 mm. The minimum/maximum annual temperatures is 18.9OC/38OC, while the average annual temperature is 28.4OC.  Field evaluation of 18 early maturing chickpea genotypes including both Kabuli and Desi types was conducted during 2015 offseason using two planting dates of 33 January and 24th February. It involves advancing sowing date to synchronize the reproductive phase of the crop with the occurrence of higher temperature (>35OC). This method was employed to optimize planting date and to effectively identify heat tolerant germplasms. This study used measure of plant growth, yield traits and temperature prediction at different developmental stages of chickpea as tools for heat tolerance screening. Heat indices including SSI, TOL and STI were also calculated for better evaluation of genotypes for heat tolerance and some genotypes were found heat tolerant relative to others. Hence, these lines can be used in breeding program either for direct advancement based on their agronomic merit or could be used in crossing program for further manipulation.
"

	uri <- "doi:10.21421/D2/GYLPTP"
	group <- "varieties_other"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = "https://www.researchgate.net/publication/325094273",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-08-09",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,	
		notes = NA
	)
	

	f <- ff[basename(ff) == "Data file of Heat tolerance of chickpea genotypes in thermal zone of Ethiopia.xlsx"]

	r <- carobiner::read.excel(f)
 
	d <- data.frame(
		variety = r$Treatment,
		rep= as.integer(r$`Replication number`),
		flowering_days= r$DFFL_1stCount_day,
		maturity_days= r$TimTimMat_Count_dayeMat,
		seed_weight= r$SDWT_100Wgh_g*10,
		yield= r$SYHA_Comp_kgha,
		# in kg/ha despite the column name: the paper has the same means in kg/ha, and HI_Comp_pct = 100 * yield / BY_Meas_gPlot.
		# The paper says that the biomass was air-dried (38 C, 48 h), not oven-dried, so it is fresh weight.
		fwy_total= r$BY_Meas_gPlot,
		harvest_index= r$HI_Comp_pct,
		location= "Werer station",
		country= "Ethiopia",
		# 40 deg 10' 11" E, 9 deg 20' 31" N in the dataset description
		longitude= 40.1697,
		latitude= 9.3419,
		elevation= 740,
		stress= "heat",
		crop= "chickpea",
		row_spacing= 30 ,
		plant_spacing= 10,
		plot_area= 4.8, # m2 (4 m x 1.2 m)
		yield_part ="seed",
		trial_id= "1",
		is_survey= FALSE,
		on_farm= FALSE ,
		irrigated= NA,
		yield_moisture = as.numeric(NA),
		yield_isfresh = NA,
		geo_from_source= TRUE,
		geo_uncertainty= 1000,
		geo_source= NA,
		record_id= as.integer(1:nrow(r))
	)
	
	# The paper gives 23 January and 24 February 2015 ("33 January" in the abstract is a typo).
	# The means of records 1-63 and 64-126 match those in the paper for the first and second planting.
	i <- which(d$record_id <= 63)	
	d$planting_date <- "2015-02-24"  	
	d$planting_date[i] <- "2015-01-23"
	# harvest date is not reported; estimated from days to maturity
	d$harvest_date <- as.character(as.Date(d$planting_date) + d$maturity_days)
 
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)

	carobiner::write_files(path, meta, d)

}


