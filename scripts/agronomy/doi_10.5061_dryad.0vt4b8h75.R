# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Long-term tillage and cover cropping differentially influenced soil nitrous oxide emissions from cotton cropping system

Climate-smart agricultural practices, such as no-tillage (NT) and cover cropping, have been widely adopted and are anticipated to yield multiple benefits, including soil carbon sequestration, enhancing soil health, and crop yield stability. However, their influence on nitrous oxide (N2O) emissions varies, with the potential of both increasing and decreasing N2O emissions. Increasing N2O emissions under these practices may potentially offset the climate mitigation benefits from increased soil carbon sequestration. We investigated N2O emissions in response to 42 years of long-term adoption of NT and legume cover crop, under nitrogen rates of 0 and 67 kg N ha-1, in a continuous cotton system in the Southeastern US. Intensive manual chamber-based measurements were conducted over two growing seasons (2021-2022 and 2022-2023). Long-term NT did not significantly (p &gt; 0.05) affect cumulative N2O emissions during the study period. Hairy vetch cover crop-grown plots emitted 2-3 times more N2O than those without cover crops in 2021-2022, with no significant effect observed in 2022-2023. Cumulative emissions in cover crop plots were greater compared to those in no cover crop plots when fertilized with 67 kg N ha-1 in 2021-2022; however, this trend did not persist in 2022-2023. While interannual variability exists, our results generally suggest that long-term NT may not increase N2O emissions, hence its adoption could enhance its broader soil health and climate benefits via soil carbon sequestration. Whereas managing legume cover crop residues in N-fertilized systems is critical to mitigate N2O emissions.
"

notes <- "
	Daily N2O flux (g N/ha/day) converted to flux_N2O (mg N2O/m2/h, * (44/28) / 240); daily CO2 flux (kg C/ha/day) converted to flux_CO2 (mg C/m2/h, * 100 / 24).
	Volumetric soil moisture (%, 0-20 cm) converted to soil_VWC (cm3/cm3); soil_temp (0-20 cm) and soil_POXC (0-10 cm) included.
	Zero soil_NH4 and soil_NO3 values are genuine below-detection-limit readings.
	Yield, yield_moisture, yield_part, planting_date, harvest_date, P/K_fertilizer, and irrigated are not reported in this GHG flux dataset.
"

	uri <- "doi:10.5061/dryad.0vt4b8h75"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=NA,
		data_organization = "UTK", 
		publication = "doi:10.1002/agj2.21661",
		project = NA,
		carob_date = "2026-07-06",
		design = "split-split plot",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;land_prep_method;cover_crop",
		response_vars = "flux_N2O;flux_CO2;soil_NH4;soil_NO3;soil_POXC",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,	
		carob_effort = 1
	)
	

	f1 <- ff[basename(ff) == "Dhaliwal_et_al_2024_AGRONJ.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="N2O+CO2+VWC+temp", na= "NA")
	r2 <- carobiner::read.excel(f1, sheet="Soil biogeochemical", na= "NA")
	
	### process
	
	d1 <- data.frame(
		N_fertilizer = ifelse(grepl("67", r1$`N rate`), 67, 0),
		cover_crop = ifelse(grepl("HV", r1$`Cover crop`), "vetch", "none"),
		land_prep_method = ifelse(grepl("CT", r1$Tillage), "conventional", "none"),
		rep = as.integer(gsub("R", "", r1$Replications)),
		flux_N2O = as.numeric(r1$`N2O flux`) * (44 / 28) / 240, # g N/ha/day -> mg N2O/m2/h
		flux_CO2 = as.numeric(r1$`CO2 flux`) * 100 / 24, # kg C/ha/day -> mg C/m2/h
		soil_VWC = as.numeric(r1$`Volumetric soil moisture`) / 100, # % -> cm3/cm3 (0-20 cm)
		soil_temp = as.numeric(r1$`Soil temperature`), # deg C (0-20 cm)
		date = as.character(r1$`Sampling date`)
	)
	
	#####
	d2 <- data.frame(
		N_fertilizer = ifelse(grepl("67", r2$`N rate`), 67, 0),
		cover_crop = ifelse(grepl("HV", r2$`Cover crop`), "vetch", "none"),
		land_prep_method = ifelse(grepl("CT", r2$Tillage), "conventional", "none"),
		rep = as.integer(gsub("R", "", r2$Replications)),
		soil_NH4 = r2$`Soil NH4+`,
		soil_NO3 = r2$`Soil NO3-`,
		soil_POXC = r2$POXC,
		depth_top = 0,
		depth_bottom = 10,
		date = as.character(r2$`Sampling date`)
	)
	
	d <- merge(d1, d2, by = intersect(names(d1), names(d2)), all = TRUE)
	
	d$crop <- "cotton"
	d$country <- "United States"
	d$location <- "West Tennessee Research and Education Center"
	d$longitude <- -88.85 # from paper
	d$latitude <- 35.63
	d$trial_id <- ifelse(d$date < "2022-11-01", "WTREC_2021-2022", "WTREC_2022-2023")
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- TRUE # from paper
	
	carobiner::write_files(path, meta, d, notes=notes)
}

