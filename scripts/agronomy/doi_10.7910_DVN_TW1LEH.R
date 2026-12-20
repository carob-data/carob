# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluating Fertilizer Recommendations with Farmers

The Africa RISING program adopts the mother-baby trial approach to test, validate and disseminate research results. Under this approach farmers have been exposed to the technologies tested and validated on-farm (mother trials). Thereafter, farmers are given the opportunity to experiment technology they chose on their farms (baby trials) after a training. In this context, ICRAF and partners developed fertilizer recommendations (30 kg P/ha and 60 kg N/ha) for maize in semi-arid Tanzania during the 2013 and 2014 growing seasons. Farmers were involved to test these rates widely in their fields (as baby plots) when integrated with improve maize varieties and different types of fertilizers.  Fertilizer tested were Minjingu and Yara Mila Cereals fertilizers and maize varieties were Staha, Kilima, SEED Co and a local variety known as Gunzi Jekundu. The work started with training farmers on promising fertilizer technologies and good agronomic practices (GAP) during the beginning of the 2015 (293 farmers) and 2016 seasons (682 farmers). About 605 farmers (55% Male and 45% Female) who attended training in 2016 established baby trials to validate fertilizer-maize variety technologies. Each baby farmers had a max of four plots assessing performance of improved maize variety and local variety with and without Minjingu (Nafaka Plus for basal application at planting and Minjingu top dressing) or Yara Mila Cereal fertilizers. Yara Mila Cereal was used for a basal and top dressing applications as per guideline printed in the fertilizer bag and from the company's agronomist.This data study contains data produced from these trials.  About the project  Project title: Intensification of Maize-Legume Based Systems in the Semi-Arid Areas of Tanzania to Increase Farm Productivity and Improve Farming Natural Resource Base  Project abstract  The aim of the Africa RISING project in Kongwa and Kiteto Districts, Tanzania is to provide a scientific basis for sustainably intensifying agricultural production in semi-arid areas of central Tanzania. The project activities are falls under 4 thematic areas that address three critical elements of sustainable intensification (SI), i.e. genetic, ecological and socio-economic intensification technologies. The scope of activities being implemented include: packaging of new legume and cereal varieties with over 120% yield advantage, packaging and validation of integrated productivity enhancing technologies for cereals, legumes, legume trees and soil health technologies, food safety primarily to reduce aflatoxin contamination and integration of livestock into the cropping systems. The innovation platform is used to set R4D priority in the action sites.  The project team is comprised of national partners (e.g. ARI-Hombolo, District Agricultural Officers, SUA and UDOM) and CG Partners (CIMMYT and ICRAF) under the leadership of ICRISAT.  Project website:    http://africa-rising.net/where-we-work/west-africa/  Project start date: 2012-05-01  Project end date : 2016-09-30
"

issues <- "
	Application amounts for NAFAKA+ and YARA fertilizers are missing, so product nutrient percentages are not used as rates.
"

notes <- "
	Village coordinates assigned from offline lookup (geo_from_source = FALSE).
	Missing: harvest_date, yield_moisture (not reported in source file).
"

	uri <- "doi:10.7910/DVN/TW1LEH"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "ICRAF; SUA",
		publication = NA,
		project = "Africa RISING",
		carob_effort = NA,
		carob_date = "2025-11-12",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "treatment;fertilizer_used;variety",
		response_vars = "yield", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100	
	)
	

	f <- ff[basename(ff) == "001_kkMaizeYieldBabyTrialData.csv"]
	r <- read.csv(f)

	#### process 
	
	d <- data.frame(
		location = r$Village,
		trial_id = r$FarmerID,
		treatment = trimws(r$Treatment_Fertilizer.Type),
		farmer_gender = r$Gender,
		variety = r$Treatment_Seed.type,
		yield = r$Yield..t.ha.*1000,
		crop = "maize",
		planting_date = "2016",
		country = "Tanzania",
		on_farm = TRUE, 
		is_survey = FALSE, 
		yield_part = "grain", 
		yield_isfresh = NA, # Yield..t.ha. does not say fresh or dry
		irrigated = NA, 
		geo_from_source = FALSE,
		fertilizer_used = trimws(r$Treatment_Fertilizer.Type) != "Control",
		fertilizer_type = ifelse(trimws(r$Treatment_Fertilizer.Type) == "Control", "none", "NPK"),
		## Application amounts for NAFAKA+ and YARA are not in the file. Control is zero.
		N_fertilizer = ifelse(grepl("YARA|NAFAKA\\+", r$Treatment_Fertilizer.Type), NA_real_, 0),
		P_fertilizer = ifelse(grepl("YARA|NAFAKA\\+", r$Treatment_Fertilizer.Type), NA_real_, 0),
		K_fertilizer = ifelse(grepl("YARA|NAFAKA\\+", r$Treatment_Fertilizer.Type), NA_real_, 0),
		S_fertilizer = ifelse(grepl("YARA|NAFAKA\\+", r$Treatment_Fertilizer.Type), NA_real_, 0)
		
	)

	### Adding fertilizer 
	geo <- data.frame(
	   location = c("Mlali", "Molet", "Njoro"),
	   longitude = c(36.7505, 34.888, 36.454),
	   latitude = c(-6.2817, -6.368, -5.253)
	)
	
	d <- merge(d, geo, by="location", all.x = TRUE)
	
	
carobiner::write_files(path, meta, d, issues=issues, notes=notes)

}

