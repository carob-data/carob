# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# planting_method: flat, mounds, ridges

carob_script <- function(path) {

"
Dataset for: MAMA SASHA Cross-sectional Endline Household Survey

A step toward improving the supply of nutrient-rich foods in sub-Saharan Africa (SSA) was the Sweetpotato Action for Security and Health in Africa (SASHA), a five-year action research project led by the International Potato Centre (known by its Spanish acronym, CIP) designed to improve the food security and livelihoods of poor families by addressing the bottlenecks preventing the full exploitation of sweetpotato’s potential.  The agriculture-health linkages proof-of-concept project in Western Province of Kenya, known as Mama SASHA, was one of the SASHA’s proof-of-concept projects. It was implemented in partnership with PATH, a leading non-governmental international organization in health, the Kenyan Agricultural Research Institute (KARI), local agriculture and health government stakeholders in Western Province, and two local implementing NGO agriculture partners, i.e. the Community Research in Environment and Development Initiatives (CREADIS) and the Appropriate Rural Development Agriculture Programme (ARDAP). 

The Mama SASHA project was set in Bungoma and Busia counties in Kenya’s Western Province. The overall project goal was to improve the health status of pregnant women and the nutritional status of children up to two years through an integrated OFSP and health service-delivery strategy. The specific objectives included:

1. To understand the costs and benefits of linking an integrated OFSP-focused agricultural-nutritional intervention to a health service-delivery system serving pregnant women, and to delineate the intensity of nutrition intervention required to achieve impact on newborns as well as their mothers.

2. To strengthen aspects of existing information, education, and communication materials and methods for supporting sustainable OFSP production and consumption at both the health facility and community levels; i.e. to improve the knowledge and practices of health workers, agricultural extension agents, and community members on OFSP and vitamin A rich foods. 

3. To improve the evidence base on impacts (on sweetpotato production, nutrition, women and child health status, and use of health services) and on sustainability of a delivery system for high-yielding OFSP through community- and facility-based health services, in conjunction with agricultural partners.

A quasi-experimental evaluation design measured the effectiveness of the Mama SASHA project between households and individuals in the intervention and control communities. Project activities were implemented in four intervention and four control health facilities / dispensaries in Bungoma and Busia counties in Western Kenya.   Each facility served approximately 10-15 villages. Communities were approximately 30-50 km apart. The four intervention sites receive the full range of nutrition education and communication, outreach, and health services, along with the vouchers. Mama SASHA was integrated into USAID/Kenya AIDS, Population and Health Integrated Assistance Program (APHIA II; then APHIA Plus), which was responsible for improving health services for pregnant women and mother-child pairs across the province. Thus, the four control group facilities offered the standard APHIAplus training and sensitization on Infant and Young Child Nutrition services, but without the pregnant women’s groups, vouchers, or support for the production of OFSP. The two Kenyan agricultural NGOs, ARDAP and CREADIS, each supported the communities affiliated with two health facilities.

Two evaluation methods measured the program benefits over the course of the project. The first was through a two-round cross-sectional household survey of pregnant women and mother-child (under 2 years of age) pairs conducted in four intervention and four control areas. The second was a complementary nested longitudinal cohort study on an initial sub-set of 505 pregnant women and their subsequent offspring in intervention and comparison communities. This dataset focuses on the cross-sectional endline survey’s mother-child pairs at endline.  The endline household survey was designed and implemented from March to May 2014 by CIP, PATH, Emory University, the University of Washington, and the University of Toronto, following the 31 months of implementation (from April 2011 through December 2013). Additional evaluation components summarized in this report include operations research (OR) to assess the acceptability and feasibility of the Mama SASHA project during the pilot phase in 2010 and again during implementation of the project and a cost study was conducted alongside project monitoring and evaluation in order to assess the affordability and sustainability of an integrated agriculture and health project.  The databases for these additional components will be provided in a separate metadata file.

Methods: Study Site: The cross-sectional endline survey was conducted in from March 2014 through May 2014 in Bungoma and Busia counties of western Kenya. The study sites consist of sub-counties in the Busia and Bungoma counties that were not already participating in the CIP DONATA project, a related agricultural project that promoted OFSP agriculture production in Western Kenya.  

Target Populations: The study targeted three populations, i.e. pregnant women, children aged 6-23 months and their mothers/caregivers. 

Inclusion criteria: Eligible participants included females 17-45 years of age, residing in the study villages and who are either the biological mother or primary caretaker of a child 6-23 months or who have a confirmed pregnancy (i.e. by health worker).

Exclusion criteria: women who are younger than 17 or older than 45 years of age and who are not in their first or second trimester of pregnancy or the primary caretaker of a child 6-23 months of age are not eligible. 

Sample size:  The sample size calculation was made to allow for comparison of proportions of VAD among children 6-23 months within intervention and control (i.e. endline versus baseline) and comparisons across intervention and control at the endline survey.  The sample size of 1,090 mother-child pairs per provided 90% power to detect a statistically significant 31% decrease in VAD prevalence in the intervention group children compared to the control group given a baseline VAD prevalence of 18.2%.  For pregnant women interviews, we estimated that we would require 85 pregnant women per intervention and control to observe significant increases in consumption of vitamin A rich food frequency score.


The survey included interview modules for household characteristics, household food security and dietary diversity, nutrition and health knowledge, attitudes and practices, agriculture and project exposure and uptake.  In addition, weight and height were collected for both children and their mothers.  Dried blood spot samples were obtained from the children to determine levels of retinol binding protein (an indicator of vitamin A status) and degree of inflammation (C-Reactive protein).
"

	issues <- "
	The survey has no yields that can be used. See notes.
	The area of the plot is an estimate by the farmer.
"

	notes <- "
	Household survey from March to May 2014, at the end of the project. One record for each sweetpotato plot.
	Households without a sweetpotato plot are not included.
	The sample is not the same as in the baseline survey (doi:10.21223/P3/VSEUG6). The same hhid is not the same household.
	treatment is the type of village: with the Mama SASHA project (intervention) or without (control).
	The harvest date is the first month with a major harvest, or a minor harvest if there was none, from April 2013 to March 2014.
	percentage_sold is the middle of a class (e.g. 17 for 10-24%), for all sweetpotato of the household in 2013.
	planting_method and hired_labour are for all sweetpotato of the household.
	Sex, age and education are of the head of the household.
	field_size was computed by the authors. Two plots of 40 and 81 ha are NA (probably another unit).
	The coordinates are for the district.
	MISSING: planting dates, varieties, fertilizer use.
	NOT PROCESSED: harvests. They were asked as the frequency and amount in months with a minor or major harvest, mostly in local units. This does not give reliable yields (they are 2 to 3 t/ha, and 24 t/ha in the same way for the baseline survey).
	NOT PROCESSED: harvest of the three most productive crops (without area), vine exchange, knowledge, health, diets, and assets other than livestock.
"

	uri <- "doi:10.21223/P3/M3ZMKR"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = "Mama SASHA",
		design = "quasi-experimental",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		related_to = "doi:10.21223/P3/VSEUG6",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	fhh <- ff[basename(ff) == "MAMA_SASHA_end_pg1_hh_id.dta"]
	fmem <- ff[basename(ff) == "MAMA_SASHA_end_pg2_adult_demog.dta"]
	fkid <- ff[basename(ff) == "MAMA_SASHA_end_pg3A_child_demog.dta"]
	fland <- ff[basename(ff) == "MAMA_SASHA_end_pg12_crop_production.dta"]
	fprac <- ff[basename(ff) == "MAMA_SASHA_end_pg13_sp_sales_01.dta"]
	fplot <- ff[basename(ff) == "MAMA_SASHA_end_pg13_sp_sales_02.dta"]
	fass <- ff[basename(ff) == "MAMA_SASHA_end_pg21_assets.dta"]

	rhh <- haven::read_dta(fhh)
	rmem <- haven::read_dta(fmem)
	rkid <- haven::read_dta(fkid)
	rland <- haven::read_dta(fland)
	rprac <- haven::read_dta(fprac)
	rplot <- haven::read_dta(fplot)
	rass <- haven::read_dta(fass)

	crops <- data.frame(
		code = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 15, 16, 17, 20, 22, 28, 44, 50, 62, 71, 77, 85, 92, 93),
		crop = c("maize", "rice", "sorghum", "cassava", "sweetpotato", "common bean", "groundnut", "banana", "sweetpotato", "potato", "tobacco", "chili pepper", "chili pepper", "sunflower", "sesame", "sugarcane", "cowpea", "vegetable", "tomato", "cowpea", "pea", "soybean", "millet", "kale", "taro", "yam", "vegetable")
	)

	# April to March
	hv <- as.matrix(sapply(rplot[paste0("j17_", c(4:12, 1:3))], as.numeric))
	first <- apply(hv, 1, function(x) c(which(x == 2), which(x == 1))[1])
	color <- cbind(ifelse(rplot$j12 == 1, "orange", NA), ifelse(rplot$j10 == 1, "white", NA), ifelse(rplot$j11 == 1, "yellow", NA))
	d <- data.frame(
		hhid = as.character(rplot$hh_id),
		plot_id = as.character(rplot$jo6),
		crop = "sweetpotato",
		field_size = as.numeric(rplot$plot_area_ha),
		flesh_color = apply(color, 1, function(x) paste(x[!is.na(x)], collapse=";")),
		landscape_position = c("homestead", "upland", "lowland")[rplot$j07],
		intercrops = ifelse(rplot$j14 == 0, "none", crops$crop[match(rplot$j15, crops$code)]),
		harvest_date = c(sprintf("2013-%02d", 4:12), sprintf("2014-%02d", 1:3))[first]
	)
	d$field_size[which(d$field_size > 20)] <- NA
	d$intercrops[which(d$intercrops == "sweetpotato")] <- NA
	d$flesh_color[d$flesh_color == ""] <- NA

	i <- match(d$hhid, rprac$hh_id)
	pm <- cbind(ifelse(rprac$j05c == 1, "flat", NA), ifelse(rprac$j05b == 1, "mounds", NA), ifelse(rprac$j05a == 1, "ridges", NA))
	pm <- apply(pm, 1, function(x) paste(x[!is.na(x)], collapse=";"))
	pm[pm == ""] <- NA
	d$planting_method <- pm[i]
	d$hired_labour <- c(FALSE, TRUE)[match(rprac$j03b, 0:1)][i]
	d$percentage_sold <- c(0, 5, 17, 37, 50, 62, 87, 100)[match(rprac$j23, 1:8)][i]

	i <- match(d$hhid, rland$hh_id)
	d$cropland_used <- as.numeric(rland$tot_area)[i]
	d$cropland_used[which(d$cropland_used < 0.01 | d$cropland_used > 20)] <- NA
	n <- rland$i01a + rland$i01b
	n[rland$i01a < 0 | rland$i01b < 0 | n > 100] <- NA
	d$n_fields <- as.integer(n)[i]

	head <- rmem[rmem$rshead == 1, ]
	i <- match(d$hhid, head$hh_id)
	d$sex <- c("female", "male")[match(head$sex, 0:1)][i]
	d$age <- 2014 - as.numeric(head$yrborn)[i]
	d$age[which(d$age < 12 | d$age > 110)] <- NA
	edu <- as.numeric(head$educ)
	edu[edu == 20] <- 0
	d$education <- as.character(cut(edu, c(-1, 0, 7, 8, 11, 13, 19), c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "tertiary")))[i]
	n <- table(c(as.character(rmem$hh_id), as.character(rkid$hh_id)))
	d$hh_size <- as.numeric(n[d$hhid])

	i <- match(d$hhid, rhh$hh_id)
	d$treatment <- ifelse(rhh$a06b == 1, "intervention", "control")[i]
	d$country <- "Kenya"
	d$adm2 <- carobiner::fix_name(as.character(rhh$a01a), "title")[i]
	d$adm1 <- ifelse(d$adm2 == "Bunyala", "Busia", "Bungoma")
	d$adm3 <- carobiner::fix_name(as.character(rhh$a03a), "title")[i]
	d$location <- carobiner::fix_name(as.character(rhh$a05a), "title")[i]
	d$elevation <- as.numeric(rhh$a18)[i]
	d$elevation[which(d$elevation < 0)] <- NA
	d$interview_date <- sprintf("%04d-%02d-%02d", as.integer(rhh$a19c), as.integer(rhh$a19b), as.integer(rhh$a19a))[i]

	geo <- data.frame(
		adm2 = c("Bungoma East", "Bungoma North", "Bunyala", "Kimilili"),
		latitude = c(0.6000, 0.7833, 0.1000, 0.7833),
		longitude = c(34.7333, 34.8833, 34.0333, 34.7167)
	)
	i <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[i]
	d$longitude <- geo$longitude[i]
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"

	d$trial_id <- "Mama SASHA endline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	animals <- c("cattle", "sheep", "goat", "chicken")
	long <- data.frame(
		hhid = rep(as.character(rass$hh_id), 4),
		animal = rep(animals, each=nrow(rass)),
		heads = as.numeric(unlist(rass[paste0("m02_", 34:37)]))
	)
	long <- long[which(long$heads >= 0 & long$hhid %in% d$hhid), ]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
