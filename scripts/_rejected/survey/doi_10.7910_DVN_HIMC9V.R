# R script for "carob"
# license: GPL (>=3)

## REJECTED
# There are no yields, crop areas or inputs. Harvests are in days of food, or in kg without an area.
# What remains is a list of the crops grown with contour bunds by 45 households, and who controls the income.

## NEW VARIABLES
# farmland_class: farm size class (ha)
# crop_rank: importance of the crop in the field with contour bunds (1 is the most important)
# crop_income_control: person who controls the income from the crop
# crop_income_decision: person who decides how the income from the crop is used
# food_days: number of days that the harvest of the crop provided food for the household

carob_script <- function(path) {

"
Survey of Land and Water Management Practices Over Time on the Productivity and Economic Benefits of Cereal Crops

Land and water management practices like that of contour bunding, drip irrigation and shallow wells have been implemented by farmers over time in southern Mali. Farmers use these practices to improve yield performance and increase the household income. The impact of land and water management practices was evaluated on different crops (sorghum, millet, maize, groundnut and cotton) grown in two agro-ecologies of southern Mali. The data collected complete the data on environmental domain (field experiment from 2015 to 2017). That data were collected from the four established technology parks in Bougouni and Koutiala.
"

issues <- "
	There are no yields, crop areas or inputs in this survey.
	The code for sex is not in the codebook; 1 is male because all with a wife have code 1.
	Household size goes up to 90 persons (extended families).
	The codebook says 'production in days'; this was taken to be days of food for the household.
"

notes <- "
	Village codes start at 1 in each district; the Koutiala villages were assigned to Bougouni before.
	Farm size is a class (8 is more than 8 ha); the class number was used as hectares before.
	The crops are those grown in the field with contour bunds.
	Three empty rows at the end of the table were removed.
	NOT PROCESSED: harvest of cotton, groundnut and other crops (kg), because the area is not known.
	NOT PROCESSED: other crops, because these are not named.
	NOT PROCESSED: labour, costs and decisions for building and maintaining the contour bunds.
"

	uri <- "doi:10.7910/DVN/HIMC9V"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		# report with the questionnaire
		publication = "hdl:10568/101115",
		project = "Africa RISING",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "crop_rank;crop_income_control;food_days",
		carob_contributor = "Blessing Dzuda",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2026-05-25",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "ImpactofLandWaterMgmt_data.xlsx"]
	r <- carobiner::read.excel(f)
	r <- r[!is.na(r$Number), ]

	d1 <- data.frame(
		hhid = as.character(r$Number),
		country = "Mali",
		village = paste(r$District, r$village, sep="_"),
		is_survey = TRUE,
		on_farm = TRUE,
		# the questionnaire has "/11/2018" as interview date
		survey_year = 2018L,
		farmer_gender = c("male", "female")[r$Sex],
		age = r$ReelAge,
		education = c("none", "primary", "secondary", "tertiary")[r$Education],
		is_head = r$Posittion == 1,
		hh_size = r[["reelhousehold code"]],
		farmland_class = c("1-2", "2-3", "3-4", "4-5", "5-6", "6-7", "7-8", ">8")[r$Farmsize]
	)

	person <- c("head", "spouse", "joint", "family member")
	no_zero <- function(x) replace(x, x == 0, NA)

	d2 <- data.frame(
		hhid = as.character(r$Number),
		crop = "sorghum",
		crop_rank = r$Sorghumclass,
		crop_income_control = person[no_zero(r$SorghumConIncom)],
		crop_income_decision = person[no_zero(r[[36]])],
		food_days = no_zero(r[[42]])
	)
	d3 <- data.frame(
		hhid = as.character(r$Number),
		crop = "millet",
		crop_rank = r$Milletclass,
		crop_income_control = person[no_zero(r$MilletConIncom)],
		crop_income_decision = person[no_zero(r$MilledeciIcom)],
		food_days = no_zero(r$MilletConIcom)
	)
	d4 <- data.frame(
		hhid = as.character(r$Number),
		crop = "maize",
		crop_rank = r$Maizeclass,
		crop_income_control = person[no_zero(r$MaizeConIncom)],
		crop_income_decision = person[no_zero(r$MaizedecidIcom)],
		food_days = no_zero(r$MaizeConIcom)
	)
	d5 <- data.frame(
		hhid = as.character(r$Number),
		crop = "cotton",
		crop_rank = r$Cottonclass,
		crop_income_control = person[no_zero(r$CottonConIncom)],
		crop_income_decision = person[no_zero(r[["CottondecidIncom/kg"]])],
		food_days = NA
	)
	d6 <- data.frame(
		hhid = as.character(r$Number),
		crop = "groundnut",
		crop_rank = r$Groundnutclass,
		crop_income_control = person[no_zero(r$GroundnutConIcom)],
		crop_income_decision = person[no_zero(r$GroundnutdecidIcom)],
		food_days = NA
	)
	d2 <- rbind(d2, d3, d4, d5, d6)
	d2 <- d2[d2$crop_rank > 0, ]
	d <- merge(d1, d2, by="hhid", all.x=TRUE)

	overture <- "Overture Maps divisions 2026-12-16"
	geo <- data.frame(
		village = c("1_1", "1_2", "1_3", "1_4", "2_1", "2_2", "2_3", "2_4", "2_5"),
		adm1 = "Sikasso",
		adm2 = c(rep("Bougouni", 4), rep("Koutiala", 5)),
		location = c("Madina", "Flola", "Dieba", "Sibirila", "M'pessoba", "Nampossela", "Zanzoni", "Sirakele", "N'golonianasso"),
		longitude = c(-7.6803, -7.6426, -7.9308, -7.7701, -5.7207, -5.341, -5.567, -5.4772, -5.6821),
		latitude = c(11.3472, 11.4201, 11.5132, 11.4265, 12.6655, 12.3338, 12.6098, 12.5161, 12.4228),
		geo_uncertainty = 3000,
		geo_source = c(overture, "unknown", rep(overture, 7)),
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="village", all.x=TRUE)
	d$village <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
