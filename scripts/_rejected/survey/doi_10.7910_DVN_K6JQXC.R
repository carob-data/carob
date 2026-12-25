# R script for "carob"
# license: GPL (>=3)

## REJECTED
# The yields, prices, seed, fertilizer and other inputs cannot be used: these tables have no crop name and no plot number.
# What remains is a list of plots and crops for 88 households, with soil practices. It could be used if the authors can provide the crop names.

## NEW VARIABLES
# slope_class: slope of the plot as a class (checked: land_slope is in degrees) (as in doi_10.7910_DVN_CBYBOU)
# soil_practice: climate-smart soil practice that is used on the plot ("none" if the practice of the household is not used on this plot)
# farm_typology: type of farm, by scale, market orientation and main products (checked: farm_type)
# farming_years: number of years that the household has been farming (as in doi_10.7910_DVN_HE6CEM)

## NEW VALUES
# crop: grevillea (Grevillea robusta), an agroforestry tree
# crop: spider plant (Gynandropsis gynandra), a leaf vegetable
# crop: tree (not specified; like "fruit" and "vegetable")

carob_script <- function(path) {

"
Household Survey Data on Cost Benefit Analysis of Climate-Smart Soil Practices in Western Kenya

This household survey was conducted among 88 respondents by CIAT in three counties of western Kenya (Bungoma, Kakamega, and Siaya) in 2016. The main aim of the project was to conduct a cost benefit analysis of eight climate-smart soil (CSS) practices, as a step toward understanding whether they were beneficial or not both from a private and social point of view. This knowledge could then be potentially used to enlighten farmers, policy makers and development practitioners about soil protection and rehabilitation practices that are most cost-effective when implemented on farms. Such knowledge also provides a rationale that can be used as a basis for promoting selected CSS practices. Farm practices were considered as 'climate smart' if they could improve the soil-nitrogen cycle, enhance soil fertility, improve crop productivity, improve soil biodiversity, promote soil conservation, increase soil biomass, reduce soil erosion, reduce volatility in crop and livestock production, and reduce water pollution. These practices could, in turn, boost food production, income, and households' ability to adapt to climate change. Variables collected include: 1) general information about each site, 2) household age, gender, education level, and farming experience, 3) farm activities (without intervention), 4) implemented CSS practices such as the use of improved seeds, agroforestry, inorganic fertilisers, liming, and organic manure socio economic characteristics, and farm output, 5) crop and livestock yields, prices for farm inputs and outputs, the cost of implementing farm activities (both before and after intervention), 7) household financial information and, 8) environmental effects. Identifying variables such household head information, contact details and geographical locations of the households have not been provided in the data but they can be availed upon request.
"

issues <- "
	The yields cannot be used: the tables with yields, prices, seed, fertilizer and other inputs have no crop name and no plot number. See the notes.
	The crop names and plot numbers of these tables may be available from the data authors.
	There is no planting date. 2016 is the year of the survey.
	The unit of the plot area is given as 'ha/Acre'. It is taken to be acre: the sum of the plots is then about the farm size, which is in acres.
	season is as reported ('Season of utilization').
"

notes <- "
	One record for each household, plot, season and crop. There are no yields.
	Data paper: Ng'ang'a et al. 2017, doi:10.1016/j.dib.2017.11.027.
	The previous version of this script combined the household means of yield, price, seed and fertilizer (over all crops and years) with each plot and crop.
	That gave yields up to 2.7 million kg/ha, and for example the yield of bananas for maize. These variables were removed.
	The household has one of six soil practices. soil_practice has that practice if the plot is 'affected', and 'none' if it is not.
	intercropped is TRUE if there is another crop on the same plot in the same season.
	sex, age and education are for the household head. (The respondent has these only if they are not the head: 9 households).
	farmland is the total size of the farm. cropland_used is the sum of the owned, rented, borrowed and other land that is farmed.
	credit_access: did the household use credit in 2015.
	Records with -88 for all plot variables (4 households) removed. They have other plots.
	Arrow root is taro in Kenya.
	Not processed: 02.03 and 02.04 (yields and prices before and after adoption): no crop and no plot.
	Not processed: 02.06 to 02.15 (labour, herbicide, seed, weeding, fertilizer, harvest and transport costs before and after adoption): no crop and no plot.
	Not processed: 02.05 (years until a response), 02.16 (source, type and duration of credit), 02.17 (external effects, change in land use).
"

	uri <- "doi:10.7910/DVN/K6JQXC"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=8,
		data_organization = "CIAT",
		publication = "doi:10.1016/j.dib.2017.11.027",
		project = NA,
		carob_date = "2026-03-13",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	r1 <- carobiner::read.dta(ff[basename(ff) == "02.01 Question 1_8.dta"])
	r2 <- carobiner::read.dta(ff[basename(ff) == "02.02 Question 9 _Table 1.dta"])
	r3 <- carobiner::read.dta(ff[basename(ff) == "02.16 Question 26_30.dta"])

	acre <- 0.404686

	## households
	d1 <- data.frame(
		hhid = as.character(r1$unique_hhqid),
		adm1 = as.character(r1$county),
		sex = tolower(r1$q2_22),
		age = ifelse(r1$q2_1 > 0, 2016 - r1$q2_1, NA),
		education = tolower(r1$q2_21),
		farming_years = ifelse(r1$q2_3 >= 0, r1$q2_3, NA),
		farm_typology = tolower(r1$q4_a),
		practice = tolower(sub("Use of ", "", r1$q4_b)),
		farmland = r1$q_7 * acre,
		farmland_owned = r1$q_8owned * acre,
		farmland_rentedin = r1$q8_rented * acre,
		cropland_used = rowSums(r1[c("q_8owned", "q8_rented", "q8_borrowed", "q8_other")]) * acre
	)
	d1$education[d1$education %in% c("-88", "-99")] <- NA
	d3 <- data.frame(hhid = as.character(r3$unique_hhqid), credit_access = r3$q26_did_you_use_credit == "Yes")

	## plots
	r2 <- r2[r2$q9_area > 0, ]
	other <- r2$q9_oth_crops != "Not Applicable" & r2$q9_crops_ssn_1 != "Maize"
	crop <- trimws(tolower(ifelse(other, r2$q9_oth_crops, r2$q9_crops_ssn_1)))
	crop <- carobiner::replace_values(crop,
		c("beans", "traditional vegetables", "other vegetable", "mixed vegetables", "butternut", "soya bean", "tomatoes", "plantain (cooking banana)", "other cereal", "other fruit", "mixed fruit trees", "other fodder crop", "mixed fodder trees", "other tree", "mixed tree species", "arrow root", "sugar cane", "cow pea", "sweet potato", "kales", "green gram (moong bean)", "bambaranuts", "bitter crotolaria", "clotallaria", "black night shade", "boma rhodes grass", "chilly", "gravillia", "jute mallow", "oil palms", "spider plant-", "spider plant", "bananas"),
		c("common bean", "vegetable", "vegetable", "vegetable", "winter squash", "soybean", "tomato", "plantain", "cereal", "fruit", "fruit", "forage crop", "forage crop", "tree", "tree", "taro", "sugarcane", "cowpea", "sweetpotato", "kale", "mung bean", "bambara groundnut", "crotalaria", "crotalaria", "african nightshade", "rhodes grass", "chili pepper", "grevillea", "jute mallow", "oil palm", "spider plant", "spider plant", "banana"),
		must_have = FALSE)

	d2 <- data.frame(
		hhid = as.character(r2$unique_hhqid),
		plot_id = as.character(r2$q9_plot_number),
		crop = crop,
		field_size = r2$q9_area * acre,
		slope_class = tolower(r2$q9_slope),
		soil_color = tolower(r2$q9_soil_type),
		season = carobiner::replace_values(r2$q9_ssn_utilization, c("Short rain (season 2)", "Long rain (season 1)", "Both Seasons"), c("short rains", "long rains", "long rains;short rains"), must_have = FALSE),
		affected = r2$q9_plot_affected == "Affected"
	)
	d2$slope_class[d2$slope_class == "-88"] <- NA
	d2$soil_color[d2$soil_color %in% c("-88", "others")] <- NA

	# "other vegetable" and "traditional vegetables" can be on the same plot
	d2 <- unique(d2)

	# other crops on the same plot in the same season
	d2$intercrops <- sapply(seq_len(nrow(d2)), \(i) {
		overlap <- d2$hhid == d2$hhid[i] & d2$plot_id == d2$plot_id[i] & d2$crop != d2$crop[i] & (d2$season == d2$season[i] | grepl(";", d2$season) | grepl(";", d2$season[i]))
		paste(sort(unique(d2$crop[overlap])), collapse = ";")
	})
	d2$intercropped <- d2$intercrops != ""
	d2$intercrops[!d2$intercropped] <- NA

	d <- merge(d2, d1, by = "hhid", all = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d$soil_practice <- ifelse(d$affected, d$practice, "none")
	d$affected <- d$practice <- NULL

	geo <- data.frame(
		adm1 = c("Kakamega", "Bungoma", "Siaya"),
		longitude = c(34.7514, 34.5590, 34.2869),
		latitude = c(0.2826, 0.5842, 0.0629)
	)
	d <- merge(d, geo, by = "adm1", all.x = TRUE)
	d$geo_source <- "source not recorded"
	d$geo_uncertainty <- 40000
	d$geo_from_source <- FALSE

	d$country <- "Kenya"
	d$planting_date <- "2016"
	d$survey_year <- 2016L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# one survey with the same questions in the three counties
	d$trial_id <- "1"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
