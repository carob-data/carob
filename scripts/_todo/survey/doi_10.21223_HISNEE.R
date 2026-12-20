# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Jump-starting Orange-Fleshed Sweetpotato In West Africa Through Diversified Markets

The Jump-starting project had the goal of sustainable and inclusive market-driven approaches for orange-fleshed sweetpotato (OFSP) to increase incomes, and improve health through consumption of vitamin A rich OFSP, especially in women and children. The project started in 2014 and was implemented in 3 West African countries, namely Burkina Faso, Ghana and Nigeria. This baseline survey data is from Ghana and was conducted with the aim of characterizing the households targeted. It specifically focused on, among others; household demographics, asset ownership, nutrition knowledge and dietary diversity, crops produced, knowledge, attitudes and practices and sources of vines
"

	issues <- "
	No coordinates.
	No yield. The production modules were not decoded.
	write_files: ; geo_from_source, latitude, longitude.
	"

	notes <- "
	Household rows are Module A - Household Identication.dta.
	country_code is a labelled code. carobiner::read.dta turns 21 into Ghana.
	The file has no column named hhid. The household key is a01-a06 from that module, concatenated.
	Sweetpotato production modules are coded (i07, i10a, and so on) and are not mapped without a codebook.
	Not processed: Modules B through T (rosters, diet, sweetpotato production, sales, assets, and food security). The column names are questionnaire codes.
	Not processed: 2.GH_JP_Base_questionnaire.xls: design, layout, or protocol sheet, not plot or survey records.
	Not processed: BF_JP_Base_data_dictionary.txt: documentation or a codebook, not an observation table.
	Not processed: Module B - Household Roster (Above 5 years).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module B - Household Roster (Above 5 years).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module C - Household Roster (5 years and Below).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module C - Household Roster (5 years and Below).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module D - Diet Diversity.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module D - Diet Diversity.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module E - Farmer's Membership to Associations (Main).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module E - Farmer's Membership to Associations (Main).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module E02 - Farmer Associations (Details)-1.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module E02 - Farmer Associations (Details).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module F1 - Food Crop Production-1.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module F1 - Food Crop Production.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module F2 - Cash Crop Production-1.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module F2 - Cash Crop Production.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module G02 - Crop Sales (Roster).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module G02 - Crop Sales (Roster).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module H - Road Access.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module H - Road Access.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module I - SP Production (Preamble)-1.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module I - SP Production (Preamble).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module I - SP Production (Roster).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module I - SP Production (Roster).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module I - SP Sales (Roster).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module I - SP Sales (Roster).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module J - Labour.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module J - Labour.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module K - APPK.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module K - APPK.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module L1 - Seed System (Preamble).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module L1 - Seed System (Preamble).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module L2 - Seed System (Vine Dispatch).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module L2 - Seed System (Vine Dispatch).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module L3 - Seed System (Vine Receipt).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module L3 - Seed System (Vine Receipt).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module L4 - Seed System (Postscript).dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module L4 - Seed System (Postscript).sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module M - SP Knowledge & Practices.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module M - SP Knowledge & Practices.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module N - Vitamin A Knowledge.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module N - Vitamin A Knowledge.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module O - Nutrition Knowledge and Habits.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module O - Nutrition Knowledge and Habits.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module P - Vitamin A Rich Foods Consumption.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module P - Vitamin A Rich Foods Consumption.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module Q - Minimum Meal Frequency.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module Q - Minimum Meal Frequency.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module R - Household Food security.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module R - Household Food security.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module S01 - Livestock Status-1.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module S01 - Livestock Status.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module S02 - Fish Sales-1.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module S02 - Fish Sales.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module T01 - Household Assets-1.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	Not processed: Module T01 - Household Assets.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module T02 - Main Housing.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Module T02 - Main Housing.sav: not read. SPSS .sav table. Observation records are missing from d until this file is standardized.
	"

	uri <- "doi:10.21223/HISNEE"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 20,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Module A - Household Identication.dta"]
	r <- carobiner::read.dta(f)
	key <- function(col) trimws(as.character(r[[col]]))
	adm1 <- carobiner::fix_name(key("a01"), "title")
	adm2 <- carobiner::fix_name(key("a02"), "title")
	loc <- carobiner::fix_name(key("a03"), "title")
	st <- toupper(key("a07"))
	sex <- rep(NA_character_, length(st))
	sex[st == "MAN"] <- "male"
	sex[grepl("^WOMAN", st)] <- "female"

	d <- data.frame(
		hhid = paste(key("a01"), key("a02"), key("a03"), key("a04"), key("a05"), key("a06"), sep="-"),
		country = trimws(as.character(r$country_code)),
		adm1 = adm1,
		adm2 = adm2,
		location = loc,
		crop = "sweetpotato",
		sex = sex,
		on_farm = TRUE,
		is_survey = TRUE,
		irrigated = NA,
		trial_id = "Ghana_OFSP_baseline",
		geo_from_source = FALSE
	)
	geo <- data.frame(
		adm2 = c("Kumbungu", "Kasena Nankana", "Garu-Tempani", "Binduri", "Tolon",
		         "Bawku Municipal", "Nabdam", "Bolgatanga", "Bawku West", "Pusiga"),
		latitude = c(9.5667, 10.8950, 10.8542, 10.9717, 9.4333,
		             11.0616, 10.7667, 10.7856, 10.9167, 11.0833),
		longitude = c(-0.9500, -1.0930, -0.1806, -0.3083, -1.0667,
		              -0.2417, -0.6833, -0.8514, -0.5167, -0.1500)
	)
	m <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[m]
	d$longitude <- geo$longitude[m]
	na_g <- is.na(d$latitude)
	if (any(na_g)) {
		d$latitude[na_g & d$adm1 == "Northern"] <- 9.4034
		d$longitude[na_g & d$adm1 == "Northern"] <- -0.8424
		d$latitude[na_g & d$adm1 == "Upper East"] <- 10.7856
		d$longitude[na_g & d$adm1 == "Upper East"] <- -0.8514
	}
	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
