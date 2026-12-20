# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plot_size_recorded_: crop_plot_size_r as recorded
# plot_unit_: crop_unit_r as recorded

carob_script <- function(path) {

"
Dataset for: GROWING Baseline Survey (2022/2023)

This dataset presents baseline data collected by GROWING, which is being implemented in Northern Ghana by the International Potato Centre (CIP) and CARE International. The baseline data was collected in November 2022 and February 2023. The primary purpose of the dataset is to establish pre-intervention reference conditions for the project's key intervention areas. The project was designed to implement integrated interventions, including agriculture, nutrition, women's empowerment, marketing, financial inclusion, agro-processing, and small livestock rearing. Therefore, the baseline questionnaire was developed with a focus on the project's key performance indicators (KPIs) drawn from this implementation sector. The main purpose of the baseline data collection was to establish pre-intervention conditions for project participants, serve as a benchmark for annual performance monitoring and a point of comparison for longitudinal impact assessment.
"

	issues <- "
	No coordinates and no yield in this crop-detail table.
	get_data warns that GROWING Baseline Data - nopii.rar could not be extracted (an archive entry is marked as a directory). The dta tables were already on disk.
	write_files: ; geo_from_source, latitude, longitude.
	write_files: unknown variables: plot_size_recorded_, plot_unit_.
	"

	notes <- "
	Crop rows are C02bs_m015_1_Crops_Details_Table_nopii.dta.
	Country Ghana is in the dataset description.
	Plot size is crop_plot_size_r with crop_unit_r. Hectares, acres (times 0.404685642), and square meters (divided by 10000) are stored as field_size. Other unit text is not converted.
	Variety is this_variety_name. The file does not name the crop species in these columns, so crop is not filled from the variety alone.
	Not processed: The other baseline modules (income, assets, revenue, and the pro-WEAI file).
	Not processed: GROWING ANTHROPOMETRY Questionnaire Dictionary.xlsx: documentation or a codebook, not an observation table.
	Not processed: C01bs_overview_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C02bs_agriculture_incomge_generating_activity_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C02bs_agriculture_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C02bs_household_assets_Table_clean_NoPII.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C02bs_m015_3_Crops_Revenue_Table_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C02bs_m019_11_Crops_Marketing_Challenges_Table_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C02bs_m04_04_SP_Production_Table_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C02bs_m19_1_Agric_Services_Table_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C02bs_m19_2_Post_Harvest_Services_Table_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C03bs_nutrition_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C04bs_empowered_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C04bs_pro_weai_clean_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C05bs_Attitudes towards gender equity_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: C06bs_Nutritional knowledge_nopii.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: GROWING Household Survey Questionnaire Dictionary.xlsx: documentation or a codebook, not an observation table.
	Not processed: GROWING Pro-WEAI Survey Questionnaire Dictionary.xlsx: documentation or a codebook, not an observation table.
	"

	uri <- "doi:10.21223/P3/P9TJCO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, ignore = "GROWING Baseline Data - nopii.rar")

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = "GROWING",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "field_size",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 30,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "C02bs_m015_1_Crops_Details_Table_nopii.dta"]
	r <- carobiner::read.dta(f)
	qty <- as.numeric(r$crop_plot_size_r)
	unit <- tolower(trimws(as.character(r$crop_unit_r)))
	ha <- rep(NA_real_, length(qty))
	ha[unit %in% c("hectare", "hectares", "ha")] <- qty[unit %in% c("hectare", "hectares", "ha")]
	ha[unit %in% c("acre", "acres")] <- qty[unit %in% c("acre", "acres")] * 0.404685642
	ha[unit %in% c("square meters", "square metres", "m2")] <- qty[unit %in% c("square meters", "square metres", "m2")] / 10000

	d <- data.frame(
		hhid = trimws(as.character(r$hhid)),
		country = "Ghana",
		adm1 = sub("^[0-9]+-", "", trimws(as.character(r$region))),
		adm2 = trimws(as.character(r$district)),
		adm3 = trimws(as.character(r$sub_district)),
		location = sub("^[0-9]+-", "", trimws(as.character(r$community_name))),
		variety = trimws(as.character(r$this_variety_name)),
		treatment = trimws(as.character(r$treatment_status)),
		plot_size_recorded_ = qty,
		plot_unit_ = unit,
		field_size = ha,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE,
		irrigated = NA,
		trial_id = "GROWING_baseline"
	)
	geo <- data.frame(
		adm2 = c("Chereponi", "East Mamprusi", "Gushegu", "North Gonja", "Saboba", "West Gonja"),
		latitude = c(10.138, 10.525, 9.917, 9.533, 9.700, 9.083),
		longitude = c(0.283, -0.367, -0.217, -1.350, 0.317, -1.817)
	)
	d <- merge(d, geo, by = "adm2", all.x = TRUE)
	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
