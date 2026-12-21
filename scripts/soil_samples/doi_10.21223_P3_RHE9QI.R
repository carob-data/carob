# R script for "carob"
# license: GPL (>=3)

## NOTES
# One row per farmer field in Chugay, Sánchez Carrión, La Libertad, Peru, sampled August 2022 (0-24 cm composite).
# pH and EC are 1:1 soil-water (EC in dS/m = mS/cm); P is modified Olsen (mg/kg); K is buffered acetate (mg/kg); sand, silt, clay are Bouyoucos hydrometer (%).
# CEC and exchangeable cations are ammonium acetate pH 7 (cmol(+)/kg); dictionary typos print eCa as cmolc kg-2 and eK as cmolc kg-0.
# Dictionary Description confirms OM is soil organic matter (%) and N15 is delta-15N in per mil (‰, EA-IRMS).

## ISSUES
# Abstract mentions SOC by Walkley-Black while file and dictionary report OM (%); stored as soil_SOM without conversion.
# Bulk density cores were taken at 15 and 30 cm, but the table gives one Bd value per 0-24 cm row.
# Three modified Olsen P values exceed terminag valid_max (200 mg/kg; max 237.4 mg/kg); kept as reported.

## NEW VARIABLES
# soil_d15N: nitrogen stable isotope ratio delta-15N of dried soil by EA-IRMS, per mil (checked variables_soil.csv, variables_soillife.csv)

## NOT PROCESSED
# 02_Data_dictionary.xlsx: variable definitions, not observations.
# Crop-rotation and management variables named in the abstract are not present in the workbook.

carob_script <- function(path) {

"
Replication Data for: Dataset of Soil Properties for Soil Organic Carbon (SOC) Estimation in Andean Agroecosystems

# This dataset was generated to support the estimation of soil organic carbon (SOC) by integrating climatic data, soil physicochemical properties, and management variables derived from crop rotation histories in farmer-managed fields. In August 2022, 189 agricultural fields were sampled using a composite sampling approach consisting of five subsamples collected from the center of each field. Soil samples were taken at a depth of 0–24 cm for physicochemical analysis, and at 15 cm for dry bulk density (Bd) determination using the core method. This involved extracting two samples from the center of each field (at 0.15 and 0.30 m depth) using volumetric cylinders with diameters of 50 mm and heights of 50.8 mm.

The measured variables included pH (1:1 soil–water suspension), electrical conductivity (EC) (1:1 extract), available phosphorus (P) (Olsen method), available potassium (K) (buffered acetate extraction), soil organic carbon (SOC) determined using the Walkley and Black method, and cation exchange capacity (CEC) measured with buffered ammonium acetate at pH 7.0. Exchangeable cations—calcium (eCa), magnesium (eMg), potassium (eK), and sodium (eNa)—as well as exchangeable acidity (eAC), were analyzed by atomic absorption spectrophotometry. Particle size distribution (sand, silt, and clay) was determined using the Bouyoucos hydrometer method. Additionally, the nitrogen isotopic composition (δ¹⁵N) of dried soil samples was analyzed at the Stable Isotope Facility, University of California, Davis.
"

	uri <- "doi:10.21223/P3/RHE9QI"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = NA,
		notes = NA,
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-12-13",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 95,
		carob_effort = 0.1
	)

	f <- ff[basename(ff) == "01_Data of Soil Physical and Chemical Properties.xlsx"]
	r <- carobiner::read.excel(f, fix_names=TRUE)

	d <- data.frame(
		sample_id = as.character(r$ID),
		country = "Peru",
		adm1 = "La Libertad",
		adm2 = "Sánchez Carrión",
		location = "Chugay",
		# Abstract: sampled in August 2022
		date = "2022-08",
		soil_sample_date = "2022-08",
		latitude = r$Lat,
		longitude = r$Lon,
		elevation = r$Elv,
		depth_top = 0,
		depth_bottom = 24,
		soil_pH = r$pH,
		soil_EC = r$EC,
		soil_SOM = r$OM,
		soil_P = r$P,
		soil_K = r$K,
		soil_sand = r$Sa,
		soil_silt = r$Si,
		soil_clay = r$Cy,
		soil_CEC = r$CEC,
		soil_Ca_exch = r$eCa,
		soil_Mg_exch = r$eMg,
		soil_K_exch = r$eK,
		soil_Na_exch = r$eNa,
		soil_ex_acidity = r$eAC,
		soil_bd = r$Bd,
		soil_d15N = r$N15,
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	soilmeta <- data.frame(
		variable = "soil_P",
		method = "modified Olsen"
	)

	carobiner::write_files(path, meta, d, var_meta=soilmeta)
}
