# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: post-rainy (chickpea post-rainy season, equivalent to rabi)

carob_script <- function(path) {

"Data on plant growth-promoting actinobacteria on Chickpea seed mineral density: an upcoming complementary tool for sustainable biofortification strategy

The data set contains, evaluated to test the 19 potential of plant growth-promoting actinobacteria in increasing seed mineral density of Chickpea under field conditions.The field trial conditions used were as follows. This experiment was carried out during 2013–2014 post-rainy cropping season.  The experiment was laid out in a randomized complete block design (RCBD) with three replicates and plot sizes of 4 m x 3 ridges (rows). The 19 test strains of PGP actinobacteria were cultured individually on a starch casein broth at 28°C for 5 days. Seeds of chickpea variety ICCV 2 were treated with PGP. The PGP actinobacteria (1000 ml; 108 CFU per mL) was applied once every 15 days on the soil close to the plant until the flowering stage. The harvested seeds were subjected to auto-claving as it mimics pressure cooking, a common household cooking method. For this, the seeds were soaked in water at 1:10 ratio (seed: water, w/v) for 8 h and the soaking water was decanted. The soaked seeds were auto-claved with freshwater in the ratio of 1:5 for 10 min at 121°C. The auto-claved seeds were drained from excess water and allowed to dry at 45 ± 2 OC. The processed dried seeds along with the raw counterparts of harvested seeds were ground into a fine powder using a laboratory blender and stored in airtight polythene bags at 4 °C until further analysis.        Experiment location on Google Map
"

issues <- "
	Metadata says mineral units are ppm; paper Table 1 and workbook magnitudes are mg/100 g.
	Workbook does not label raw versus autoclaved seed; values match paper Table 1 field-harvested means.
"

notes <- "
	Field RCBD of 19 actinobacteria plus control on ICCV 2 at ICRISAT Patancheru, post-rainy 2013-14.
	Paper doi:10.1007/s13205-016-0458-y: sown November 2013, harvested February 2014, rows 30 cm, DAP 18 kg N and 20 kg P/ha, irrigated 21 and 49 DAS.
	Minerals converted from mg/100 g to mg/g.
	Coordinates are the center of field BP 12 as outlined on the Google map linked in the dataset description (geo_from_source = TRUE).
	The paper gives coordinates to the minute only (17 deg 30 min N, 78 deg 16 min E).
	Plot size is 4 m x 3 ridges; area in m2 is not stated, so no per-area conversion was needed.
	MISSING: yield, K_fertilizer, yield_moisture.
	NOT PROCESSED: metadata docx, except the stated mineral units.
"

	uri <- "doi:10.21421/D2/46KKXE"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 1,
		data_organization = "ICRISAT",
		publication = "doi:10.1007/s13205-016-0458-y",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "grain_Fe;grain_Zn;grain_Ca;grain_Cu;grain_Mn;grain_Mg",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Composer",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Effect of PGP actinobacteria treatment on Chickpea seed.xlsx"]
	r <- carobiner::read.excel(f, fix_names = TRUE, na = "NA")
	trt <- trimws(as.character(r$Treatments))

	d <- data.frame(
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT",
		crop = "chickpea",
		variety = "ICCV 2",
		variety_type = "desi",
		treatment = trt,
		inoculant = ifelse(trt == "Control", NA_character_, trt),
		seed_treatment = ifelse(trt == "Control", "none", trt),
		rep = as.integer(r$Replication.number),
		# Paper Table 1 reports mg/100 g; terminag grain minerals are mg/g
		grain_Fe = as.numeric(r$Ferrous) / 100,
		grain_Zn = as.numeric(r$Zinc) / 100,
		grain_Ca = as.numeric(r$Calcium) / 100,
		grain_Cu = as.numeric(r$Copper) / 100,
		grain_Mn = as.numeric(r$Manganeese) / 100,
		grain_Mg = as.numeric(r$Magnesium) / 100,
		yield_part = "seed",
		planting_date = "2013-11",
		harvest_date = "2014-02",
		season = "post-rainy",
		row_spacing = 30,
		N_fertilizer = 18,
		P_fertilizer = 20,
		fertilizer_type = "DAP",
		irrigated = TRUE,
		soil_texture = "clay",
		elevation = 549,
		trial_id = "Patancheru_2013",
		plot_id = paste(trt, r$Replication.number, sep = "-"),
		on_farm = FALSE,
		is_survey = FALSE,
		longitude = 78.2698,
		latitude = 17.51,
		geo_uncertainty = 250,
		geo_source = NA,
		geo_from_source = TRUE,
		stringsAsFactors = FALSE
	)
	stopifnot(!anyDuplicated(d$plot_id))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
