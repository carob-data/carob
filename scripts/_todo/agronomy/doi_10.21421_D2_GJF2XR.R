# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leaf_area: leaf area at 60 DAS (cm2/plant)
# pod_number_plant: pods per plant at 60 DAS
# seed_number_plant: seeds per plant at harvest


carob_script <- function(path) {

"
Data on exploring plant growth-promotion actinomycetes from vermicompost and rhizosphere soil for yield enhancement in Chickpea

A total of 89 actinomycetes were screened for their antago-nistic activity against S. rolfsii, M. phaseolina (three strains viz.MP-6, MP-24 and MP-115) and FOC by dual culture assay asper the protocols on glucose casamino acid yeast extract agar plates. The culture filtrates of the promising isolates, based on the dual culture assay, were extracted by partitioning against ethyl acetate and the resultant organic and aqueous fractions were evaporated on a rotary evaporator and collected in a minimal volume of methanol. Both the fractions were evaluated for their antagonistic potential against the three fungal pathogens of Chickpea (M. phaseolina, FOC and S. rolfsii). For this, a fungal disc of 6 mm diameter was bored and kept at center of the potato dextrose agar plate amended with either organic or aqueous fractions.  The selected actinomycetes were evaluated for PGP potential on chickpea under on station field conditions in 2013–14 post-rainy season at Chickpea variety ICCV 2 was used for this trial. The actinomycete cultures were grown in SCB at 28 ± 2◦C for 5 days. Chickpea seeds were treated with the actinomycete cultures (108CFU per mL) for 50 min and sown. At 60 DAS, the nodule number, stem weight, pod number, pod weight, leaf weight and leaf area were noted and compared with un-inoculated control. The crop was harvested manually, stover yield, grain yield and total dry matter were noted.          Experiment location on Google Map
"

	issues <- "
	Confirm seed_weight (194-204 mapped as 1000-seed weight in g vs docx label g/plant) and soil_N_total (650-790 ppm).
"

	notes <- "
	Chickpea (ICCV 2) trial of 4 actinomycete inoculants plus control at ICRISAT BP-13B, Patancheru (2013-14 post-rainy season).
	Assigned ICRISAT Patancheru coordinates (17.511, 78.275; geo_from_source = FALSE, geo_uncertainty = 2000 m).
	Grain, stover, and total dry matter converted t/ha -> kg/ha (dry basis, yield_moisture = 0); 60 and 100 DAS rhizosphere 0-15 cm soil stored in long.
	MISSING
	N_fertilizer, P_fertilizer, K_fertilizer, irrigated, design, harvest_date, plot_area (4 m x 3 ridges), plant_density.
	NOT PROCESSED
	In vitro antagonist/enzyme workbooks; metadata docx files; 60 DAS per-plant leaf and shoot weights (no plant_density to convert to kg/ha).
"

	uri <- "doi:10.21421/D2/GJF2XR"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "ICRISAT",
		publication = "doi:10.1016/j.bjm.2015.11.030",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;plant_height;seed_weight",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Effect of the four actinomycetes on agronomic performance.xlsx"]
	r <- carobiner::read.excel(f, na="NA")
	trt <- trimws(as.character(r$Treatments))

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = "Patancheru_2013",
		country = "India",
		adm1 = "Telangana",
		adm2 = "Sangareddy",
		location = "Patancheru",
		site = "ICRISAT field BP-13B",
		latitude = 17.511,
		longitude = 78.275,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "gazetteer",
		crop = "chickpea",
		variety = "ICCV 2",
		treatment = trt,
		seed_treatment = trt,
		inoculant = ifelse(trt == "Control", NA_character_, trt),
		inoculated = trt != "Control",
		rep = as.integer(r[["Replication number"]]),
		planting_date = "2013",
		harvest_days = 100,
		nodule_plant = as.numeric(r[["Nod number per plant"]]),
		leaf_area = as.numeric(r[["Leaf area"]]),
		pod_number_plant = as.numeric(r[["Pod number per plant"]]),
		plant_height = as.numeric(r[["Plant height"]]),
		seed_weight = as.numeric(r[["Seed weight"]]),
		seed_number_plant = as.numeric(r[["Number of seeds"]]),
		yield = as.numeric(r[["Grain yield"]]) * 1000,
		dmy_residue = as.numeric(r[["Stover yield"]]) * 1000,
		dmy_total = as.numeric(r[["Dry matter"]]) * 1000,
		yield_part = "seed",
		yield_isfresh = FALSE,
		yield_moisture = 0,
		on_farm = FALSE,
		is_survey = FALSE
	)

	f1 <- ff[basename(ff) == "Effect of the four actinomycetes on rhizosphere.xlsx"]
	r1 <- carobiner::read.excel(f1, na="NA")
	dkey <- paste(d$seed_treatment, d$rep, sep="|")
	skey <- paste(trimws(as.character(r1$Treatments)), as.integer(r1[["Replication number"]]), sep="|")
	dlong <- data.frame(
		record_id = d$record_id[match(skey, dkey)],
		DAP = as.integer(sub(" days", "", as.character(r1[["Days after sowing"]]))),
		depth_top = 0,
		depth_bottom = 15,
		soil_N_total = as.numeric(r1$Nitrogen),
		soil_P = as.numeric(r1$Phosphorus),
		soil_SOC = as.numeric(r1[["Organic Carbon"]])
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
