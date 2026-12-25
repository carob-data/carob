# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# herbicide_product_dose: dose of the formulated herbicide product (g or mL product/ha); ";"-separated and aligned with herbicide_product; "0" for the checks
# grain_test_weight: hectoliter (test) weight of the grain (kg/hL)
# flowering_dae: days from emergence to flowering (days)
# maturity_dae: days from emergence to maturity (days)

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in beans in El Batán, México (2017)

Effectiveness of 10 herbicides were compared during 2017 in El Batán, México. The results will be used to make recommendations to maize farmers for weed control.
"

issues <- "
	The protocol has 10 treatments but the yield workbook only has treatments 1-7 (14 plots).
	Weed counts, weed biomass and phytotoxicity are required by the protocol but no such data file is in this dataset.
	The repository abstract says maize farmers, while the title, the protocol and the data are for common bean.
	Planting date is not reported; only the year is known.
"

notes <- "
	Rainfed common bean herbicide trial in a RCBD with 2 replicates at CIMMYT El Batan (Lote J9); 7 of the 10 planned treatments have data.
	Coordinates, elevation and administrative units of the CIMMYT El Batan station were assigned; not in the data.
	Blanket management from the protocol: 21 m2 plots, 0.75 m permanent beds, 50 kg/ha seed, 25 kg N/ha as urea, 40 kg P2O5/ha as TSP, 1 kg/ha borax (120 g B/ha).
	No potassium was applied, so K_fertilizer is 0.
	Grain yield is reported at 12% moisture; the oven-dry grain yield is kept as yield_dry.
	The data file is named DAT-BV107-17 while the trial is BV101C/17 in the protocol.
	NOT PROCESSED
	DAT-BV107-17-Yield_Bean.xlsx (Calculations): Grains/m2, DaysGrain, GrainRateA, GrainRateB, KernelRate are derived.
	DAT-BV107-17-Yield_Bean.xlsx (Calculations): harvest area, grain and subsample weights are intermediate variables.
"

	uri <- "hdl:11529/10548678"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "BV101C/17",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_done",
		response_vars = "yield;yield_dry;seed_weight;grain_test_weight;flowering_dae;maturity_dae",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "DAT-BV107-17-Yield_Bean.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Calculations")
	r1 <- r1[!is.na(r1$Rep) & !is.na(r1$Trt), ]

	# treatments and product doses (g or mL/ha) from BV101-17-C-Bean.docx; only 1-7 are in the workbook
	key <- data.frame(
		trt = 1:10,
		treatment = c(
			"untreated check", "weed free", "Prowl (pendimethalin)",
			"Flex BIW (fomesafen)", "Fusilade (fluazifop-p-butyl)",
			"Fusiflex (fomesafen+fluazifop-p-butyl)", "Pivot (imazethapyr) 500 g/ha",
			"Pivot (imazethapyr) 400 g/ha", "Pivot (imazethapyr) 300 g/ha",
			"Basagran (bentazon)"
		),
		herbicide_product = c(
			"none", "none", "pendimethalin", "fomesafen", "fluazifop-p-butyl",
			"fomesafen;fluazifop-p-butyl", "imazethapyr", "imazethapyr",
			"imazethapyr", "bentazon, sodium salt"
		),
		herbicide_product_dose = c("0", "0", "2631", "1000", "1000", "1000", "500", "400", "300", "2000"),
		herbicide_used = c(FALSE, FALSE, rep(TRUE, 8)),
		weeding_done = c(FALSE, TRUE, rep(FALSE, 8))
	)

	d <- data.frame(
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		site = "Lote J9",
		# approximate centre of the CIMMYT El Batan research station
		longitude = -98.845,
		latitude = 19.531,
		elevation = 2249,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "LLM memory",
		trial_id = "BV101C-17",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		trt = as.integer(r1$Trt),
		crop = "common bean",
		variety = "Pinto Saltillo",
		planting_date = "2017",
		harvest_date = "2017-09-18",
		yield_part = "seed",
		yield = as.numeric(r1[[grep("^Yield_12", names(r1), value=TRUE)]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_Dry),
		seed_weight = as.numeric(r1$Thou),
		grain_test_weight = as.numeric(r1[["P.H."]]),
		flowering_dae = as.numeric(r1$Flowering),
		maturity_dae = as.numeric(r1$Maturity),
		# blanket management from BV101-17-C-Bean.docx
		plot_area = 21,
		row_spacing = 75,
		seed_rate = 50,
		seed_density = 150000,
		fertilizer_used = TRUE,
		fertilizer_type = "urea;TSP;Borax",
		N_fertilizer = 25,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 0,
		B_fertilizer = 0.12,
		land_prep_method = "permanent beds",
		irrigated = FALSE,
		stress = "weeds",
		on_farm = FALSE,
		is_survey = FALSE
	)
	d <- merge(d, key, by="trt", sort=FALSE)
	d$trt <- NULL
	stopifnot(nrow(d) == 14, anyDuplicated(d$plot_id) == 0)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
