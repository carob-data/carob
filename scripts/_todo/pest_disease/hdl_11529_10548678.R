# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# flowering_dae: days from emergence to flowering (days)
# maturity_dae: days from emergence to maturity (days)
# grain_test_weight: hectoliter test weight (kg/hL)
# herbicide_product_dose: commercial herbicide product dose (g or mL product/ha)

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in beans in El Batán, México (2017)

Effectiveness of 10 herbicides were compared during 2017 in El Batán, México. The results will be used to make recommendations to maize farmers for weed control.
"

	issues <- "
	Protocol BV101-17-C-Bean.docx lists 10 treatments (incl. 3 Pivot doses and Basagran), but yield workbook only has treatments 1-7 (14 plots).
	Exact planting date unreported; planting_date=\"2017\" (harvest 2017-09-18, maturity 94-97 DAE imply mid-June emergence).
	Herbicide doses in the protocol are product rates (g or mL/ha), not kg a.i./ha; kept in herbicide_product_dose.
	Repository abstract says \"recommendations to maize farmers\" but title, protocol, and data are for common bean.
	"

	notes <- "
	Herbicide efficacy trial in rainfed common bean (cv. Pinto Saltillo) at CIMMYT El Batan (Lote J9), Mexico, 2017 (protocol BV101-17-C-Bean.docx).
	RCBD with 2 replicates on narrow permanent beds (0.75 m); 25 kg N/ha urea, 40 kg P2O5/ha TSP, 1 kg/ha borax (~0.12 kg B/ha); 50 kg/ha seed (150,000 seeds/ha).
	Coordinates estimated for CIMMYT El Batan research station (Texcoco, Mexico).
	No weed-count or weed-biomass workbooks are bundled with this dataset (unlike the maize/wheat companion trials).
	Not processed: DAT-BV107-17-Yield_Bean.xlsx (Calculations): Grains/m2, DaysGrain, GrainRateA, GrainRateB, KernelRate (derived yield-component and grain-filling rates).
	Not processed: Protocol treatments 8-10 (Pivot 400, Pivot 300, Basagran): absent from the yield workbook.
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
		treatment_vars = "herbicide_product;herbicide_used;weeding_done",
		response_vars = "yield;seed_weight",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 85,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "DAT-BV107-17-Yield_Bean.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Calculations")
	r1 <- r1[!is.na(r1$Trt), ]

	# Treatments 1-10 from BV101-17-C-Bean.docx; only 1-7 appear in the yield workbook
	key <- data.frame(
		trt = 1:10,
		treatment = c(
			"untreated check", "weed free", "Prowl (pendimethalin)", "Flex BIW (fomesafen)",
			"Fusilade (fluazifop-p-butyl)", "Fusiflex (fomesafen;fluazifop-p-butyl)",
			"Pivot 500 (imazethapyr)", "Pivot 400 (imazethapyr)",
			"Pivot 300 (imazethapyr)", "Basagran (bentazon)"
		),
		herbicide_product = c(
			"none", "none", "pendimethalin", "fomesafen", "fluazifop-p-butyl",
			"fomesafen;fluazifop-p-butyl", "imazethapyr", "imazethapyr",
			"imazethapyr", "bentazon"
		),
		herbicide_product_dose = c(
			"0", "0", "2631", "1000", "1000", "1000", "500", "400", "300", "2000"
		),
		herbicide_used = c(FALSE, FALSE, rep(TRUE, 8)),
		weeding_done = c(FALSE, TRUE, rep(FALSE, 8))
	)

	yname <- grep("^Yield_12", names(r1), value=TRUE)[1]

	d <- data.frame(
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		site = "Lote J9",
		# CIMMYT El Batan research station, Texcoco
		longitude = -98.848,
		latitude = 19.533,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "CIMMYT El Batan research station",
		trial_id = "BV101C-17",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		trt = as.integer(r1$Trt),
		crop = "common bean",
		variety = "Pinto Saltillo",
		planting_date = "2017",
		harvest_date = "2017-09-18",
		yield_part = "seed",
		yield = as.numeric(r1[[yname]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_Dry),
		seed_weight = as.numeric(r1$Thou),
		grain_test_weight = as.numeric(r1[["P.H."]]),
		plot_area = as.numeric(r1$Area),
		row_spacing = 75,
		seed_rate = 50,
		seed_density = 150000,
		flowering_dae = as.numeric(r1$Flowering),
		maturity_dae = as.numeric(r1$Maturity),
		N_fertilizer = 25,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 0,
		B_fertilizer = 0.12,
		fertilizer_type = "urea;TSP;Borax",
		land_prep_method = "permanent beds",
		stress = "weeds",
		irrigated = FALSE,
		on_farm = FALSE,
		is_survey = FALSE
	)
	d <- merge(d, key, by="trt", sort=FALSE)
	d$trt <- NULL
	d$record_id <- as.integer(seq_len(nrow(d)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
