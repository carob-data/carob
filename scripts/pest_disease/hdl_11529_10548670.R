# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# herbicide_product_dose: dose of the formulated herbicide product (g or mL product/ha); ";"-separated and aligned with herbicide_product; "0" for the checks
# grain_test_weight: hectoliter (test) weight of the grain (kg/hL)
# lodging: lodged plants (%)
# heading_dae: days from emergence to heading (days)
# flowering_dae: days from emergence to flowering (days)
# maturity_dae: days from emergence to maturity (days)
# dmy_weeds: oven-dry weed biomass (kg/ha)
# phytotoxicity_score: visual score of herbicide damage to the crop

## NEW VALUES
# weed_species: "broadleaf" and "grass" are the weed groups counted by the protocol
# weed_species: "all weeds" is the whole weed community, weighed together

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in wheat in El Batán, México (2016)

Effectiveness of 14 herbicides were compared during 2016 in El Batán, México. The results will be used to make recommendations to wheat farmers for weed control.
"

issues <- "
	Lodging is a plant count in the English legend and a percentage in the Spanish one; values 0-80 kept as a percentage.
	Weed counts and biomass: unclear whether a plot value is the sum of the two quadrats or of one quadrat.
	Phytotoxicity scale is not given; all 28 plots were scored 1 on 2016-06-27.
	Likely data errors, kept as reported: test weight 38.4 kg/hL for plot 108, biomass 22785 kg/ha and 12767 kg/ha for plots 214 and 208.
	Planting and harvest dates are not reported; only the year is known.
	CountSpikes gives only 60-190 spikes/m2 (17 values have decimals); count area or unit may be wrong.
"

notes <- "
	Rainfed wheat herbicide trial, 14 treatments in a RCBD with 2 replicates, at CIMMYT El Batan (Lote J9).
	Coordinates, elevation and administrative units of the CIMMYT El Batan station were assigned; not in the data.
	Blanket management from the protocol: 15 m2 plots, 0.75 m zero-till beds, 110 kg/ha seed, 150 kg N/ha as urea, 40 kg P2O5/ha as TSP.
	No potassium or boron was applied, so K_fertilizer and B_fertilizer are 0.
	Grain yield is reported at 12% moisture; the oven-dry grain yield is kept as yield_dry.
	head_density is the counted number of spikes in 0.375 m2 per plot, converted to per ha.
	Weed group counts and weed dry weight at 30 days after sowing, and the 2016-06-27 phytotoxicity score, are in the long table.
	Weed counts and dry weights were converted to per ha with two 0.50 m x 0.75 m quadrats (0.75 m2) per plot.
	Test weight has no unit in the workbook; values of 743-790 (one of 384) were taken as g/L and divided by 10 to give kg/hL.
	NOT PROCESSED
	DAT-BV101_WHEAT-16.xlsx (Calculations): Spikes/m2 and Grains/spike are derived from the stem weight and disagree with the counted spikes.
	DAT-BV101_WHEAT-16.xlsx (Calculations): Grains/m2, WStem, WGrain/spike, DaysGrain, BioRate, GrainRateA, GrainRateB, VegRate, KernelRate are derived.
	DAT-BV101_WHEAT-16.xlsx (Calculations): Plants/m2 is #REF! (broken formula) in all rows.
	DAT-BV101_WHEAT-16.xlsx (Calculations): harvest area, subsample and 50-stem weights are intermediate variables.
	MISSING
	Weed counts and weed biomass at 45 days after sowing, and sedge counts, listed in the protocol.
	Emergence date; flowering and maturity are given in days after emergence only.
"

	uri <- "hdl:11529/10548670"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIMMYT",
		publication = NA,
		project = "BV101B/16",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_done",
		response_vars = "yield;yield_dry;dmy_total;dmy_residue;harvest_index;plant_height;seed_weight;head_density;grain_test_weight;lodging;maturity_dae",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-29",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90,
		carob_effort = 1
	)

	f1 <- ff[basename(ff) == "DAT-BV101_WHEAT-16.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Calculations")
	r1 <- r1[!is.na(r1$Rep) & !is.na(r1$Trt), ]

	# treatments and product doses (g or mL/ha) from BV101-16-B-Wheat.docx
	key <- data.frame(
		trt = 1:14,
		treatment = c(
			"untreated check", "weed free", "Peak (prosulfuron)", "Amber (triasulfuron)",
			"Peak+Amber (prosulfuron+triasulfuron)", "Banvel 12-24 (dicamba+2,4-D)",
			"Esteron (2,4-D)", "Puma (fenoxaprop-p-ethyl)", "Starane (fluroxypyr)",
			"Everest+Topik (flucarbazone-sodium+clodinafop)", "Topik (clodinafop)",
			"Axial (pinoxaden)", "Sigma (mesosulfuron-methyl+iodosulfuron)",
			"Veloz (carfentrazone)"
		),
		herbicide_product = c(
			"none", "none", "prosulfuron", "triasulfuron", "prosulfuron;triasulfuron",
			"dicamba;2,4-D", "2,4-D", "fenoxaprop-p-ethyl", "fluroxypyr",
			"flucarbazone-sodium;clodinafop", "clodinafop", "pinoxaden",
			"mesosulfuron-methyl;iodosulfuron", "carfentrazone"
		),
		herbicide_product_dose = c(
			"0", "0", "30", "10", "26.3;6.66", "1000", "500", "1000", "400",
			"30;750", "750", "600", "500", "1000"
		),
		herbicide_used = c(FALSE, FALSE, rep(TRUE, 12)),
		weeding_done = c(FALSE, TRUE, rep(FALSE, 12))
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
		trial_id = "BV101B-16",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		trt = as.integer(r1$Trt),
		crop = "wheat",
		variety = "Zinc Mutus",
		planting_date = "2016",
		harvest_date = "2016",
		yield_part = "grain",
		yield = as.numeric(r1[["Yield_12%H2O"]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_Dry),
		dmy_total = as.numeric(r1$Biomass),
		dmy_residue = as.numeric(r1$Straw),
		harvest_index = as.numeric(r1$HI),
		plant_height = as.numeric(r1$Height),
		seed_weight = as.numeric(r1$Thou),
		# spikes counted in 0.375 m2 per plot
		head_density = as.numeric(r1$CountSpikes) / as.numeric(r1$AreaCount) * 10000,
		# no unit in the workbook; values of 743-790 can only be g/L
		grain_test_weight = as.numeric(r1[["Test weight"]]) / 10,
		lodging = as.numeric(r1$Lodging),
		heading_dae = as.numeric(r1$Tasseling),
		flowering_dae = as.numeric(r1$Flowering),
		maturity_dae = as.numeric(r1$Maturity),
		# blanket management from BV101-16-B-Wheat.docx
		plot_area = 15,
		row_spacing = 24,
		seed_rate = 110,
		fertilizer_used = TRUE,
		fertilizer_type = "urea;TSP",
		N_fertilizer = 150,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 0,
		B_fertilizer = 0,
		land_prep_method = "permanent beds",
		irrigated = FALSE,
		stress = "weeds",
		on_farm = FALSE,
		is_survey = FALSE
	)
	d <- merge(d, key, by="trt", sort=FALSE)
	d$trt <- NULL
	stopifnot(nrow(d) == 28, anyDuplicated(d$plot_id) == 0)

	# two 0.50 m long quadrats, each as wide as a 0.75 m bed, were sampled per plot
	qarea <- 2 * 0.5 * 0.75
	pid <- sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt))

	# weed groups and weed dry weight at 30 days after sowing
	dl1 <- data.frame(
		plot_id = rep(pid, 3),
		date = NA_character_,
		DAP = 30L,
		weed_species = rep(c("broadleaf", "grass", "all weeds"), each=nrow(r1)),
		weed_density = c(as.numeric(r1$H.ACH_30), as.numeric(r1$H.ANGO_30), rep(NA_real_, nrow(r1))) / qarea * 10000,
		# g per sampled area to kg/ha
		dmy_weeds = c(rep(NA_real_, 2 * nrow(r1)), as.numeric(r1$P_sco_30)) / qarea * 10,
		phytotoxicity_score = NA_real_
	)
	# the scale is not given in this workbook; all 28 plots were scored 1
	dl2 <- data.frame(
		plot_id = pid,
		date = "2016-06-27",
		DAP = NA_integer_,
		weed_species = NA_character_,
		weed_density = NA_real_,
		dmy_weeds = NA_real_,
		phytotoxicity_score = as.numeric(r1[["Scoring_27/06/16"]])
	)

	long <- rbind(dl1, dl2)
	long$trial_id <- "BV101B-16"
	long <- long[order(long$plot_id, long$date, long$weed_species), ]
	stopifnot(all(long$plot_id %in% d$plot_id),
		anyDuplicated(long[, c("plot_id", "date", "DAP", "weed_species")]) == 0)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
