# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# herbicide_product_dose: dose of the formulated herbicide product (g or mL product/ha); ";"-separated and aligned with herbicide_product; "0" for the checks
# grain_test_weight: hectoliter (test) weight of the grain (kg/hL)
# maturity_dae: days from emergence to maturity (days)
# dmy_weeds: oven-dry weed biomass (kg/ha)

## NEW VALUES
# weed_species: "broadleaf" and "grass" are the weed groups counted by the protocol
# weed_species: "all weeds" is the whole weed community, weighed together
# weed_species: "elve", "estrellita", "l de paj" are Spanish field-book names that could not be identified

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in beans in El Batán, México (2016)

Effectiveness of herbicides were compared during 2016 in El Batán, México. The results will be used to make recommendations to maize farmers for weed control.
"

issues <- "
	Weed counts and biomass: unclear whether a plot value is the sum of the two quadrats or of one quadrat.
	Weed species are Spanish field-book names; elve, estrellita and l de paj could not be identified.
	Weed group totals do not always equal the sum of the species columns (e.g. plot 103 on 2016-08-19).
	Weed-free plots 102 and 202 have weeds in the weed files but 0 in the Calculations sheet; weed files used.
	Planting date not reported; weed samples at 30 and 45 DAS (5 and 23 Aug) suggest early July 2016.
	Phytotoxicity scoring is required by the protocol but is not in any data file.
"

notes <- "
	Rainfed common bean herbicide trial, 10 treatments in a RCBD with 2 replicates, at CIMMYT El Batan (Lote G6).
	Coordinates, elevation and administrative units of the CIMMYT El Batan station were assigned; not in the data.
	Blanket management from the protocol: 24 m2 plots, 0.75 m permanent beds, 50 kg/ha seed, 50 kg N/ha as urea, 40 kg P2O5/ha as TSP.
	No potassium or boron was applied, so K_fertilizer and B_fertilizer are 0.
	Grain yield is reported at 12% moisture; the oven-dry grain yield is kept as yield_dry.
	Weed counts per species and per weed group, and weed dry weights, on two dates each, are in the long table.
	Weed counts and dry weights were converted to per ha with two 0.50 m x 0.75 m quadrats (0.75 m2) per plot.
	Blank weed group totals were read as 0; blank species counts were left out.
	Test weight has no unit in the workbook; values of 786-819 were taken as g/L and divided by 10 to give kg/hL.
	MISSING
	Days to flowering and plant height, listed in the legend, were not recorded.
	Harvest date; only the year (2016) is known.
	NOT PROCESSED
	DAT-BV101_BEANS-16.xlsx (Calculations): P_sco_45, H.ACHA45, H.AGOS45 repeat the second date of the weed workbooks, except for the weed-free plots.
	DAT-BV101_BEANS-16.xlsx (Calculations): Grains/m2, Grains/spike, WStem, WGrain/spike are per-stem values or derived ratios.
	DAT-BV101_BEANS-16.xlsx (Calculations): harvest area, subsample and 50-stem weights are intermediate variables.
"

	uri <- "hdl:11529/10548669"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "BV101C/16",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_done",
		response_vars = "yield;yield_dry;dmy_total;dmy_residue;harvest_index;seed_weight;grain_test_weight;stem_density;maturity_dae",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-29",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90,
		carob_effort = 1
	)

	f1 <- ff[basename(ff) == "DAT-BV101_BEANS-16.xlsx"]
	f2 <- ff[basename(ff) == "DAT-BV101-16-WeedCounts_Bean.xlsx"]
	f3 <- ff[basename(ff) == "DAT-BV101-16-WeedDryWeight_Bean.xlsx"]

	# read as text because treatment labels are written below the data table
	r1 <- carobiner::read.excel(f1, sheet="Calculations", col_types="text", na=c("", "."))
	r1 <- r1[!is.na(r1$Rep) & !is.na(r1$Trt), ]
	# weed counts per species on two dates
	r2a <- carobiner::read.excel(f2, sheet="01-Agost-16", skip=2, na=c(".", ""))
	r2b <- carobiner::read.excel(f2, sheet="19-Ago-16", skip=2, na=c(".", ""))
	# weed dry weights; the dates are Excel serial numbers in the third row
	r3 <- carobiner::read.excel(f3, sheet="WeedDryWeight", col_names=FALSE, na=c(".", ""))

	# treatments and product doses (g or mL/ha) from BV101-16-C-Bean.docx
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
		site = "Lote G6",
		# approximate centre of the CIMMYT El Batan research station
		longitude = -98.845,
		latitude = 19.531,
		elevation = 2249,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "LLM memory",
		trial_id = "BV101C-16",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		trt = as.integer(r1$Trt),
		crop = "common bean",
		variety = "Pinto Saltillo",
		planting_date = "2016",
		harvest_date = "2016",
		yield_part = "seed",
		yield = as.numeric(r1[["Yield_12%H2O"]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_Dry),
		dmy_total = as.numeric(r1$Biomass),
		dmy_residue = as.numeric(r1$Straw),
		harvest_index = as.numeric(r1$HI),
		seed_weight = as.numeric(r1$Thou),
		stem_density = as.numeric(r1[["Spikes/m2"]]) * 10000,
		# no unit in the workbook; values of 786-819 assumed to be g/L
		grain_test_weight = as.numeric(r1[["Test weight"]]) / 10,
		maturity_dae = as.numeric(r1$Maturity),
		# blanket management from BV101-16-C-Bean.docx
		plot_area = 24,
		row_spacing = 75,
		seed_rate = 50,
		seed_density = 150000,
		fertilizer_used = TRUE,
		fertilizer_type = "urea;TSP",
		N_fertilizer = 50,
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
	stopifnot(nrow(d) == 20, anyDuplicated(d$plot_id) == 0)

	# field-book names of the weeds; the groups are totals over the species counted
	wsp <- c(
		"Verd" = "Portulaca oleracea", "Quint" = "Amaranthus sp.", "Golon" = "Euphorbia sp.",
		"Coquillo" = "Cyperus sp.", "Oxalis" = "Oxalis sp.", "Elve" = "elve",
		"Alpistillo" = "Phalaris sp.", "Estrellita" = "estrellita",
		"L de paj" = "l de paj", "Malva" = "Malva sp.", "Tomatillo" = "Physalis sp.",
		"H.ANCHA" = "broadleaf", "H.ANGOSTA" = "grass"
	)

	# two 0.50 m long quadrats, each as wide as a 0.75 m bed, were sampled per plot
	qarea <- 2 * 0.5 * 0.75

	# make one row per plot, weed name and date; a blank group total means that no weeds of that group were found
	addw <- function(w, date) {
		for (j in c("H.ANCHA", "H.ANGOSTA")) w[[j]][is.na(w[[j]])] <- 0
		sp <- setdiff(names(w), "PARC")
		x <- stats::reshape(w, direction="long", varying=sp, v.names="count",
			timevar="weed_species", times=sp, idvar="PARC")
		x <- x[!is.na(x$count), ]
		data.frame(
			plot_id = sprintf("%03d", as.integer(x$PARC)),
			date = date,
			weed_species = unname(wsp[x$weed_species]),
			weed_density = x$count / qarea * 10000,
			dmy_weeds = NA_real_
		)
	}
	dl1 <- rbind(addw(r2a, "2016-08-01"), addw(r2b, "2016-08-19"))

	wd <- r3[5:24, 2:4]
	wdates <- as.character(as.Date(as.numeric(unlist(r3[3, 3:4])), origin="1899-12-30"))
	dl2 <- data.frame(
		plot_id = sprintf("%03d", as.integer(rep(wd[[1]], 2))),
		date = rep(wdates, each=nrow(wd)),
		weed_species = "all weeds",
		weed_density = NA_real_,
		# g per sampled area to kg/ha
		dmy_weeds = as.numeric(c(wd[[2]], wd[[3]])) / qarea * 10
	)

	long <- rbind(dl1, dl2)
	long$trial_id <- "BV101C-16"
	long <- long[order(long$plot_id, long$date, long$weed_species), ]
	stopifnot(all(long$plot_id %in% d$plot_id), !is.na(long$weed_species),
		anyDuplicated(long[, c("plot_id", "date", "weed_species")]) == 0)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
