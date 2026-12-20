# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# heading_dae: days from emergence to heading/tasseling (days)
# flowering_dae: days from emergence to flowering (days)
# maturity_dae: days from emergence to maturity (days)
# grain_test_weight: hectoliter test weight (kg/hL)
# lodging: lodged plants (%)
# herbicide_product_dose: commercial herbicide product dose (g or mL product/ha; semicolon-separated for tank mixes)
# weed_count: weed plant count per sampled quadrat on observation date (count)
# weed_dry_weight: total weed dry weight per sampled quadrat on observation date (g)
# phytotoxicity_score: visual herbicide phytotoxicity score (1-6 scale, recorded 2017-06-29)

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in wheat in El Batán, México (2017)

Effectiveness of 14 herbicides were compared during 2017 in El Batán, México. The results will be used to make recommendations to wheat farmers for weed control.
"

	issues <- "
	Yield Legend Harvest is Excel serial 43078 (2017-12-09); same DD/MM↔MM/DD swap pattern as other legend dates; set harvest_date=\"2017-09-12\" (matches ~111 DAE after late-May emergence).
	Scoring column says \"Damages for diseases\" in English but \"Danos por fitotoxicidad\" in Spanish (1-6); stored as phytotoxicity_score.
	Weed counts use 2 quadrats of 0.75 m2 each; unclear if values are per quadrat or summed, so kept unscaled in long.
	Exact planting date unstated; planting_date=\"2017\".
	Herbicide doses in BV101-17-B-Wheat.docx are product rates (g or mL/ha), not kg a.i./ha; kept in herbicide_product_dose.
	"

	notes <- "
	Herbicide efficacy trial in rainfed wheat (BV232-2016-Ent 13, GID 6569899) at CIMMYT El Batan (Lote J8), Mexico, 2017 (protocol BV101-17-B-Wheat.docx).
	RCBD with 2 replicates and 14 treatments on wide permanent beds (1.5 m); 150 kg N/ha urea, 40 kg P2O5/ha TSP, 1.5 kg/ha borax (~0.18 kg B/ha).
	Coordinates estimated for CIMMYT El Batan research station (Texcoco, Mexico).
	Yield at 12% H2O and yield_dry are in d; weed counts (3 dates), weed dry weight (3 dates), and phytotoxicity (2017-06-29) are in long.
	Field-book weed codes translated to English common names; full scientific names are not in the legend.
	Not processed: DAT-BV101-17-Yield_Wheat.xlsx (Calculations): Grains/m2, WGrain/spike, DaysGrain, GrainRateA, GrainRateB, KernelRate (derived ratios and grain-filling rates).
	"

	uri <- "hdl:11529/10548677"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "BV101B/17",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_used;weeding_done",
		response_vars = "yield;plant_height;seed_weight;head_density;grains_per_spike",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 88,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "DAT-BV101-17-Yield_Wheat.xlsx"]
	f2 <- ff[basename(ff) == "DAT-BV101-17-WeedCounts_Wheat.xlsx"]
	f3 <- ff[basename(ff) == "DAT-BV101-17-WeedDryWeight_Wheat.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Calculations")
	r1 <- r1[!is.na(r1$Rep) & !is.na(r1$Trt), ]
	r2a <- carobiner::read.excel(f2, sheet="20-Jun-17", skip=2, na=c(".", ""))
	r2b <- carobiner::read.excel(f2, sheet="03-Jul-17", skip=2, na=c(".", ""))
	r2c <- carobiner::read.excel(f2, sheet="07-Ago-17", skip=2, na=c(".", ""))
	r3 <- carobiner::read.excel(f3, sheet="WeedDryWeight", col_names=FALSE, na=c(".", ""))

	# Treatments, active ingredients, and product doses (g or mL/ha) from BV101-17-B-Wheat.docx
	key <- data.frame(
		trt = 1:14,
		treatment = c(
			"unweeded check", "weed free", "Peak (prosulfuron)", "Amber (triasulfuron)",
			"Peak+Amber (prosulfuron;triasulfuron)", "Banvel 12-24 (dicamba;2,4-D)",
			"Esteron (2,4-D)", "Puma (fenoxaprop-p-ethyl)", "Starane (fluroxypyr)",
			"Everest+Topik (flucarbazone-sodium;clodinafop)", "Topik (clodinafop)",
			"Axial (pinoxaden)", "Sigma (mesosulfuron-methyl;iodosulfuron-methyl-sodium)",
			"Veloz (carfentrazone)"
		),
		herbicide_product = c(
			"none", "none", "prosulfuron", "triasulfuron", "prosulfuron;triasulfuron",
			"dicamba;2,4-D", "2,4-D", "fenoxaprop-p-ethyl", "fluroxypyr",
			"flucarbazone-sodium;clodinafop", "clodinafop", "pinoxaden",
			"mesosulfuron-methyl;iodosulfuron-methyl-sodium", "carfentrazone"
		),
		herbicide_product_dose = c(
			"0", "0", "30", "10", "26.3;6.66", "1000", "500", "1000", "400",
			"30;750", "750", "600", "500", "1000"
		),
		herbicide_used = c(FALSE, FALSE, rep(TRUE, 12)),
		weeding_done = c(FALSE, TRUE, rep(FALSE, 12))
	)

	y12 <- grep("^Yield_12", names(r1), value=TRUE)[1]
	spks <- grep("^Spikes/m", names(r1), value=TRUE)[1]

	d <- data.frame(
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		site = "Lote J8",
		# CIMMYT El Batan research station, Texcoco
		longitude = -98.848,
		latitude = 19.533,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "CIMMYT El Batan research station",
		trial_id = "BV101B-17",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		trt = as.integer(r1$Trt),
		crop = "wheat",
		variety = "BV232-2016-Ent 13",
		variety_code = "6569899",
		planting_date = "2017",
		# Legend Harvest serial 43078 (2017-12-09) interpreted as DD/MM/YY 12/09/2017
		harvest_date = "2017-09-12",
		yield_part = "grain",
		yield = as.numeric(r1[[y12]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_Dry),
		plant_height = as.numeric(r1$Height),
		seed_weight = as.numeric(r1$Thou),
		head_density = as.numeric(r1[[spks]]) * 10000,
		grains_per_spike = as.numeric(r1[["Grains/spike"]]),
		grain_test_weight = as.numeric(r1[["P.H."]]),
		lodging = as.numeric(r1$Lodging),
		heading_dae = as.numeric(r1$Tasseling),
		flowering_dae = as.numeric(r1$Flowering),
		maturity_dae = as.numeric(r1$Maturity),
		plot_area = as.numeric(r1$Area),
		row_spacing = 20,
		seed_rate = 110,
		N_fertilizer = 150,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 0,
		B_fertilizer = 0.18,
		fertilizer_type = "urea;TSP;Borax",
		land_prep_method = "wide permanent beds",
		irrigated = FALSE,
		stress = "weeds",
		on_farm = FALSE,
		is_survey = FALSE
	)
	d <- merge(d, key, by="trt", sort=FALSE)
	d$trt <- NULL
	d$record_id <- as.integer(seq_len(nrow(d)))

	# Translate field-book weed codes to English common names (scientific names not in legend)
	fix_sp <- function(x) {
		m <- c(
			"Verd" = "purslane", "Lech" = "wild lettuce", "Quint" = "goosefoot",
			"Golon" = "spurge", "Oxalis" = "oxalis", "Elve" = "elve",
			"Bromos" = "brome", "Malva" = "mallow", "Coquillo" = "nutsedge",
			"Alpistillo" = "canarygrass", "Chayotillo" = "chayotillo", "Pasto" = "grass",
			"H. Mora" = "mulberry weed", "H.Mora" = "mulberry weed",
			"H del C" = "cancer weed", "H de Cancer" = "cancer weed", "H.Cancer" = "cancer weed",
			"Agrostis" = "bentgrass",
			"H.ANCHA" = "broadleaf total", "H.ANGOSTA" = "narrowleaf total",
			"CIPERACEAS" = "sedges total"
		)
		idx <- match(x, names(m))
		ifelse(is.na(idx), x, unname(m[idx]))
	}

	long_list <- list()
	add_counts <- function(w, date) {
		pid <- sprintf("%03d", as.integer(w$PARC))
		rid <- d$record_id[match(pid, d$plot_id)]
		sp_cols <- setdiff(names(w), "PARC")
		out <- list()
		for (sp in sp_cols) {
			val <- as.numeric(w[[sp]])
			keep <- !is.na(rid) & !is.na(val)
			if (!any(keep)) next
			out[[length(out) + 1]] <- data.frame(
				record_id = rid[keep],
				date = date,
				weed_species = fix_sp(trimws(sp)),
				weed_count = val[keep],
				weed_dry_weight = NA_real_,
				phytotoxicity_score = NA_real_,
				severity_scale = NA_character_
			)
		}
		out
	}
	long_list <- c(long_list, add_counts(r2a, "2017-06-20"), add_counts(r2b, "2017-07-03"), add_counts(r2c, "2017-08-07"))

	# Weed dry weight: two side-by-side rep blocks
	wd_dates <- c("2017-06-23", "2017-07-07", "2017-08-11")
	wd_body <- r3[8:nrow(r3), ]
	for (blk in list(c(1, 2, 3, 4), c(6, 7, 8, 9))) {
		pid <- sprintf("%03d", as.integer(wd_body[[blk[1]]]))
		rid <- d$record_id[match(pid, d$plot_id)]
		for (k in 1:3) {
			val <- as.numeric(wd_body[[blk[k + 1]]])
			keep <- !is.na(rid) & !is.na(val)
			if (!any(keep)) next
			long_list[[length(long_list) + 1]] <- data.frame(
				record_id = rid[keep],
				date = wd_dates[k],
				weed_species = "all weeds",
				weed_count = NA_real_,
				weed_dry_weight = val[keep],
				phytotoxicity_score = NA_real_,
				severity_scale = NA_character_
			)
		}
	}

	rid <- d$record_id[match(sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)), d$plot_id)]
	long_list[[length(long_list) + 1]] <- data.frame(
		record_id = rid,
		date = "2017-06-29",
		weed_species = NA_character_,
		weed_count = NA_real_,
		weed_dry_weight = NA_real_,
		phytotoxicity_score = as.numeric(r1[["Scoring_29/06/17"]]),
		severity_scale = "1-6"
	)

	long <- do.call(rbind, long_list)
	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
