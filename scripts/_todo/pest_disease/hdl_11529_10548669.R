# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# herbicide_product_dose: product application rate from the protocol (g or ml formulated product/ha; 0 for checks).
# weed_count: weed count per plot sample for the given weed_species and date (count per sampling unit).
# weed_dry_weight: oven-dry weed biomass per plot sample on the given date (g per sampling unit).

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in beans in El Batán, México (2016)

Effectiveness of herbicides were compared during 2016 in El Batan, Mexico. The results will be used to make recommendations to farmers for weed control.
"

	issues <- "
	Coordinates not in the workbook; CIMMYT El Batan georeferenced from protocol (\"Lote G6, El Batan\").
	Product rates (g or ml/ha) cannot be converted to kg a.i./ha; exact concentrations not stated.
	Protocol notes two 0.50 m x 0.75 m quadrats per plot for weed counts/biomass but does not confirm per-quadrat vs summed; raw sample values kept in long.
	Weed count headers are Spanish field-book abbreviations (Verd, Quint, Golon, Coquillo, etc.); kept as reported pending English species mapping.
	"

	notes <- "
	Missing: K_fertilizer, harvest_date (planting_date is year-only \"2016\").
	Rainfed common bean (cv. Pinto Saltillo) herbicide trial (RCBD, 2 reps, 10 treatments) on 0.75 m permanent beds at CIMMYT El Batan (Lote G6), 2016.
	Grain yield at 12% moisture in yield (yield_moisture = 12, yield_isfresh = TRUE) with yield_dry, dmy_total, dmy_residue, seed_weight, harvest_index.
	Protocol blanket management: 50 kg/ha seed rate (150,000 seeds/ha), 50 kg N/ha urea and 40 kg P2O5/ha (17.47 kg P/ha) TSP pre-sowing.
	Repeated weed counts by species and weed dry weights (two dates) stored in long.
	Not processed: Calculations sheet: test weight, grains per stem, stem dry weight, and single-date 45 DAS summaries already in weed workbooks.
	Not processed: Phytotoxicity scores: listed in protocol but absent from data workbooks.
	"

	uri <- "hdl:11529/10548669"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_done",
		response_vars = "yield;yield_dry;dmy_total;dmy_residue;seed_weight;weed_count;weed_dry_weight",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "DAT-BV101_BEANS-16.xlsx"]
	f2 <- ff[basename(ff) == "DAT-BV101-16-WeedCounts_Bean.xlsx"]
	f3 <- ff[basename(ff) == "DAT-BV101-16-WeedDryWeight_Bean.xlsx"]

	# Read as text because rows below the data table contain treatment labels in Yield_12%H2O
	r1 <- carobiner::read.excel(f1, sheet="Calculations", col_types="text", na=c("", "NA", "."))
	r1 <- r1[!is.na(r1$Rep) & !is.na(r1$Trt), ]

	# Treatment table from protocol BV101-16-C-Bean.docx
	key <- data.frame(
		trt = 1:10,
		treatment = c(
			"unweeded check", "weed free", "Prawl (pendimethalin)",
			"Flex BIW (fomesafen)", "Fusilade (fluazifop-p-butyl)",
			"Fusiflex (fomesafen;fluazifop-p-butyl)", "Pivot (imazethapyr) 500",
			"Pivot (imazethapyr) 400", "Pivot (imazethapyr) 300",
			"Basagran (bentazon, sodium salt)"
		),
		herbicide_product = c(
			"none", "none", "pendimethalin", "fomesafen", "fluazifop-p-butyl",
			"fomesafen;fluazifop-p-butyl", "imazethapyr, ammonium salt",
			"imazethapyr, ammonium salt", "imazethapyr, ammonium salt",
			"bentazon, sodium salt"
		),
		herbicide_product_dose = c(0, 0, 2631, 1000, 1000, 1000, 500, 400, 300, 2000),
		herbicide_used = c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE),
		weeding_done = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
	)

	d <- data.frame(
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		site = "Lote G6",
		# Approximate CIMMYT El Batan research station
		latitude = 19.530,
		longitude = -98.849,
		elevation = 2249,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "CIMMYT El Batan research station",
		trial_id = "El_Batan_2016",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		crop = "common bean",
		variety = "Pinto Saltillo",
		planting_date = "2016",
		yield_part = "seed",
		yield = as.numeric(r1[["Yield_12%H2O"]]),
		yield_moisture = 12,
		yield_isfresh = TRUE,
		yield_dry = as.numeric(r1$Yield_Dry),
		dmy_total = as.numeric(r1$Biomass),
		dmy_residue = as.numeric(r1$Straw),
		seed_weight = as.numeric(r1$Thou),
		harvest_index = as.numeric(r1$HI),
		# Legend specifies days after emergence
		maturity_days = as.numeric(r1$Maturity),
		plot_area = as.numeric(r1$Area),
		plot_width = as.numeric(r1$WidthArea),
		plot_length = as.numeric(r1$LengthArea),
		# Blanket management from protocol BV101-16-C-Bean.docx
		row_spacing = 75,
		seed_rate = 50,
		seed_density = 150000,
		fertilizer_used = TRUE,
		fertilizer_type = "urea;TSP",
		N_fertilizer = 50,
		P_fertilizer = round(40 / 2.29, 2),
		land_prep_method = "permanent beds",
		irrigated = FALSE,
		stress = "weeds",
		on_farm = FALSE,
		is_survey = FALSE,
		trt = as.integer(r1$Trt)
	)
	d <- merge(d, key, by="trt", sort=FALSE)
	d$trt <- NULL
	d$record_id <- as.integer(seq_len(nrow(d)))

	# Repeated weed counts by species
	sh_dates <- c("01-Agost-16"="2016-08-01", "19-Ago-16"="2016-08-19")
	counts <- list()
	for (s in names(sh_dates)) {
		w <- carobiner::read.excel(f2, sheet=s, col_names=FALSE, col_types="text", na=c(".", ""))
		hdr <- which(apply(w, 1, function(z) any(toupper(trimws(as.character(z))) == "PARC")))[1]
		nms <- trimws(as.character(unlist(w[hdr, ])))
		body <- w[(hdr + 1):nrow(w), ]
		parc <- as.integer(trimws(body[[1]]))
		ok <- !is.na(parc)
		body <- body[ok, ]
		parc <- parc[ok]
		for (j in seq_len(ncol(body))[-1]) {
			if (is.na(nms[j]) || !nzchar(nms[j])) next
			val <- as.numeric(trimws(body[[j]]))
			keep <- !is.na(val)
			if (!any(keep)) next
			counts[[length(counts) + 1]] <- data.frame(
				plot_id = sprintf("%03d", parc[keep]),
				date = unname(sh_dates[s]),
				weed_species = nms[j],
				weed_count = val[keep],
				weed_dry_weight = NA_real_
			)
		}
	}

	# Repeated total weed dry weights
	w <- carobiner::read.excel(f3, sheet="WeedDryWeight", col_names=FALSE, col_types="text", na=c(".", ""))
	hdr <- which(apply(w, 1, function(z) any(toupper(trimws(as.character(z))) == "PARC")))[1]
	nms <- trimws(as.character(unlist(w[hdr, ])))
	above <- as.numeric(trimws(unlist(w[hdr - 1, ])))
	body <- w[(hdr + 1):nrow(w), ]
	parc_j <- which(toupper(nms) == "PARC")[1]
	parc <- as.integer(trimws(body[[parc_j]]))
	ok <- !is.na(parc)
	for (j in which(grepl("seco|peso", nms, ignore.case=TRUE))) {
		val <- as.numeric(trimws(body[[j]]))
		keep <- ok & !is.na(val)
		if (!any(keep) || is.na(above[j])) next
		counts[[length(counts) + 1]] <- data.frame(
			plot_id = sprintf("%03d", parc[keep]),
			date = as.character(as.Date(above[j], origin="1899-12-30")),
			weed_species = "all weeds",
			weed_count = NA_real_,
			weed_dry_weight = val[keep]
		)
	}

	long <- do.call(rbind, counts)
	long <- merge(long, d[, c("plot_id", "record_id", "trial_id")], by="plot_id", sort=FALSE)

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
