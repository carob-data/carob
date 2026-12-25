# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# grain_test_weight: grain test (hectoliter) weight, kg/hl

carob_script <- function(path) {

"
Grain yield, grain quality and soil nitrogen data of CIMMYT Elite Spring Wheat lines with the BNI short arm translocation (T3BL.3NsbS) from Leymus racemosus in MEXICO

Grain Yield and Grain Protein data of CIMMYT Elite Spring Wheat lines with the BNI short arm translocation (T3BL.3NsbS) from Leymus racemosus.
"

issues <- "
	El Batán 2023: sowing and harvest dates are not given; sowing was after the first N application on 2023-05-17.
	Toluca 2025, Exp 2: plot data are an exact copy of El Batán 2025, Exp 2; set to NA (24 plots).
	Obregón 2024-25: adds the 100-stem sample to the plot grain weight, as the authors did. Not known if other sites need that.
	Obregón 2024-25: per glutenin tests, plot 91 (Vorobey) is probably Borlaug and plot 28 (Navojoa) probably Roelfs.
	Obregón 2023-24: the first N was applied on 2023-11-15, five weeks before sowing. Correct?
	Same plots as doi:10.71682/10549422 for El Batán 2024 and Obregón 2024-25; the soil N samples differ.
"

notes <- "
	Exp 1: 12 varieties x 4 N rates x 3 reps. Exp 2: Roelfs with and without BNI, ammonium sulfate with DMPP.
	Varieties with '+ Lr#n-SA' carry the BNI translocation from Leymus racemosus.
	El Batán 2023 and Toluca 2023, Exp 2: the variety is from the GID; the sheets only name its parents.
	Harvest index is grain dry weight / total dry weight of 100 stems, as computed by the authors.
	Harvest index and grain moisture are NA where the sample weights are not plausible.
	Grain moisture is from the 100-stem sample (fresh and dry weight).
	S fertilizer is computed from the N rate (ammonium sulfate: 21% N, 24% S).
	Soil NO3 and NH4 are NO3-N and NH4-N; negative values (blank corrected) are set to 0, below -1 to NA.
	Grain quality is not yet available for El Batán 2025 and Toluca 2025.
	NOT PROCESSED: leaf nitrate (ppm; basis not given, and the Obregón values are the same in both years).
	NOT PROCESSED: potential nitrification rate, grain hardness and glutenin alleles.
	NOT PROCESSED: Obregón 2024-25 yields that the authors corrected for disrupted rows (51 plots).
"

	uri <- "hdl:11529/10549316"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "BNI-wheat Future",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;N_fertilizer;nitrification_inhibitor",
		response_vars = "yield;harvest_index;seed_weight;grain_protein;grain_N;heading_days;flowering_days;maturity_days;plant_height;soil_NO3;soil_NH4",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Yield_Trial+_El Batan_2023.xls"]
	f2 <- ff[basename(ff) == "Yield_Trial+_El Batan_2024.xlsx"]
	f3 <- ff[basename(ff) == "Yield_Trial+_El Batan_2025.xlsx"]
	f4 <- ff[basename(ff) == "Yield_Trial+_Obregon_2023_24.xlsx"]
	f5 <- ff[basename(ff) == "Yield_Trial+_Obregon_2024_25.xlsx"]
	f6 <- ff[basename(ff) == "Yield_Trial+_Toluca_2023.xlsx"]
	f7 <- ff[basename(ff) == "Yield_Trial+_Toluca_2024.xlsx"]
	f8 <- ff[basename(ff) == "Yield_Trial+_Toluca_2025.xlsx"]

	# Read all Yield (16), Quality (12 completed), and Soil N (8) sheets up front
	r1y1 <- carobiner::read.excel(f1, sheet="BATAN_YIELD_2023_Exp_1", col_names=FALSE, col_types="text")
	r1y2 <- carobiner::read.excel(f1, sheet="BATAN_YIELD_2023_Exp_2", col_names=FALSE, col_types="text")
	r1q1 <- carobiner::read.excel(f1, sheet="BATAN_QUALITY_2023_Exp_1", col_names=FALSE, col_types="text")
	r1q2 <- carobiner::read.excel(f1, sheet="BATAN_QUALITY_2023_Exp_2", col_names=FALSE, col_types="text")
	r1s  <- carobiner::read.excel(f1, sheet="BATAN_SOIL_N_DATA_2023_Exp_1", col_names=FALSE, col_types="text")

	r2y1 <- carobiner::read.excel(f2, sheet="BATAN_YIELD_2024_Exp_1", col_names=FALSE, col_types="text")
	r2y2 <- carobiner::read.excel(f2, sheet="BATAN_YIELD_2024_Exp_2", col_names=FALSE, col_types="text")
	r2q1 <- carobiner::read.excel(f2, sheet="BATAN_QUALITY_2024_Exp_1", col_names=FALSE, col_types="text")
	r2q2 <- carobiner::read.excel(f2, sheet="BATAN_QUALITY_2024_Exp_2", col_names=FALSE, col_types="text")
	r2s  <- carobiner::read.excel(f2, sheet="BATAN_SOIL_N_DATA_2023_Exp_1&2", col_names=FALSE, col_types="text")

	r3y1 <- carobiner::read.excel(f3, sheet="BATAN_YIELD_2025_Exp_1", col_names=FALSE, col_types="text")
	r3y2 <- carobiner::read.excel(f3, sheet="BATAN_YIELD_2025_Exp_2", col_names=FALSE, col_types="text")
	r3s  <- carobiner::read.excel(f3, sheet="BATAN_SOIL_N_DATA_2025_Exp_1&2", col_names=FALSE, col_types="text")

	r4y1 <- carobiner::read.excel(f4, sheet="YIELD_OBREGON_2023_Exp_1", col_names=FALSE, col_types="text")
	r4y2 <- carobiner::read.excel(f4, sheet="YIELD_OBREGON_2023_Exp_2", col_names=FALSE, col_types="text")
	r4q1 <- carobiner::read.excel(f4, sheet="QUALITY_OBREGON_2023_Exp_1", col_names=FALSE, col_types="text")
	r4q2 <- carobiner::read.excel(f4, sheet="QUALITY_OBREGON_2023_Exp_2", col_names=FALSE, col_types="text")
	r4s  <- carobiner::read.excel(f4, sheet="OBREGO_SOIL_N_DATA_2023_EXP_1&2", col_names=FALSE, col_types="text")

	r5y1 <- carobiner::read.excel(f5, sheet="YIELD_OBREGON_2024_Exp_1", col_names=FALSE, col_types="text")
	r5y2 <- carobiner::read.excel(f5, sheet="YIELD_OBREGON_2024_Exp_2", col_names=FALSE, col_types="text")
	r5q1 <- carobiner::read.excel(f5, sheet="QUALITY_OBREGON_2024_Exp_1", col_names=FALSE, col_types="text")
	r5q2 <- carobiner::read.excel(f5, sheet="QUALITY_OBREGON_2024_Exp_2", col_names=FALSE, col_types="text")
	r5s  <- carobiner::read.excel(f5, sheet="OBREGO_SOIL_N_DATA_2024_EXP_1&2", col_names=FALSE, col_types="text")

	r6y1 <- carobiner::read.excel(f6, sheet="YIELD_TOLUCA_2023_Exp_1", col_names=FALSE, col_types="text")
	r6y2 <- carobiner::read.excel(f6, sheet="YIELD_TOLUCA_2023_Exp_2", col_names=FALSE, col_types="text")
	r6q1 <- carobiner::read.excel(f6, sheet="QUALITY_TOLUCA_2023_Exp_1", col_names=FALSE, col_types="text")
	r6q2 <- carobiner::read.excel(f6, sheet="QUALITY_TOLUCA_2023_Exp_2", col_names=FALSE, col_types="text")
	r6s  <- carobiner::read.excel(f6, sheet="TOLUCA_SOIL_N_DATA_2023_EXP_1&2", col_names=FALSE, col_types="text")

	r7y1 <- carobiner::read.excel(f7, sheet="Yield_Toluca_2024_Exp_1", col_names=FALSE, col_types="text")
	r7y2 <- carobiner::read.excel(f7, sheet="Yield_Toluca_2024_Exp_2", col_names=FALSE, col_types="text")
	r7q1 <- carobiner::read.excel(f7, sheet="Quality_Toluca_2024_Exp_1", col_names=FALSE, col_types="text")
	r7q2 <- carobiner::read.excel(f7, sheet="Quality_Toluca_2024_Exp_2", col_names=FALSE, col_types="text")
	r7s  <- carobiner::read.excel(f7, sheet="N_data_Toluca_2024", col_names=FALSE, col_types="text")

	r8y1 <- carobiner::read.excel(f8, sheet="Yield_Toluca_2025_Exp_1", col_names=FALSE, col_types="text")
	r8y2 <- carobiner::read.excel(f8, sheet="Yield_Toluca_2025_Exp_2", col_names=FALSE, col_types="text")
	r8s  <- carobiner::read.excel(f8, sheet="N_data_Toluca_2025", col_names=FALSE, col_types="text")

	# Parse one Yield sheet (16 sheets across 8 workbooks)
	parse_yield <- function(r, loc, yr, exp, area, add_sample=FALSE) {
		cells <- as.matrix(r)
		cells[] <- trimws(as.character(cells))
		gw <- which(matrix(grepl("Grain weight (g) plot-1", cells, fixed=TRUE), nrow=nrow(cells)), arr.ind=TRUE)
		grow <- gw[1, 1]
		gcol <- gw[1, 2]
		id_names <- c("parentage", "cross name", "f_cross_name", "germplasm name")
		flat <- tolower(cells[1:min(16, nrow(cells)), , drop=FALSE])
		hrow <- NA_integer_; vcol <- NA_integer_
		for (w in id_names) {
			hit <- which(matrix(flat == w, nrow=nrow(flat)), arr.ind=TRUE)
			if (nrow(hit) > 0) { hrow <- hit[1, 1]; vcol <- hit[1, 2]; break }
		}
		hdr <- cells[hrow, ]
		up <- if (hrow > 1) cells[hrow - 1, ] else rep("", ncol(cells))
		top2 <- paste(up, hdr)
		pcol <- match(c("PLOT NO.", "Plot", "PLOT CODE", "Ent"), hdr)
		pcol <- pcol[!is.na(pcol)][1]
		rcol <- match(c("REP", "Rep"), hdr)
		rcol <- rcol[!is.na(rcol)][1]
		sd_col <- which(grepl("Stem weight.*dry", top2, ignore.case=TRUE))[1]
		gd_col <- which(grepl("Grain weight.*dry", top2, ignore.case=TRUE))[1]
		gf_col <- which(grepl("Grain weight.*fresh", top2, ignore.case=TRUE))[1]
		gid_col <- which(tolower(hdr) %in% c("gid", "germplasm code"))[1]
		hd_col <- which(grepl("Heading", top2, ignore.case=TRUE))[1]
		fl_col <- which(grepl("Flowering", top2, ignore.case=TRUE))[1]
		mt_col <- which(grepl("Maturity", top2, ignore.case=TRUE))[1]
		ht_col <- which(grepl("Plant height", top2, ignore.case=TRUE))[1]

		start <- max(hrow, grow) + 1
		if (grepl("bed", cells[start, gcol], ignore.case=TRUE)) start <- start + 1
		dat <- r[start:nrow(r), , drop=FALSE]
		var <- trimws(as.character(dat[[vcol]]))
		ok <- !is.na(var) & nzchar(var) & !(tolower(var) %in% id_names)
		dat <- dat[ok, , drop=FALSE]

		pnum <- as.integer(trimws(dat[[pcol]]))
		g_dry <- as.numeric(dat[[gd_col]])
		g_fresh <- as.numeric(dat[[gf_col]])
		s_dry <- as.numeric(dat[[sd_col]])
		# grain moisture (%) of the 100-stem sample
		moist <- 100 * (1 - g_dry / g_fresh)
		moist[moist < 0 | moist > 15] <- NA
		# the stem weight includes the spikes
		hi <- 100 * g_dry / s_dry
		hi[is.na(moist) | hi > 65] <- NA
		g_plot <- as.numeric(dat[[gcol]])
		if (add_sample) g_plot <- g_plot + g_fresh

		data.frame(
			location = loc,
			year = yr,
			exp = exp,
			trial_id = paste(loc, yr, "exp", exp, sep="_"),
			plot_num = pnum,
			variety_code = sub("^WGE0*", "", sub("\\.0$", "", trimws(dat[[gid_col]]))),
			parentage = trimws(dat[[vcol]]),
			rep_y = if (!is.na(rcol)) as.integer(trimws(dat[[rcol]])) else rep(NA_integer_, nrow(dat)),
			yield = g_plot / area * 10,
			yield_moisture = moist,
			plot_area = area,
			harvest_index = hi,
			heading_days = if (!is.na(hd_col)) as.numeric(trimws(dat[[hd_col]])) else rep(NA_real_, nrow(dat)),
			flowering_days = if (!is.na(fl_col)) as.numeric(trimws(dat[[fl_col]])) else rep(NA_real_, nrow(dat)),
			maturity_days = if (!is.na(mt_col)) as.numeric(trimws(dat[[mt_col]])) else rep(NA_real_, nrow(dat)),
			plant_height = if (!is.na(ht_col)) as.numeric(trimws(dat[[ht_col]])) else rep(NA_real_, nrow(dat))
		)
	}

	# Parse one Quality sheet (12 completed sheets; prefers 12.5% MB / DA7200 NIR protein & N)
	parse_qual <- function(r, loc, yr, exp) {
		cells <- as.matrix(r)
		cells[] <- trimws(as.character(cells))
		top <- cells[1:min(18, nrow(cells)), , drop=FALSE]
		lab_r <- which(apply(top, 1, function(z) any(toupper(z) == "LABNO")))[1]
		# Obregon 2024 Exp 1 puts LABNO on row 1 and data starting on row 5
		dstart <- if (lab_r == 1) 5 else lab_r + 1
		comb <- apply(top[max(1, lab_r - 2):min(dstart - 1, nrow(top)), , drop=FALSE], 2, function(z) paste(z[!is.na(z) & nzchar(z)], collapse=" "))
		pcol <- which(grepl("\\b(PLOT|PARCELA|Ent)\\b", comb, ignore.case=TRUE))[1]
		tw_col <- which(grepl("Test Weight|Kg/hl", comb, ignore.case=TRUE))[1]
		tkw_col <- which(grepl("Thousand Kernel Weight|gr, SeedCount", comb, ignore.case=TRUE))[1]
		# Prefer 12.5% MB column when both Dumas and 12.5% MB exist; otherwise DA7200
		pr_cols <- which(grepl("Protein", comb, ignore.case=TRUE) & !grepl("DUMAS", comb, ignore.case=TRUE))
		pr_col <- tail(pr_cols, 1)
		gn_cols <- which(grepl("Nitrogen", comb, ignore.case=TRUE) & !grepl("DUMAS", comb, ignore.case=TRUE))
		gn_col <- tail(gn_cols, 1)

		dat <- r[dstart:nrow(r), , drop=FALSE]
		pnum <- trimws(dat[[pcol]])
		ok <- !is.na(pnum) & grepl("^[0-9]+$", pnum)
		dat <- dat[ok, , drop=FALSE]
		tw <- trimws(dat[[tw_col]])
		tw[tw == "-"] <- NA_character_
		data.frame(
			trial_id = paste(loc, yr, "exp", exp, sep="_"),
			plot_num = as.integer(trimws(dat[[pcol]])),
			grain_test_weight = as.numeric(tw),
			seed_weight = as.numeric(trimws(dat[[tkw_col]])),
			grain_protein = as.numeric(trimws(dat[[pr_col]])),
			# Grain N % -> mg/g (* 10)
			grain_N = as.numeric(trimws(dat[[gn_col]])) * 10
		)
	}

	# Parse one Soil N sheet (168 plots = Exp 1 + Exp 2) into plot-level management/soil + long topsoil NO3/NH4
	parse_soil <- function(r, loc, yr, fdate_str, sow_fallback=NA_character_) {
		cells <- as.matrix(r)
		cells[] <- trimws(as.character(cells))
		sow_i <- which(grepl("^Sowing", cells[1:12, 1], ignore.case=TRUE))
		har_i <- which(grepl("^Harvest", cells[1:12, 1], ignore.case=TRUE))
		pdate <- if (length(sow_i)) as.character(as.Date(as.numeric(cells[sow_i[1], 2]), origin="1899-12-30")) else sow_fallback
		hdate <- if (length(har_i)) as.character(as.Date(as.numeric(cells[har_i[1], 2]), origin="1899-12-30")) else yr

		hrow <- which(apply(cells[1:20, , drop=FALSE], 1, function(z) any(toupper(z) == "PLOT")))[1]
		hdr <- cells[hrow, ]
		up <- cells[hrow - 1, ]
		dat <- r[(hrow + 1):nrow(r), , drop=FALSE]

		c_ph   <- which(grepl("SOIL pH", hdr, ignore.case=TRUE))[1]
		c_clay <- which(grepl("clay", hdr, ignore.case=TRUE))[1]
		c_sand <- which(grepl("sand", hdr, ignore.case=TRUE))[1]
		c_silt <- which(grepl("silt", hdr, ignore.case=TRUE))[1]
		c_exp  <- which(toupper(hdr) == "EXP")[1]
		c_rep  <- which(toupper(hdr) == "REP")[1]
		c_plt  <- which(toupper(hdr) == "PLOT")[1]
		c_nr   <- which(grepl("^N rate$", up, ignore.case=TRUE))[1]
		c_ft   <- which(grepl("^FERT_TYPE$", up, ignore.case=TRUE))[1]

		plt_raw <- trimws(as.character(dat[[c_plt]]))
		ok <- !is.na(plt_raw) & nzchar(plt_raw)
		dat <- dat[ok, , drop=FALSE]
		plt_raw <- plt_raw[ok]
		exp_v <- trimws(as.character(dat[[c_exp]]))
		pnum <- as.integer(sub("R$", "", plt_raw))
		tid <- paste(loc, yr, "exp", exp_v, sep="_")
		nrate <- as.numeric(trimws(dat[[c_nr]]))
		ftype <- trimws(as.character(dat[[c_ft]]))

		dplot <- data.frame(
			trial_id = tid,
			plot_num = pnum,
			rep = as.integer(trimws(dat[[c_rep]])),
			planting_date = pdate,
			harvest_date = hdate,
			N_fertilizer = nrate,
			S_fertilizer = nrate * 24 / 21,
			N_splits = ifelse(nrate > 0, 2L, NA),
			fertilizer_used = nrate > 0,
			fertilizer_type = ifelse(nrate > 0, "DAS", "none"),
			nitrification_inhibitor = nrate > 0 & ftype == "AS+DMPP",
			fertilizer_date = ifelse(nrate > 0, fdate_str, NA_character_),
			soil_pH = as.numeric(trimws(dat[[c_ph]])),
			soil_clay = as.numeric(trimws(dat[[c_clay]])),
			soil_sand = as.numeric(trimws(dat[[c_sand]])),
			soil_silt = as.numeric(trimws(dat[[c_silt]]))
		)

		# Extract topsoil (0-15 cm) NO3 and NH4 time series into long format
		no3_cols <- which(grepl("^N[0O]3_[0-9]$", up, ignore.case=TRUE))
		nh4_cols <- which(grepl("^NH4_[0-9]$", up, ignore.case=TRUE))
		clean_num <- function(x) {
			x <- trimws(as.character(x))
			x[x %in% c("", ".", "N", "analysis", "ongoing", "NA")] <- NA_character_
			as.numeric(x)
		}
		lblocks <- list()
		for (k in seq_along(no3_cols)) {
			c1 <- no3_cols[k]
			c2 <- nh4_cols[k]
			dt1 <- as.character(as.Date(as.numeric(hdr[c1]), origin="1899-12-30"))
			dt2 <- as.character(as.Date(as.numeric(hdr[c2]), origin="1899-12-30"))
			v1 <- clean_num(dat[[c1]])
			v2 <- clean_num(dat[[c2]])
			if (identical(dt1, dt2)) {
				lblocks[[length(lblocks) + 1]] <- data.frame(
					trial_id = tid, plot_num = pnum, date = dt1,
					depth_top = 0, depth_bottom = 15, soil_NO3 = v1, soil_NH4 = v2
				)
			} else {
				lblocks[[length(lblocks) + 1]] <- data.frame(
					trial_id = tid, plot_num = pnum, date = dt1,
					depth_top = 0, depth_bottom = 15, soil_NO3 = v1, soil_NH4 = NA_real_
				)
				lblocks[[length(lblocks) + 1]] <- data.frame(
					trial_id = tid, plot_num = pnum, date = dt2,
					depth_top = 0, depth_bottom = 15, soil_NO3 = NA_real_, soil_NH4 = v2
				)
			}
		}
		dlong <- do.call(rbind, lblocks)
		dlong <- dlong[!is.na(dlong$soil_NO3) | !is.na(dlong$soil_NH4), ]
		list(plot=dplot, long=dlong)
	}

	dy <- do.call(rbind, list(
		parse_yield(r1y1, "El Batán", "2023", "1", 6.0),
		parse_yield(r1y2, "El Batán", "2023", "2", 6.0),
		parse_yield(r2y1, "El Batán", "2024", "1", 6.0),
		parse_yield(r2y2, "El Batán", "2024", "2", 6.0),
		parse_yield(r3y1, "El Batán", "2025", "1", 6.0),
		parse_yield(r3y2, "El Batán", "2025", "2", 6.0),
		parse_yield(r4y1, "Obregón",  "2023", "1", 6.4),
		parse_yield(r4y2, "Obregón",  "2023", "2", 6.4),
		parse_yield(r5y1, "Obregón",  "2024", "1", 6.4, add_sample=TRUE),
		parse_yield(r5y2, "Obregón",  "2024", "2", 6.4, add_sample=TRUE),
		parse_yield(r6y1, "Toluca",   "2023", "1", 6.08),
		parse_yield(r6y2, "Toluca",   "2023", "2", 6.08),
		parse_yield(r7y1, "Toluca",   "2024", "1", 6.08),
		parse_yield(r7y2, "Toluca",   "2024", "2", 6.08),
		parse_yield(r8y1, "Toluca",   "2025", "1", 6.08),
		parse_yield(r8y2, "Toluca",   "2025", "2", 6.08)
	))

	dq <- do.call(rbind, list(
		parse_qual(r1q1, "El Batán", "2023", "1"),
		parse_qual(r1q2, "El Batán", "2023", "2"),
		parse_qual(r2q1, "El Batán", "2024", "1"),
		parse_qual(r2q2, "El Batán", "2024", "2"),
		parse_qual(r4q1, "Obregón",  "2023", "1"),
		parse_qual(r4q2, "Obregón",  "2023", "2"),
		parse_qual(r5q1, "Obregón",  "2024", "1"),
		parse_qual(r5q2, "Obregón",  "2024", "2"),
		parse_qual(r6q1, "Toluca",   "2023", "1"),
		parse_qual(r6q2, "Toluca",   "2023", "2"),
		parse_qual(r7q1, "Toluca",   "2024", "1"),
		parse_qual(r7q2, "Toluca",   "2024", "2")
	))

	slist <- list(
		parse_soil(r1s, "El Batán", "2023", "2023-05-17;2023-07-11", sow_fallback="2023-05"),
		parse_soil(r2s, "El Batán", "2024", "2024-06-13;2024-07-30"),
		parse_soil(r3s, "El Batán", "2025", "2025-06-21;2025-07-28"),
		parse_soil(r4s, "Obregón",  "2023", "2023-11-15;2024-02-14"),
		parse_soil(r5s, "Obregón",  "2024", "2024-12-03;2025-02-05"),
		parse_soil(r6s, "Toluca",   "2023", "2023-05-22;2023-07-06"),
		parse_soil(r7s, "Toluca",   "2024", "2024-05-23;2024-07-17"),
		parse_soil(r8s, "Toluca",   "2025", "2025-05-27;2025-07-09")
	)
	ds <- do.call(rbind, lapply(slist, `[[`, "plot"))
	dlong <- do.call(rbind, lapply(slist, `[[`, "long"))

	# Toluca 2025 Exp 2 repeats the plot data of El Batan 2025 Exp 2
	i <- dy$trial_id == "Toluca_2025_exp_2"
	dy[i, c("yield", "yield_moisture", "harvest_index", "heading_days", "flowering_days", "maturity_days", "plant_height")] <- NA

	# varieties; the BNI lines are named after their recurrent parent
	bni <- grepl("CSMONO3B", dy$parentage)
	gid <- c("4905617"="ROELFS F2007", "9591998"="ROELFS F2007 + Lr#n-SA")
	dy$variety <- ifelse(bni, NA, dy$parentage)
	dy$variety[bni & grepl("VORB", dy$parentage)] <- "VOROBEY + Lr#n-SA"
	dy$variety[bni & grepl("REDING$", dy$parentage)] <- "BORLAUG100 F2014 + Lr#n-SA"
	dy$variety[bni & grepl("KASUKO", dy$parentage)] <- "KASUKO + Lr#n-SA"
	dy$variety[bni & grepl("ROLF07$", dy$parentage)] <- "ROELFS F2007 + Lr#n-SA"
	dy$variety[bni & grepl("^SONORA", dy$parentage)] <- "SONORA 64 + Lr#n-SA"
	dy$variety[bni & grepl("QUAIU #1$", dy$parentage)] <- "QUAIU #1 + Lr#n-SA"
	dy$variety[bni & grepl("NAVJ07$", dy$parentage)] <- "NAVOJOA M2007 + Lr#n-SA"
	i <- dy$variety_code %in% names(gid)
	dy$variety[i] <- gid[dy$variety_code[i]]
	dy$variety_pedigree <- ifelse(bni, dy$parentage, NA)
	dy$variety_traits <- ifelse(bni, "biological nitrification inhibition", NA)
	dy$parentage <- NULL

	d <- merge(dy, ds, by=c("trial_id", "plot_num"), all.x=TRUE, sort=FALSE)
	d <- merge(d, dq, by=c("trial_id", "plot_num"), all.x=TRUE, sort=FALSE)
	d$rep <- ifelse(!is.na(d$rep), d$rep, d$rep_y)
	d$rep_y <- NULL

	d$country <- "Mexico"
	d$crop <- "wheat"
	d$variety_type <- "spring"
	d$treatment <- paste0(d$variety, ", N", d$N_fertilizer, ifelse(d$nitrification_inhibitor, " + DMPP", ""))
	d$yield_part <- "grain"
	d$plot_id <- paste(d$trial_id, d$plot_num, sep="_")
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE

	geo <- data.frame(
		location = c("El Batán", "Obregón", "Toluca"),
		adm1 = c("México", "Sonora", "México"),
		latitude = c(19.530, 27.371, 19.229),
		longitude = c(-98.847, -109.930, -99.551),
		geo_uncertainty = 1000,
		geo_source = "LLM memory"
	)
	d <- merge(d, geo, by="location", all.x=TRUE, sort=FALSE)
	d$record_id <- seq_len(nrow(d))

	dlong <- merge(dlong, d[, c("trial_id", "plot_num", "record_id")], by=c("trial_id", "plot_num"), sort=FALSE)
	# Aggregate rare duplicate (record_id, date) rows if any (e.g. Toluca 2025 shifted NH4 date)
	dlong <- aggregate(cbind(soil_NO3, soil_NH4) ~ record_id + date + depth_top + depth_bottom,
		data=dlong, FUN=function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm=TRUE), na.action=na.pass)

	d$plot_num <- NULL
	d$year <- NULL
	d$exp <- NULL

	for (v in c("soil_NO3", "soil_NH4")) {
		dlong[[v]][which(dlong[[v]] < -1)] <- NA
		dlong[[v]][which(dlong[[v]] < 0)] <- 0
	}
	dlong <- dlong[!(is.na(dlong$soil_NO3) & is.na(dlong$soil_NH4)), ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
