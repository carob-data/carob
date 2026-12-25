# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# dmy_weeds: oven-dry weed biomass at crop harvest (kg/ha)

## DUPLICATE
# About half of the 45 plots in "Aman rice 2016-herbicides trial-SRFSI-WRC-Rajshahi.xlsx"
# repeat, cell for cell, rows of "Aman rice 2016-herbicide trial-SRFSI-WRC-Dinajpur.xlsx"
# (weed counts, straw, grain, panicle length, variety and planting date). That workbook
# also carries Year = 2015, Season = "Bangladesh" and the WRC-Dinajpur coordinates.
# The workbook is therefore not processed.
# Plant height and 1000-grain weight in "Aman rice 2016-herbicide trial-SRFSI-BAU-Bihar.xlsx"
# repeat the 2015 BAU-Bihar columns exactly; those two variables are set to NA for 2016.
# This dataset is NOT a duplicate of hdl_11529_10548058 (the SRFSI weed management
# module): same project, partly the same stations and the same 2015 season, but a
# 4 x 5 herbicide factorial on 10-35 m2 plots instead of the 6-7 treatment module
# on 60-90 m2 plots, with different varieties, plot sizes and yields.

carob_script <- function(path) {

"
8.1-Direct seeded rice weed management-on-station research trials-SRFSI Project-ACIAR-CIMMYT

Dry direct-seeded rice herbicide trials on research stations, comparing pre-emergence and post-emergence weed-control options.
"

issues <- "
	Yield, straw, weed biomass and panicle density are recomputed from the raw weights; the Excel columns are often wrong.
	BAU-Bihar 2015 divides grain weight by the 12% moisture cell instead of the 15 m2 harvest area (yields 25% too high).
	Straw yield is divided by 13.6 m2 in most workbooks while the stated harvest area is 12-35 m2.
	RARS-Tarahara 2016 weed biomass (0.9-2.2 g per 12 m2) is lower than the fresh weed weight in the same rows.
	RARS-Tarahara 2015 straw is a 2-6 unit column labelled oven-dry subsample weight; left out as uninterpretable.
	Plant density is 154-516 plants/m2 at NRRP-Hardinath 2015 and 111-611 at RARS-Tarahara 2015, far above what a 40 kg/ha seed rate can give; kept as reported.
	Season is recorded as Rabi (winter) in most workbooks although seeding is June-August; stored as kharif.
	BAU-Bihar panicle and grain counts are recorded with many decimals and may be derived rather than counted.
	Fertilizer is left out for six workbooks: the amounts per plot on sheet 6 give 267-446 kg N/ha for the plot size stated there (RWRC-Rajshahi 2015 and the three WRC workbooks), or the regime is spread over several rows that cannot be linked to a plot (the two UBKV workbooks).
	One WRC-Dinajpur 2016 plot gives 43.8 t/ha (65677 g grain from 15 m2) and is set to NA.
	The two UBKV workbooks record the establishment method on sheet 4 as Transplanted although the trial is dry direct-seeded rice; kept as recorded (80 records).
	RARS-Tarahara 2016 reports up to 4.1 million tillers/ha; kept as reported.
"

notes <- "
	On-station dry direct-seeded wet-season rice herbicide trials under SRFSI (2015 and 2016), seven research stations in Bangladesh, India and Nepal; 12 workbooks.
	Design: 4 pre-emergence x 5 post-emergence herbicide treatments in 3 replicates; OFRD-Rangpur 2016 instead has 6 herbicide treatments x manual weeding.
	Yield is grain weight per harvested area at the moisture recorded at weighing (yield_moisture); the 14% standardisation in the workbooks is not used.
	Straw is oven-dry (dmy_residue) only where a dry sub-sample is reported, otherwise fresh or sun-dried (fwy_residue).
	Weed biomass is converted to kg/ha from the reported g/m2, or from fresh weight times the dry/fresh sub-sample ratio.
	head_density is only given where panicles were counted per m2 or per 0.4 m2 row length; per-hill counts are left out.
	Excel autofill date series (+1 day per row over all rows of a workbook) are replaced by the first date of the series.
	Dhanusha 2015 sheet 2 says Country Bangladesh while the station NRRP-Hardinath is in Nepal; set to Nepal.
	Coordinates come from sheet 2 for RARS-Tarahara, WRC-Dinajpur and OFRD-Rangpur; the other stations are georeferenced from their names.
	K_fertilizer is NA for NRRP-Hardinath 2015 (2.5 kg K/ha, against 25 kg/ha at the same station in hdl:11529/10548058).
	Days to maturity below 70 (RARS-Tarahara 2016, 44-69) are set to NA; the other stations report 95-128 days.
	Grain weight, grain moisture and 1000-grain weight entered as 0 in five plots of the 2016 workbooks are read as missing.
	NOT PROCESSED
	Sheets 1 (daily rainfall), 3 (land preparation), 5 (crop management), 8 (water ponding), 9 (pesticide applications), 11 (harvest operations), 17 (soil analysis, empty).
	Sheets 12-14 (weed counts and weed biomass at 15, 30-40 and 60-65 DAS): the number of quadrats, the weed groups and the units differ between workbooks.
	Sheet 15 (visual weed control and crop injury scores): empty in all workbooks.
	Sheet 10 (weed, pest and disease scores): empty in all workbooks.
	Sheet 7 is only used to tell whether the trial was irrigated; irrigation amounts are not computed.
	Number of spikelets per panicle, cost of seed, labour and equipment costs, and stubble height.
"

	uri <- "hdl:11529/10548057"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=5,
		data_organization = "CIMMYT;BARI;NARC;UBKV;RDRS;BAUB",
		publication = NA,
		project = "SRFSI",
		design = "split-plot: pre-emergence herbicide main plots, post-emergence herbicide sub-plots, 3 replicates",
		data_type = "experiment",
		treatment_vars = "herbicide_product;weeding_done",
		response_vars = "yield;dmy_residue;fwy_residue;plant_height;seed_weight;head_density;dmy_weeds",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5",
		carob_completion = 70
	)

	# One workbook per station and year. They share the CIMMYT SRFSI template but
	# differ in column positions, in the area the crop, straw and weeds were taken
	# from, and in whether weights are in g or kg, so every workbook needs its own
	# entry. Column positions of the identification columns are given because the
	# data are shifted relative to the header in several workbooks.
	#  grain_area/straw_area/weed_area: m2 the weight in that column refers to (1 = per m2)
	#  grain_kg/straw_kg : TRUE if that column is in kg instead of g
	#  straw_dry : TRUE = oven-dried, FALSE = fresh or sun-dried, NA = not usable
	#  straw_sub : TRUE if a fresh and an oven-dry straw sub-sample are reported
	#  weed_mode : "drym2" g/m2 oven-dry, "sunm2" g/m2 sun-dry, "dryarea" oven-dry g per weed_area,
	#              "freshsub" fresh g per weed_area with a dry/fresh sub-sample, "groups" per-m2
	#              counts and dry weights of grasses, broadleaves and sedges, "none"
	#  pan_mode  : "m2" mean of the panicle block is per m2, "q04" counts from 0.4 m2 of row,
	#              "col" a separate "panicle/m2" column, "none" (per-hill counts, left out)
	#  grain_last: TRUE where the grains-per-panicle block holds a 5-panicle total and a mean
	fi <- data.frame(
		file = c(
			"Aman rice 2015-herbicide trial-DSR-Dhanusha.xlsx",
			"Aman rice 2015-herbicide trial-RARS-Sunsari.xlsx",
			"Aman rice 2015-herbicide trial-RWRC-Rajshahi.xlsx",
			"Aman rice 2015-herbicide trial-SRFSI-BAU-Bihar.xlsx",
			"Aman rice 2015-herbicide trial-UBKV-C'behar.xlsx",
			"Aman rice 2015-herbicide trial-WRC-Dinajpur.xlsx",
			"Aman rice  2016-herbicide trial-SRFSI-OFRD-Rangpur.xlsx",
			"Aman rice 2016-herbicide trial-SRFSI-BAU-Bihar.xlsx",
			"Aman rice 2016-herbicide trial-SRFSI-RARS-Nepal.xlsx",
			"Aman rice 2016-Herbicide trial-SRFSI-UVKV-C'Behar.xlsx",
			"Aman rice 2016-herbicide trial-SRFSI-WRC-Dinajpur.xlsx",
			"Aman rice 2016-herbicides trial-SRFSI-WRC-Rajshahi.xlsx"),
		year = c(2015, 2015, 2015, 2015, 2015, 2015, 2016, 2016, 2016, 2016, 2016, 2016),
		country = c("Nepal", "Nepal", "Bangladesh", "India", "India", "Bangladesh",
			"Bangladesh", "India", "Nepal", "India", "Bangladesh", "Bangladesh"),
		adm1 = c("Madhesh", "Koshi", "Rajshahi", "Bihar", "West Bengal", "Rangpur",
			"Rangpur", "Bihar", "Koshi", "West Bengal", "Rangpur", "Rajshahi"),
		adm2 = c("Dhanusha", "Sunsari", "Rajshahi", "Purnia", "Koch Bihar", "Dinajpur",
			"Rangpur", "Purnia", "Sunsari", "Koch Bihar", "Dinajpur", "Rajshahi"),
		location = c("NRRP Hardinath", "RARS Tarahara", "RWRC Rajshahi", "BAU Purnea",
			"UBKV Pundibari", "WRC Dinajpur", "OFRD Rangpur", "BAU Purnea",
			"RARS Tarahara", "UBKV Pundibari", "WRC Dinajpur", "RWRC Rajshahi"),
		# RARS Tarahara 26 42.367' N 87 16.754' E and WRC Dinajpur 25 44.710' N 88 40.500' E
		# are from sheet 2; OFRD Rangpur 25.72048 89.26385 is from sheet 2 of the 2016 workbook
		latitude = c(26.796, 26.70612, 24.3665, 25.777, 26.4045, 25.74517,
			25.72048, 25.777, 26.70612, 26.4045, 25.74517, 24.3665),
		longitude = c(85.970, 87.27923, 88.6595, 87.475, 89.3885, 88.67500,
			89.26385, 87.475, 87.27923, 89.3885, 88.67500, 88.6595),
		geo_from_source = c(FALSE, TRUE, FALSE, FALSE, FALSE, TRUE,
			TRUE, FALSE, TRUE, FALSE, TRUE, FALSE),
		geo_uncertainty = c(2000, NA, 2000, 3000, 2000, NA, NA, 3000, NA, 2000, NA, 2000),
		geo_source = c("LLM memory", NA, "LLM memory", "LLM memory", "LLM memory", NA,
			NA, "LLM memory", NA, "LLM memory", NA, "LLM memory"),
		rep_col  = c( 6,  6,  5,  6,  6,  4, NA,  6,  6,  6,  4, 16),
		pre_col  = c( 7,  7,  6,  7,  7,  5,  7,  7,  7,  7,  5, 17),
		post_col = c( 8,  8,  7,  8,  8,  6,  9,  8,  8,  8,  6, 18),
		trt_col  = c(11, 11,  8, 11, 11,  7, NA, 11, 11, 11,  9,  8),
		pid_col  = c(13, 13, NA, 13, 13, NA, 13, 13, 13, 13, 11, NA),
		psz_col  = c(12, 12, 12, 12, 12, NA, 12, 12, 12, 12, 10, NA),
		mw_col   = c(NA, NA, NA, NA, NA, NA, 11, NA, NA, NA, NA, NA),
		grain_area = c(15, 15,  1, 15, 35, 15,  2, 15, 12, 35, 15, 15),
		grain_kg   = c(FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
		straw_area = c(15, NA,  1, 15, 35, 13.6, 2, NA, 12, 35, 12.8, 12.8),
		straw_kg   = c(TRUE, NA, FALSE, TRUE, TRUE, TRUE, FALSE, NA, FALSE, FALSE, FALSE, FALSE),
		# label of the straw column to use; several workbooks only filled the column
		# labelled as an oven-dry sub-sample weight, and two have both a kg and a g column
		straw_pat  = c("Fresh Straw wt", NA, "Straw sub sample oven dry", "Fresh Straw wt",
			"^Straw wt", "Fresh Straw wt", "Fresh Straw wt", NA, "Straw sub sample oven dry",
			"^Straw wt", "Fresh Straw wt \\(g", "Fresh Straw wt \\(g"),
		straw_dry  = c(FALSE, NA, TRUE, FALSE, FALSE, FALSE, TRUE, NA, TRUE, FALSE, TRUE, TRUE),
		straw_sub  = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE),
		weed_area  = c(1, NA, 1, 1, 1, 1, 2, NA, 12, NA, 1, 1),
		weed_mode  = c("drym2", "none", "sunm2", "drym2", "drym2", "drym2",
			"freshsub", "none", "dryarea", "none", "groups", "groups"),
		pan_mode = c("q04", "col", "m2", "m2", "none", "q04", "none", "m2", "col", "none", "q04", "q04"),
		grain_last = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE),
		# sheet 6 is only used where the amounts per plot give a sensible rate and the
		# whole regime is on the first row. Left out: RWRC-Rajshahi 2015 and the three WRC
		# workbooks (446 and 267 kg N/ha for the plot size given in sheet 6) and the two
		# UBKV workbooks, which list each product on a different row of the sheet.
		fert_ok = c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
		stringsAsFactors = FALSE
	)
	# the WRC-Rajshahi 2016 workbook repeats the WRC-Dinajpur 2016 rows (see ## DUPLICATE)
	fi <- fi[fi$file != "Aman rice 2016-herbicides trial-SRFSI-WRC-Rajshahi.xlsx", ]

	# active ingredients and doses (g a.i./ha) of the SRFSI protocol. The pre-emergence
	# dose of pendimethalin is named in the workbooks; the other doses are those printed
	# with the same treatment names in the companion dataset hdl:11529/10548058.
	# The dose of pretilachlor (Sofit) is not reported anywhere, so it is left NA.
	herb <- data.frame(
		code = c("PH1", "PH2", "PH3", "PH4", "PO1", "PO2", "PO3", "PO4", "PO5"),
		ai = c("none", "pendimethalin", "oxadiazon", "pretilachlor", "none",
			"bispyribac-sodium", "bispyribac-sodium;pyrazosulfuron",
			"fenoxaprop-p-ethyl;ethoxysulfuron", "fenoxaprop-p-ethyl;halosulfuron-methyl"),
		dose = c(0, 1000, 500, NA, 0, 25, 45, 74, 123),
		stringsAsFactors = FALSE
	)

	# the herbicide treatments are written out in full in some workbooks and as
	# PH./PO. codes in others; this returns the code for either spelling
	hcode <- function(x, pre) {
		x <- tolower(trimws(as.character(x)))
		# an empty pre- or post-emergence cell means that nothing was sprayed
		x[is.na(x)] <- "-"
		out <- rep(NA_character_, length(x))
		if (pre) {
			out[grepl("ph1|no pre|^-$|^no-spray$", x)] <- "PH1"
			out[grepl("ph2|pendi|penda", x)] <- "PH2"
			out[grepl("ph3|oxadiazon", x)] <- "PH3"
			out[grepl("ph4|pretila", x)] <- "PH4"
		} else {
			out[grepl("po1|no post|^-$|^no-spray$", x)] <- "PO1"
			out[grepl("po5|halosulfuron", x)] <- "PO5"
			out[grepl("po4|ethoxysulfuron", x) & is.na(out)] <- "PO4"
			out[grepl("po3|pyrazosulfuron", x) & is.na(out)] <- "PO3"
			out[grepl("po2|bispyribac", x) & is.na(out)] <- "PO2"
		}
		out
	}

	# Excel autofill was dragged down several date columns, adding one day per row
	# over all rows of a workbook; such a series is replaced by its first date
	undrag <- function(x) {
		if (length(x) >= 10 && !anyNA(x) && all(diff(as.Date(x)) == 1)) x <- rep(x[1], length(x))
		x
	}

	one <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		shs <- readxl::excel_sheets(f)
		na <- c("", "-", "--", "NA", "N/A", "na", "n/a", "#DIV/0!", "#VALUE!", "#REF!", "negligible")

		# 16: weed biomass and crop data at harvest. Row "Year" carries the block
		# titles, the next row the column labels within each block.
		r1a <- carobiner::read.excel(f, sheet=grep("16\\.WeedBio", shs, value=TRUE)[1],
				col_names=FALSE, col_types="text", na=na, .name_repair="minimal")
		hr <- which(trimws(as.character(r1a[[1]])) == "Year")[1]
		top <- trimws(as.character(unlist(r1a[hr, ])))
		top[is.na(top)] <- ""
		sub <- trimws(as.character(unlist(r1a[hr+1, ])))
		sub[is.na(sub)] <- ""
		r1b <- r1a[(hr+1):nrow(r1a), ]
		r1b <- r1b[grepl("^20[0-9]{2}$", trimws(as.character(r1b[[1]]))), ]
		n <- nrow(r1b)

		# columns of the block whose title matches "pat", up to the next block title
		blk <- function(pat) {
			starts <- which(nzchar(top))
			j <- starts[grepl(pat, top[starts], ignore.case=TRUE)][1]
			if (is.na(j)) return(integer(0))
			nx <- starts[starts > j]
			j:(if (length(nx)) nx[1] - 1 else ncol(r1b))
		}
		# mean of the repeated measurements of a block. Where the measurements are
		# numbered (1, 2, ... in the label row) only those columns are used, so that
		# averages and other summaries put inside a block are left out.
		blkmean <- function(pat) {
			j <- blk(pat)
			k <- j[grepl("^[0-9]+$", sub[j])]
			if (length(k) && any(!is.na(unlist(r1b[, k, drop=FALSE])))) j <- k
			if (!length(j)) return(rep(NA_real_, n))
			m <- sapply(r1b[, j, drop=FALSE], function(z) as.numeric(z))
			m <- matrix(m, nrow=n)
			m[!is.na(m) & m <= 0] <- NA
			rowMeans(m, na.rm=TRUE)
		}
		# first column whose label matches "pat". The grain and straw columns are not
		# always inside the block their title announces, so the whole label row is searched.
		bcol <- function(pat) {
			k <- which(grepl(pat, sub, ignore.case=TRUE))
			if (!length(k)) return(rep(NA_real_, n))
			as.numeric(r1b[[k[1]]])
		}
		cvec <- function(j) if (is.na(j)) rep(NA_character_, n) else trimws(as.character(r1b[[j]]))

		area <- fi$grain_area[i]
		grain <- bcol("^(Fresh )?Grain wt") * ifelse(fi$grain_kg[i], 1000, 1)
		mc1 <- bcol("(MC%|moisture%) of grain sample ?1")
		mc2 <- bcol("(MC%|moisture%) of grain sample ?2")
		moist <- rowMeans(cbind(mc1, mc2), na.rm=TRUE)
		moist[is.nan(moist)] <- NA
		# RARS-Tarahara 2016 plot 1 has 154 where all other grain moistures are 14-16
		moist[!is.na(moist) & moist > 90] <- moist[!is.na(moist) & moist > 90] / 10

		straw <- if (is.na(fi$straw_pat[i])) rep(NA_real_, n) else bcol(fi$straw_pat[i])
		straw <- straw * ifelse(isTRUE(fi$straw_kg[i]), 1000, 1)
		if (fi$straw_sub[i]) {
			straw <- straw * bcol("Straw sub sample oven dry") / bcol("Straw sub sample fresh")
		}
		straw <- straw / fi$straw_area[i] * 10
		fwy_res <- if (isTRUE(!fi$straw_dry[i])) straw else rep(NA_real_, n)
		dmy_res <- if (isTRUE(fi$straw_dry[i])) straw else rep(NA_real_, n)

		weed_fresh <- rep(NA_real_, n)
		dmy_weeds <- rep(NA_real_, n)
		weed_dens <- rep(NA_real_, n)
		if (fi$weed_mode[i] == "drym2") {
			dmy_weeds <- bcol("(weed.*oven dry|oven dry weed)") * 10
		} else if (fi$weed_mode[i] == "sunm2") {
			# sun-dried weeds still hold moisture, so this is a fresh weight
			weed_fresh <- bcol("weed.*sun dry") * 10
		} else if (fi$weed_mode[i] == "dryarea") {
			dmy_weeds <- bcol("weed.*oven dry") / fi$weed_area[i] * 10
			weed_fresh <- bcol("Weed fresh biomass") / fi$weed_area[i] * 10
		} else if (fi$weed_mode[i] == "freshsub") {
			wf <- bcol("Weed fresh biomass")
			weed_fresh <- wf / fi$weed_area[i] * 10
			dmy_weeds <- wf * bcol("Weed sub sample oven dry") /
				bcol("Weed sub sample fresh") / fi$weed_area[i] * 10
		} else if (fi$weed_mode[i] == "groups") {
			cnt <- cbind(bcol("^Grass no"), bcol("^Broadleaf no"), bcol("^sedge no"))
			dw <- cbind(bcol("^Grass dw"), bcol("^Broadleaf dw"), bcol("^sedge dw"))
			weed_dens <- rowSums(cnt, na.rm=TRUE) * 10000
			weed_dens[rowSums(!is.na(cnt)) == 0] <- NA
			dmy_weeds <- rowSums(dw, na.rm=TRUE) * 10
			dmy_weeds[rowSums(!is.na(dw)) == 0] <- NA
		}

		pan <- switch(fi$pan_mode[i],
			m2 = blkmean("Number of panicles"),
			q04 = blkmean("Number of panicles") / 0.4,
			col = {j <- which(top == "panicle/m2" | sub == "panicle/m2"); as.numeric(r1b[[j[1]]])},
			rep(NA_real_, n))
		jt <- which(top == "Tiller/m2" | sub == "Tiller/m2")
		tiller <- if (length(jt)) as.numeric(r1b[[jt[1]]]) * 10000 else rep(NA_real_, n)

		grains <- if (fi$grain_last[i]) {
				j <- blk("No of grains per panicle"); as.numeric(r1b[[j[length(j)]]])
			} else blkmean("grains per panicle|Filled Grains")
		grains[!is.na(grains) & grains <= 0] <- NA

		# 4: variety, dates, seed rate and plant stand; the same column labels in
		# every workbook, but not in the same positions
		r2a <- carobiner::read.excel(f, sheet=grep("Phenolog", shs, value=TRUE)[1],
				col_names=FALSE, col_types="text", na=na, .name_repair="minimal")
		phr <- which(trimws(as.character(r2a[[1]])) == "Year")[1]
		# the labels of the derived columns (plant density, days to maturity) are one
		# row below the labels of the recorded columns
		ptop <- trimws(as.character(unlist(r2a[phr, ])))
		pnxt <- trimws(as.character(unlist(r2a[phr+1, ])))
		ptop[is.na(ptop)] <- ""
		pnxt[is.na(pnxt)] <- ""
		ptop <- trimws(paste(ptop, pnxt))
		r2b <- r2a[(phr+1):nrow(r2a), ]
		r2b <- r2b[grepl("^20[0-9]{2}$", trimws(as.character(r2b[[1]]))), ]
		pcol <- function(pat) {
			j <- which(grepl(pat, ptop, ignore.case=TRUE))
			if (!length(j) || nrow(r2b) != n) return(rep(NA_character_, n))
			trimws(as.character(r2b[[j[1]]]))
		}
		pdate <- function(pat) undrag(carobiner::parse_dates(pcol(pat), order="dmy"))

		trt <- paste(cvec(fi$pre_col[i]), "+", cvec(fi$post_col[i]))
		pre <- hcode(cvec(fi$pre_col[i]), TRUE)
		post <- hcode(cvec(fi$post_col[i]), FALSE)
		ai <- paste(herb$ai[match(pre, herb$code)], herb$ai[match(post, herb$code)], sep=";")
		ai <- gsub("^none;|;none$", "", ai)
		ai[is.na(pre) | is.na(post)] <- NA
		dose <- (herb$dose[match(pre, herb$code)] + herb$dose[match(post, herb$code)]) / 1000

		mw <- cvec(fi$mw_col[i])
		if (!is.na(fi$mw_col[i])) trt <- paste(trt, "+", mw)
		pid <- cvec(fi$pid_col[i])
		if (all(is.na(pid))) pid <- paste(cvec(fi$rep_col[i]), cvec(fi$trt_col[i]), sep="-")

		data.frame(
			country = fi$country[i],
			adm1 = fi$adm1[i],
			adm2 = fi$adm2[i],
			location = fi$location[i],
			latitude = fi$latitude[i],
			longitude = fi$longitude[i],
			geo_from_source = fi$geo_from_source[i],
			geo_uncertainty = fi$geo_uncertainty[i],
			geo_source = fi$geo_source[i],
			trial_id = paste(fi$year[i], gsub(" ", "_", fi$location[i]), sep="_"),
			plot_id = pid,
			rep = as.integer(sub("^R", "", cvec(fi$rep_col[i]))),
			season = "kharif",
			crop = "rice",
			# OFRD-Rangpur 2016 records the variety only on the first half of the plots
			variety = {v <- gsub(" +", " ", pcol("Variety"))
				if (length(unique(stats::na.omit(v))) == 1) stats::na.omit(v)[1] else v},
			planting_date = pdate("Date of seeding"),
			emergence_date = pdate("Date of 50% plant emergence"),
			flowering_date = pdate("Date of 50% first flower"),
			harvest_date = pdate("Dat[ew] of harvest"),
			planting_method = ifelse(grepl("transplant", pcol("Row seeded"), ignore.case=TRUE),
				"transplanting", "direct seeding"),
			row_spacing = as.numeric(sub("cm$", "", pcol("Row spacing"))),
			seed_rate = as.numeric(pcol("Seedrate")),
			plant_density = replace(as.numeric(pcol("Plant density")) * 10000,
				as.numeric(pcol("Plant density")) <= 0, NA),
			plot_area = as.numeric(cvec(fi$psz_col[i])),
			treatment = trimws(trt),
			herbicide_used = ai != "none",
			herbicide_product = ai,
			herbicide_amount = dose,
			weeding_done = if (is.na(fi$mw_col[i])) rep(NA, n) else grepl("^MW$", mw),
			yield_part = "grain",
			yield = grain / area * 10,
			yield_moisture = moist,
			yield_isfresh = ifelse(is.na(moist), TRUE, NA),
			fwy_residue = fwy_res,
			dmy_residue = dmy_res,
			plant_height = blkmean("Plant height at harvest|Planthight"),
			panicle_length = blkmean("Panicle ?[Ll]ength"),
			seed_weight = bcol("^1000-grain wt"),
			head_density = pan * 10000,
			stem_density = tiller,
			grains_per_spike = grains,
			maturity_days = replace(as.numeric(pcol("maturity *\\(DAS|P\\. *maturity")),
				as.numeric(pcol("maturity *\\(DAS|P\\. *maturity")) <= 0, NA),
			weed_biomass = weed_fresh,
			dmy_weeds = dmy_weeds,
			weed_density = weed_dens,
			stress = "weeds",
			on_farm = FALSE,
			is_survey = FALSE
		)
	}

	d <- do.call(rbind, lapply(seq_len(nrow(fi)), one))

	# sheet 2 holds the soil texture and the land type of each station
	tex <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		s <- carobiner::read.excel(f, sheet="2 - Site information", col_names=FALSE,
				col_types="text", na=c("", "-", "NA", "N/A", "N/a", "n/a"), .name_repair="minimal")
		h <- trimws(as.character(unlist(s[4, ])))
		g <- function(pat) {
			j <- which(grepl(pat, h, ignore.case=TRUE))
			if (!length(j)) return(NA_character_)
			v <- stats::na.omit(trimws(as.character(s[[j[1]]][7:nrow(s)])))
			if (length(v)) v[1] else NA_character_
		}
		data.frame(file=fi$file[i], soil_texture=tolower(g("Soil texture")),
			landscape_position=g("Land type"), stringsAsFactors=FALSE)
	}
	sites <- do.call(rbind, lapply(seq_len(nrow(fi)), tex))
	sites$soil_texture <- gsub("loamy", "loam", sites$soil_texture)
	# HL/MHL/MLL/LL are the standard South Asian land-type classes
	sites$landscape_position <- c(HL="upland", MHL="medium upland", MLL="medium lowland",
		LL="lowland")[toupper(sites$landscape_position)]
	sites$trial_id <- paste(fi$year, gsub(" ", "_", fi$location), sep="_")
	sites <- unique(sites[, c("trial_id", "soil_texture", "landscape_position")])
	stopifnot(!anyDuplicated(sites$trial_id))
	stopifnot(all(d$trial_id %in% sites$trial_id))
	nd <- nrow(d)
	d <- merge(d, sites, by="trial_id", all.x=TRUE)
	stopifnot(nrow(d) == nd)

	# sheet 7 is used only to record whether the trial was irrigated
	irr <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		s <- carobiner::read.excel(f, sheet=grep("Irrigation", readxl::excel_sheets(f), value=TRUE)[1],
				col_names=FALSE, col_types="text", na=c("", "-", "NA", "N/A"), .name_repair="minimal")
		hr <- which(trimws(as.character(s[[1]])) == "Year")[1]
		h <- trimws(as.character(unlist(s[hr, ])))
		j <- which(grepl("Date of irrigation|Area irrigated", h, ignore.case=TRUE))
		b <- s[(hr+1):nrow(s), ]
		b <- b[grepl("^20[0-9]{2}$", trimws(as.character(b[[1]]))), ]
		data.frame(trial_id=paste(fi$year[i], gsub(" ", "_", fi$location[i]), sep="_"),
			irrigated=if (length(j) && nrow(b) && any(!is.na(b[, j]))) TRUE else NA,
			stringsAsFactors=FALSE)
	}
	wat <- unique(do.call(rbind, lapply(seq_len(nrow(fi)), irr)))
	stopifnot(!anyDuplicated(wat$trial_id))
	d <- merge(d, wat, by="trial_id", all.x=TRUE)
	stopifnot(nrow(d) == nd)

	# sheet 6 gives the product, its N-P2O5-K2O grade and the amount per plot for up
	# to five applications; the same fertilizer was applied to every plot of a trial
	fert <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		s <- carobiner::read.excel(f, sheet=grep("Fertilizer", readxl::excel_sheets(f), value=TRUE)[1],
				col_names=FALSE, col_types="text", na=c("", "-", "NA", "N/A"), .name_repair="minimal")
		hr <- which(trimws(as.character(s[[1]])) == "Year")[1]
		h <- trimws(as.character(unlist(s[hr, ])))
		b <- s[(hr+1):nrow(s), ]
		b <- b[grepl("^20[0-9]{2}$", trimws(as.character(b[[1]]))), ]
		psz <- as.numeric(trimws(as.character(b[[which(grepl("^Plot size", h))[1]]])))[1]
		p <- which(grepl("^Product used", h))
		out <- data.frame(trial_id=paste(fi$year[i], gsub(" ", "_", fi$location[i]), sep="_"),
			fertilizer_type=NA_character_, N_fertilizer=NA_real_, P_fertilizer=NA_real_,
			K_fertilizer=NA_real_, stringsAsFactors=FALSE)
		if (!length(p) || is.na(psz) || !nrow(b) || !fi$fert_ok[i]) return(out)
		# amounts are in g per plot; the same fertilizer was given to every plot, so the
		# first row is used. The recorded N-P2O5-K2O grades agree with the product names
		# except at OFRD-Rangpur 2016 (TSP 18 and MOP 21 instead of 46 and 60), so the
		# nutrient contents of terminag values_fertilizer_type.csv are used instead.
		prod <- tolower(trimws(as.character(unlist(b[1, p]))))
		amt <- as.numeric(trimws(as.character(unlist(b[1, p+5])))) / psz * 10
		ft <- ifelse(grepl("urea", prod), "urea",
			ifelse(grepl("dap", prod), "DAP",
			ifelse(grepl("tsp", prod), "TSP",
			ifelse(grepl("ssp|single super", prod), "SSP",
			ifelse(grepl("mop|muriate", prod), "KCl",
			ifelse(grepl("gypsum", prod), "gypsum",
			ifelse(grepl("zn|zinc", prod), "ZnSO4", NA)))))))
		k <- !is.na(amt) & amt > 0 & !is.na(ft)
		if (!any(k)) return(out)
		out$N_fertilizer <- sum(amt[k] * c(urea=.46, DAP=.18, TSP=0, SSP=0, KCl=0, gypsum=0, ZnSO4=0)[ft[k]])
		out$P_fertilizer <- sum(amt[k] * c(urea=0, DAP=.201, TSP=.1923, SSP=.0874, KCl=0, gypsum=0, ZnSO4=0)[ft[k]])
		out$K_fertilizer <- sum(amt[k] * c(urea=0, DAP=0, TSP=0, SSP=0, KCl=.498, gypsum=0, ZnSO4=0)[ft[k]])
		out$fertilizer_type <- paste(unique(ft[k]), collapse=";")
		out
	}
	fert <- unique(do.call(rbind, lapply(seq_len(nrow(fi)), fert)))
	stopifnot(!anyDuplicated(fert$trial_id))
	fert$fertilizer_used <- !is.na(fert$fertilizer_type)
	d <- merge(d, fert, by="trial_id", all.x=TRUE)
	stopifnot(nrow(d) == nd)

	# WRC-Dinajpur 2016 plot 25 has 65677 g grain from 15 m2 (43.8 t/ha) where the
	# other plots of that trial gave 2000-8767 g; an impossible yield, set to NA
	d$yield[!is.na(d$yield) & d$yield > 14000] <- NA

	# five plots of the 2016 workbooks have an empty harvest block: grain weight,
	# grain moisture and 1000-grain weight are all entered as 0. These are missing
	# values, not a crop failure (the weed and phenology columns are filled in)
	i <- !is.na(d$seed_weight) & (d$seed_weight == 0)
	d$yield[i & !is.na(d$yield) & (d$yield == 0)] <- NA
	d$seed_weight[i] <- NA
	d$yield_moisture[!is.na(d$yield_moisture) & (d$yield_moisture == 0)] <- NA

	# plant height and 1000-grain weight of BAU-Bihar 2016 are an exact copy of the
	# 2016 columns of the 2015 workbook, while the counts of the same plots differ
	i <- d$trial_id == "2016_BAU_Purnea"
	d$plant_height[i] <- NA
	d$seed_weight[i] <- NA

	# 44-69 days to maturity is impossible for these rice varieties (others 95-128)
	d$maturity_days[!is.na(d$maturity_days) & (d$maturity_days < 70)] <- NA

	# NRRP-Hardinath 2015 records 5 g muriate of potash per 10 m2 plot, giving
	# 2.5 kg K/ha, where the same station applied 25 kg K/ha in hdl:11529/10548058
	d$K_fertilizer[d$trial_id == "2015_NRRP_Hardinath"] <- NA
	# grain is weighed as harvested, so it is fresh weight where no moisture is known
	d$yield_isfresh[is.na(d$yield_moisture)] <- TRUE

	stopifnot(!anyDuplicated(d[, c("trial_id", "plot_id")]))
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
