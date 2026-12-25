# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# dmy_weeds: oven-dry weed biomass at crop harvest (kg/ha). Used in the same way in
# the companion dataset hdl:11529/10548057.

## DUPLICATE
# This dataset is NOT a duplicate of hdl:11529/10548057, although both come from the
# SRFSI project, cover the 2015 wet season and share the stations NRRP Hardinath,
# RWRC/WRC Rajshahi and RARS Tarahara. 10548057 is a replicated 4x5 factorial
# herbicide trial on 10-35 m2 plots; this is an unreplicated 6-7 treatment weed
# management module on 60-90 m2 plots, with different plot sizes, varieties, seeding
# dates and yields. Three stations (NRRP Hardinath, RWRC Rajshahi, RARS Tarahara) ran
# both trials in the 2015 season, but on separate fields: at NRRP Hardinath 10 m2 plots
# of Sukkha Dhan-1 yielding 0.4-2.5 t/ha against 75 m2 plots of Sukkhadhan-2 yielding
# 2.4-3.3 t/ha here, and at RARS Tarahara 15 m2 plots against 60 m2 plots. No plot of
# either dataset repeats a plot of the other.
# Within this dataset, sheet "14. WeedCount & bmass (60 DAS)" of the Rangpur workbook
# repeats the first rows of the same sheet of the Rajshahi workbook (identical species
# names and weights); that sheet is not processed.

carob_script <- function(path) {

"
8.2-Zero tillage rice weed management learning module- -SRFSI Project-ACIAR-CIMMYT

Dry direct-seeded rice in no-till or tilled soil is an alternate option for transplanting rice but due to weed management constraints, farmers hesitate to adopt the direct seeded rice. To address the weed management problems in dry direct seeded rice, different weed management options trial is designed to convince different stakeholders including farmers, input dealers, extension officers, private sectors, researchers, and policymakers.
"

issues <- "
	Yield, straw and weed biomass are recomputed from the recorded weights; the 'Calculation' columns of sheet 16 are often wrong.
	At Rangpur the straw yield formula divides by the oven-dry sub-sample weight in g (150.1) where the straw moisture % was meant, inflating dry straw to 4.2 t/ha instead of 3.5 t/ha.
	The column labelled 'Oven dry weed biomass at harvest (g/m2)' only copies another cell; at Rangpur it is the sub-sample dry weight and at NRRP Hardinath the fresh weight.
	The column labelled 'Panicle density (no./m2)' is the mean number of panicles per hill at NRRP Hardinath, RARS Tarahara and Rangpur; only RWRC Rajshahi counted per m2.
	Each treatment has a single plot per station, so there is no replication and no error term.
	The weedy check (T1) was to be hand-weeded on half of the plot at 35-45 DAS; the measurements are per plot, so the weeded and unweeded halves cannot be separated.
	Season is recorded as Rabi (winter) in the Rangpur workbook although seeding was in July 2015; stored as kharif.
	Sheet 2 of the Rangpur and NRRP Hardinath workbooks gives the country of the fertilizer and irrigation sheets as Bangladesh while the station is in Nepal.
	Plant density at 12 DAS is 309-405 plants/m2 at RARS Tarahara and 131-230 at NRRP Hardinath, far above what a 40-45 kg/ha seed rate can give; kept as reported.
	At Monthona (RDRS farm) the recorded harvest date (2015-11-04) is before the recorded date of 80% physiological maturity (2015-11-08).
	The 15 DAS weed count of RARS Tarahara is dated 16 days before the recorded seeding date.
	The 1000-grain weight of 30-35 g at RARS Tarahara is high for rice; kept as reported.
	The seed rate of 7 kg/ha recorded at Rangpur is far below the 40-45 kg/ha of the other stations and below any dry direct-seeded rice rate; kept as reported.
	The OFRD Rangpur rows of sheet 7 are empty, so it is not known whether that trial was irrigated; the other four were.
	The RWRC Rajshahi workbook records no variety, seeding method, row spacing, seed rate, soil texture or land type.
	The grain moisture of every NRRP Hardinath plot is entered as exactly 14%, which is the target moisture rather than a measurement.
	The N-P2O5-K2O grades on sheet 6 of the Rangpur workbook (TSP 18, MOP 21) do not match the products; the standard nutrient contents are used instead.
"

notes <- "
	On-station dry direct-seeded wet-season rice weed management module under SRFSI (2015), five research stations in Bangladesh and Nepal; 4 workbooks, 31 plots.
	Treatments are combinations of a pre-emergence herbicide (none, pendimethalin 1000 g/ha, oxadiazon 500 g/ha) and a post-emergence herbicide or sequence; NRRP Hardinath has a seventh treatment (bispyribac-sodium followed by ethoxysulfuron).
	Herbicide doses in herbicide_amount are the g a.i./ha printed in the dose columns, summed over the pre- and post-emergence applications.
	Yield is grain weight per harvested area at the moisture recorded at weighing (yield_moisture); the 14% standardisation in the workbooks is not used.
	Straw is oven-dry (dmy_residue) at Rangpur, where a dry sub-sample allows the conversion, and at RARS Tarahara; field- or sun-dried elsewhere and then reported as fwy_residue.
	Weed biomass at harvest is oven-dry (dmy_weeds) where a dry weight or a dry sub-sample is reported, and fresh (weed_biomass) at NRRP Hardinath, where only a fresh weight over a 0.5 m2 area was taken.
	head_density is only given for RWRC Rajshahi and RARS Tarahara, which counted panicles per m2; the per-hill counts of the other stations are left out.
	The long table holds the weed counts of sheet 12 and the counts and fresh and oven-dry weights of sheet 13, for each of grasses, broadleaf weeds and sedges, summed over the quadrats that were measured and converted per ha, plus the weed biomass of all weeds together at crop harvest. DAP is 15 and 35 for sheets 12 and 13, which is the nominal day in their titles and not a computed difference of dates; for the harvest sample it is the harvest date minus the seeding date.
	Coordinates of Monthona (RDRS farm), OFRD Rangpur and RARS Tarahara come from sheet 2; NRRP Hardinath and RWRC Rajshahi are georeferenced from the station names.
	NOT PROCESSED
	Sheets 1 (daily rainfall), 3 (land preparation), 5 (crop management), 8 (water ponding), 9 (pesticide applications), 11 (harvest operations), 17 (soil analysis, empty).
	Sheet 14 (weed counts and biomass by species at 60-65 DAS): the species columns differ between workbooks and the Rangpur sheet repeats the Rajshahi one.
	Sheet 15 (visual weed control and crop injury scores) and sheet 10 (weed, pest and disease scores): empty in all workbooks.
	Sheet 7 is only used to tell whether the trial was irrigated; irrigation amounts are not computed.
	Number of spikelets per panicle, crop height at 30 and 60 DAS, stubble height, and the cost of seed and fertilizer.
"

	uri <- "hdl:11529/10548058"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "CIMMYT;BARI;NARC;RDRS;BAUB",
		publication = NA,
		project = "SRFSI",
		design = "weed management module: 6 treatments (7 at NRRP Hardinath), one plot per treatment and station",
		data_type = "experiment",
		treatment_vars = "herbicide_product",
		response_vars = "yield;dmy_residue;fwy_residue;plant_height;seed_weight;head_density",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5",
		carob_completion = 75
	)

	# the herbicide treatments and their doses, as printed in the dose columns of the
	# workbooks. The same codes are used in hdl:11529/10548057.
	herb <- data.frame(
		code = c("PH1", "PH2", "PH3", "PO1", "PO2", "PO3", "PO4", "PO5", "PO6"),
		ai = c("none", "pendimethalin", "oxadiazon", "none",
			"bispyribac-sodium", "bispyribac-sodium;pyrazosulfuron",
			"fenoxaprop-p-ethyl;ethoxysulfuron", "fenoxaprop-p-ethyl;halosulfuron-methyl",
			"bispyribac-sodium;ethoxysulfuron"),
		dose = c(0, 1000, 500, 0, 25, 45, 74, 123, 43),
		stringsAsFactors = FALSE
	)

	# an empty pre- or post-emergence cell means that nothing was sprayed
	hcode <- function(x, pre) {
		x <- tolower(trimws(as.character(x)))
		x[is.na(x)] <- "-"
		out <- rep(NA_character_, length(x))
		if (pre) {
			out[grepl("ph1|no pre|^-$|^no-spray$", x)] <- "PH1"
			out[grepl("ph2|pendi|penda", x)] <- "PH2"
			out[grepl("ph3|oxadiazon", x)] <- "PH3"
		} else {
			out[grepl("po1|no post|^-$|^no-spray$", x)] <- "PO1"
			out[grepl("po5|halosulfuron", x)] <- "PO5"
			out[grepl("po6|bispyribac fb ethoxysulfuron", x) & is.na(out)] <- "PO6"
			out[grepl("po4|fenoxaprop", x) & is.na(out)] <- "PO4"
			out[grepl("po3|pyrazosulfuron", x) & is.na(out)] <- "PO3"
			out[grepl("po2|bispyribac", x) & is.na(out)] <- "PO2"
		}
		out
	}

	# the station is recorded on every row of every sheet, but not always with the same
	# spelling ("RDRS Farm" on sheet 16 and "Monthona, RDRS farm, Rangpur" on sheet 2),
	# so it is recognised by "key". The Rangpur workbook holds two stations.
	# Coordinates of Monthona, OFRD Rangpur and RARS Tarahara come from sheet 2, the
	# last written as 26 42.276' N 87 16.75' E and converted to decimal degrees.
	st <- data.frame(
		key = c("NRRP", "WRC", "RARS", "RDRS", "OFRD"),
		country = c("Nepal", "Bangladesh", "Nepal", "Bangladesh", "Bangladesh"),
		adm1 = c("Madhesh", "Rajshahi", "Koshi", "Rangpur", "Rangpur"),
		adm2 = c("Dhanusha", "Rajshahi", "Sunsari", "Rangpur", "Rangpur"),
		location = c("NRRP Hardinath", "RWRC Rajshahi", "RARS Tarahara",
			"Monthona RDRS farm", "OFRD Rangpur"),
		latitude = c(26.796, 24.3665, 26.70612, 25.80442, 25.72048),
		longitude = c(85.970, 88.6595, 87.27923, 89.17078, 89.26385),
		geo_from_source = c(FALSE, FALSE, TRUE, TRUE, TRUE),
		geo_uncertainty = c(2000, 2000, NA, NA, NA),
		geo_source = c("LLM memory", "LLM memory", NA, NA, NA),
		stringsAsFactors = FALSE
	)

	# the row of "st" that a station name written on a sheet refers to
	stn <- function(x) {
		sapply(x, function(z) {
			j <- which(sapply(st$key, grepl, x=z, fixed=TRUE))
			if (length(j) == 1) j else NA_integer_
		}, USE.NAMES=FALSE)
	}
	tid <- function(x) paste("2015", gsub(" ", "_", st$location[stn(x)]), sep="_")

	# per workbook: the labels and units of the grain, straw and weed columns of
	# sheet 16, which differ between workbooks although the layout does not.
	#  *_pat  : label of the column(s) to use; the mean is taken over all matches
	#  *_kg   : the weights are in kg rather than g
	#  *_area : the area they refer to, in m2
	#  straw_sub: multiply by the oven-dry/fresh ratio of the straw sub-sample
	#  straw_dry: the result is an oven-dry weight (dmy_residue), else fresh (fwy_residue)
	#  weed_mode: "drym2" an oven-dry weight per m2, "freshsub" a fresh weight over
	#             weed_area with a dry sub-sample, "fresh" a fresh weight only,
	#             "none" nothing usable (RARS Tarahara wrote "negligible")
	#  pan_mode : "m2" the panicle block is counted per m2, "col" a separate
	#             "panicle/m2" column, "none" per-hill counts, which are left out
	fi <- data.frame(
		file = c(
			"Kharif rice 2015-weed management module-Dhanusha.xlsx",
			"Kharif rice 2015-weed management module-Rajshahi.xlsx",
			"Kharif rice 2015-weed management module-Sunsari.xlsx",
			"harif rice 2015-Weed management module-Rangpur.xlsx"),
		grain_pat = c("^Grain wt \\(kg", "^Grain wt \\(kg/harvesting area\\)-sample",
			"^Grain wt \\(kg/harvesting area\\) kg/m2", "^Grain wt \\(g"),
		grain_kg = c(TRUE, FALSE, TRUE, FALSE),
		grain_area = c(75, 1, 1, 15),
		straw_pat = c("^Fdry Straw wt", "^Fresh Straw wt",
			"^Straw sub sample oven dry wt", "^Fresh Straw wt"),
		straw_kg = c(TRUE, FALSE, TRUE, TRUE),
		straw_area = c(75, 1, 1, 15),
		straw_sub = c(FALSE, FALSE, FALSE, TRUE),
		straw_dry = c(FALSE, FALSE, TRUE, TRUE),
		weed_mode = c("fresh", "drym2", "none", "freshsub"),
		weed_area = c(0.5, 1, NA, 15),
		pan_mode = c("none", "m2", "col", "none"),
		stringsAsFactors = FALSE
	)

	na <- c("", "-", "--", "NA", "N/A", "na", "n/a", "none",
		"#DIV/0!", "#VALUE!", "#REF!", "negligible")

	one <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		shs <- readxl::excel_sheets(f)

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
		# mean of the repeated measurements of a block. Only the columns numbered
		# 1, 2, ... in the label row are used, so that the averages that some
		# workbooks put inside a block are left out. The RARS Tarahara workbook puts
		# the two panicle counts inside the plant height block without a title of
		# their own, so the numbering is followed only while it keeps rising.
		blkmean <- function(pat) {
			j <- blk(pat)
			k <- j[grepl("^[0-9]+$", sub[j])]
			if (length(k) > 1) {
				v <- as.integer(sub[k])
				k <- k[c(TRUE, cumprod(diff(v) > 0) > 0)]
			}
			if (length(k) && any(!is.na(unlist(r1b[, k, drop=FALSE])))) j <- k
			if (!length(j)) return(rep(NA_real_, n))
			m <- matrix(sapply(r1b[, j, drop=FALSE], as.numeric), nrow=n)
			m[!is.na(m) & m <= 0] <- NA
			rowMeans(m, na.rm=TRUE)
		}
		# mean of all columns whose label matches "pat"; the grain and straw columns
		# are not always inside the block their title announces
		bcol <- function(pat) {
			k <- which(grepl(pat, sub, ignore.case=TRUE))
			if (!length(k)) return(rep(NA_real_, n))
			m <- matrix(sapply(r1b[, k, drop=FALSE], as.numeric), nrow=n)
			rowMeans(m, na.rm=TRUE)
		}
		cvec <- function(j) trimws(as.character(r1b[[j]]))

		nan0 <- function(x) {x[is.nan(x)] <- NA; x}

		grain <- nan0(bcol(fi$grain_pat[i])) * ifelse(fi$grain_kg[i], 1000, 1)
		mc1 <- bcol("(MC%|moisture%) of grain sample ?1")
		mc2 <- bcol("(MC%|moisture%) of grain sample ?2")
		moist <- nan0(rowMeans(cbind(mc1, mc2), na.rm=TRUE))

		straw <- nan0(bcol(fi$straw_pat[i])) * ifelse(fi$straw_kg[i], 1000, 1)
		if (fi$straw_sub[i]) {
			straw <- straw * bcol("Straw sub sample oven dry wt") /
				bcol("Straw sub sample fresh wt")
		}
		straw <- straw / fi$straw_area[i] * 10

		weed_fresh <- rep(NA_real_, n)
		dmy_weeds <- rep(NA_real_, n)
		if (fi$weed_mode[i] == "drym2") {
			dmy_weeds <- nan0(bcol("Weed +oven dry biomass")) * 10
		} else if (fi$weed_mode[i] == "fresh") {
			weed_fresh <- nan0(bcol("^Weed fresh biomass")) / fi$weed_area[i] * 10
		} else if (fi$weed_mode[i] == "freshsub") {
			wf <- nan0(bcol("^Weed fresh biomass"))
			weed_fresh <- wf / fi$weed_area[i] * 10
			dmy_weeds <- wf * bcol("Weed sub sample oven dry biomass") /
				bcol("Weed sub sample fresh biomass") / fi$weed_area[i] * 10
		}

		# at RARS Tarahara the two per-m2 panicle counts sit just left of the cell
		# that holds their heading, inside the plant height block
		pan <- switch(fi$pan_mode[i],
			m2 = blkmean("Number of panicles"),
			col = {j <- which(top == "panicle/m2" | sub == "panicle/m2")[1]
				m <- matrix(sapply(r1b[, (j-2):(j-1), drop=FALSE], as.numeric), nrow=n)
				rowMeans(m, na.rm=TRUE)},
			rep(NA_real_, n))

		# 4: variety, dates, seed rate and plant stand. The labels of the derived
		# columns are one row below the labels of the recorded columns.
		r2a <- carobiner::read.excel(f, sheet=grep("Phenolog", shs, value=TRUE)[1],
				col_names=FALSE, col_types="text", na=na, .name_repair="minimal")
		phr <- which(trimws(as.character(r2a[[1]])) == "Year")[1]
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
		pdate <- function(pat) carobiner::parse_dates(pcol(pat), order="dmy")

		pre <- hcode(cvec(7), TRUE)
		post <- hcode(cvec(9), FALSE)
		ai <- paste(herb$ai[match(pre, herb$code)], herb$ai[match(post, herb$code)], sep=";")
		ai <- gsub("^none;|;none$", "", ai)
		ai[is.na(pre) | is.na(post)] <- NA
		dose <- (herb$dose[match(pre, herb$code)] + herb$dose[match(post, herb$code)]) / 1000

		# the Rangpur workbook holds two stations; the other three hold one each
		k <- stn(cvec(5))
		stopifnot(!anyNA(k))

		data.frame(
			country = st$country[k],
			adm1 = st$adm1[k],
			adm2 = st$adm2[k],
			location = st$location[k],
			latitude = st$latitude[k],
			longitude = st$longitude[k],
			geo_from_source = st$geo_from_source[k],
			geo_uncertainty = st$geo_uncertainty[k],
			geo_source = st$geo_source[k],
			trial_id = paste("2015", gsub(" ", "_", st$location[k]), sep="_"),
			plot_id = cvec(12),
			season = "kharif",
			crop = "rice",
			variety = {v <- gsub(" +", " ", pcol("Variety"))
				if (length(unique(stats::na.omit(v))) == 1) stats::na.omit(v)[1] else v},
			planting_date = pdate("Date of seeding"),
			emergence_date = pdate("Date of 50% plant emergence"),
			flowering_date = pdate("Date of 50% first flower"),
			harvest_date = pdate("Dat[ew] of harvest"),
			planting_method = "direct seeding",
			row_spacing = as.numeric(pcol("Row spacing")),
			seed_rate = as.numeric(pcol("Seedrate")),
			plant_density = as.numeric(pcol("Plant density")) * 10000,
			plot_area = as.numeric(cvec(11)),
			treatment = paste(cvec(6), ai),
			herbicide_used = ai != "none",
			herbicide_product = ai,
			herbicide_amount = dose,
			yield_part = "grain",
			yield = grain / fi$grain_area[i] * 10,
			yield_moisture = moist,
			yield_isfresh = ifelse(is.na(moist), TRUE, NA),
			fwy_residue = if (fi$straw_dry[i]) rep(NA_real_, n) else straw,
			dmy_residue = if (fi$straw_dry[i]) straw else rep(NA_real_, n),
			plant_height = blkmean("Plant height at harvest"),
			seed_weight = bcol("^1000-grain wt"),
			head_density = pan * 10000,
			grains_per_spike = blkmean("No of grains per panicle"),
			maturity_days = as.numeric(pcol("Physiological maturity \\(DAS")),
			stress = "weeds",
			# the weed biomass at harvest goes into the long table, together with the
			# weed counts at 15 and 35 DAS
			weed_fresh = weed_fresh,
			weed_dry = dmy_weeds,
			on_farm = FALSE,
			is_survey = FALSE
		)
	}

	d <- do.call(rbind, lapply(seq_len(nrow(fi)), one))
	nd <- nrow(d)
	stopifnot(nd == 31)

	# sheet 2 holds the soil texture, the land type and the crop grown in the last rabi
	# season. Its block titles are on row 4 and its column labels on row 5; the data
	# start on row 7, one row per plot.
	site <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		s <- carobiner::read.excel(f, sheet="2 - Site information", col_names=FALSE,
				col_types="text", na=na, .name_repair="minimal")
		h <- trimws(paste(ifelse(is.na(unlist(s[4, ])), "", trimws(as.character(unlist(s[4, ])))),
			ifelse(is.na(unlist(s[5, ])), "", trimws(as.character(unlist(s[5, ]))))))
		b <- s[7:nrow(s), ]
		b <- b[!is.na(b[[5]]), ]
		g <- function(pat) {
			j <- which(grepl(pat, h, ignore.case=TRUE))
			if (!length(j)) return(rep(NA_character_, nrow(b)))
			trimws(as.character(b[[j[1]]]))
		}
		data.frame(station=trimws(as.character(b[[5]])),
			soil_texture=tolower(g("Soil texture")),
			landscape_position=g("Land type"),
			previous_crop=tolower(g("Crop grown")), stringsAsFactors=FALSE)
	}
	sites <- do.call(rbind, lapply(seq_len(nrow(fi)), site))
	sites$soil_texture <- gsub("loamy", "loam", sites$soil_texture)
	# HL/MHL/MLL/LL are the standard South Asian land-type classes
	sites$landscape_position <- c(HL="upland", MHL="medium upland", MLL="medium lowland",
		LL="lowland")[toupper(sites$landscape_position)]
	sites$trial_id <- tid(sites$station)
	sites <- unique(sites[, c("trial_id", "soil_texture", "landscape_position", "previous_crop")])
	stopifnot(!anyDuplicated(sites$trial_id))
	stopifnot(all(sites$trial_id %in% d$trial_id))
	d <- merge(d, sites, by="trial_id", all.x=TRUE)
	stopifnot(nrow(d) == nd)

	# sheet 7 is used only to record whether the trial was irrigated. RARS Tarahara
	# records the area and the times of each irrigation but not its date, and the
	# OFRD Rangpur rows are empty.
	irr <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		s <- carobiner::read.excel(f, sheet=grep("Irrigation", readxl::excel_sheets(f), value=TRUE)[1],
				col_names=FALSE, col_types="text", na=na, .name_repair="minimal")
		hr <- which(trimws(as.character(s[[1]])) == "Year")[1]
		h <- trimws(as.character(unlist(s[hr, ])))
		j <- which(grepl("Date of irrigation|Area irrigated", h, ignore.case=TRUE))
		b <- s[(hr+1):nrow(s), ]
		b <- b[grepl("^20[0-9]{2}$", trimws(as.character(b[[1]]))), ]
		if (!length(j) || !nrow(b)) return(NULL)
		data.frame(trial_id=tid(trimws(as.character(b[[5]]))),
			irrigated=ifelse(rowSums(!is.na(b[, j, drop=FALSE])) > 0, TRUE, NA),
			stringsAsFactors=FALSE)
	}
	wat <- do.call(rbind, lapply(seq_len(nrow(fi)), irr))
	wat <- stats::aggregate(list(irrigated=wat$irrigated), list(trial_id=wat$trial_id),
		function(z) if (any(z, na.rm=TRUE)) TRUE else NA)
	stopifnot(!anyDuplicated(wat$trial_id))
	d <- merge(d, wat, by="trial_id", all.x=TRUE)
	stopifnot(nrow(d) == nd)

	# sheet 6 gives the product, its N-P2O5-K2O grade and the amount in g per plot for
	# up to six applications. The same fertilizer was applied to every plot of a trial,
	# and only the first row carries the amounts, so that row is used.
	fert <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		s <- carobiner::read.excel(f, sheet=grep("Fertilizer", readxl::excel_sheets(f), value=TRUE)[1],
				col_names=FALSE, col_types="text", na=na, .name_repair="minimal")
		hr <- which(trimws(as.character(s[[1]])) == "Year")[1]
		h <- trimws(as.character(unlist(s[hr, ])))
		b <- s[(hr+1):nrow(s), ]
		b <- b[grepl("^20[0-9]{2}$", trimws(as.character(b[[1]]))), ]
		psz <- as.numeric(trimws(as.character(b[[which(grepl("^Plot size", h))[1]]])))
		p <- which(grepl("^Product used", h))
		tt <- tid(trimws(as.character(b[[5]])))
		# the first row of each station carries the whole regime
		r <- match(unique(tt), tt)
		do.call(rbind, lapply(r, function(z) {
			prod <- tolower(trimws(as.character(unlist(b[z, p]))))
			# the amount in g per plot is the sixth column of each product block
			amt <- as.numeric(trimws(as.character(unlist(b[z, p+5])))) / psz[z] * 10
			ft <- ifelse(grepl("urea", prod), "urea",
				ifelse(grepl("dap", prod), "DAP",
				ifelse(grepl("tsp", prod), "TSP",
				ifelse(grepl("mop|muriate", prod), "KCl",
				ifelse(grepl("gypsum", prod), "gypsum",
				ifelse(grepl("zn|zinc", prod), "ZnSO4", NA))))))
			k <- !is.na(amt) & amt > 0 & !is.na(ft)
			data.frame(trial_id = tt[z],
				fertilizer_type = paste(unique(ft[k]), collapse=";"),
				N_fertilizer = sum(amt[k] * c(urea=.46, DAP=.18, TSP=0, KCl=0, gypsum=0, ZnSO4=0)[ft[k]]),
				P_fertilizer = sum(amt[k] * c(urea=0, DAP=.201, TSP=.1923, KCl=0, gypsum=0, ZnSO4=0)[ft[k]]),
				K_fertilizer = sum(amt[k] * c(urea=0, DAP=0, TSP=0, KCl=.498, gypsum=0, ZnSO4=0)[ft[k]]),
				stringsAsFactors=FALSE)
		}))
	}
	fert <- do.call(rbind, lapply(seq_len(nrow(fi)), fert))
	fert$fertilizer_used <- TRUE
	stopifnot(!anyDuplicated(fert$trial_id))
	d <- merge(d, fert, by="trial_id", all.x=TRUE)
	stopifnot(nrow(d) == nd)
	stopifnot(!anyNA(d$fertilizer_type))

	stopifnot(!anyDuplicated(d[, c("trial_id", "plot_id")]))

	# sheets 12 and 13 hold the weed counts (and, on sheet 13, the fresh and oven-dry
	# weights) of four quadrats, for grasses, broadleaf weeds and sedges separately.
	# The layout is the same in all four workbooks.
	# totals over the quadrats of one weed group, converted per ha. "cols" gives the
	# columns of the group, "qa" the area of one quadrat and "fac" the conversion.
	tot <- function(b, cols, qa, fac) {
		if (!length(cols)) return(rep(NA_real_, nrow(b)))
		m <- matrix(sapply(b[, cols, drop=FALSE], as.numeric), nrow=nrow(b))
		# several workbooks weighed only two of the four quadrats, so the area the
		# total refers to is the area of the quadrats that were actually measured
		nq <- rowSums(!is.na(m))
		out <- rowSums(m, na.rm=TRUE) / (nq * qa) * fac
		out[nq == 0] <- NA
		out
	}
	grp <- c("grasses", "broadleaf weeds", "sedges")

	# sheet 12: four quadrats, a count of grasses, broadleaf weeds and sedges in each
	w12 <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		s <- carobiner::read.excel(f, sheet=grep("12\\.weed count", readxl::excel_sheets(f), value=TRUE)[1],
				col_names=FALSE, col_types="text", na=na, .name_repair="minimal")
		b <- s[grepl("^20[0-9]{2}$", trimws(as.character(s[[1]]))), ]
		lab <- trimws(as.character(unlist(s[which(apply(s, 1,
			function(z) any(grepl("No\\. of grasses", z))))[1], ])))
		qa <- as.numeric(trimws(as.character(b[[13]])))
		do.call(rbind, lapply(1:3, function(g) data.frame(
			station = trimws(as.character(b[[5]])),
			plot_id = trimws(as.character(b[[12]])),
			DAP = 15L,
			weed_species = grp[g],
			weed_density = tot(b, which(lab == c("No. of grasses", "No. of broad leaf",
				"No. of sedges")[g]), qa, 10000),
			weed_biomass = NA_real_,
			dmy_weeds = NA_real_,
			stringsAsFactors = FALSE)))
	}

	# sheet 13: four quadrats, a count and an oven-dry weight (also a fresh weight in
	# three of the four workbooks) of each weed group. The group name stands above the
	# first column of the group and the measurement below it.
	w13 <- function(i) {
		f <- ff[basename(ff) == fi$file[i]]
		s <- carobiner::read.excel(f, sheet=grep("13\\.weedCount", readxl::excel_sheets(f), value=TRUE)[1],
				col_names=FALSE, col_types="text", na=na, .name_repair="minimal")
		b <- s[grepl("^20[0-9]{2}$", trimws(as.character(s[[1]]))), ]
		mr <- which(apply(s, 1, function(z) any(grepl("^Number$", trimws(z)))))[1]
		mea <- trimws(as.character(unlist(s[mr, ])))
		gnm <- trimws(as.character(unlist(s[mr-1, ])))
		# the group name is written once and applies until the next one
		for (j in seq_along(gnm)) if (j > 1 && is.na(gnm[j])) gnm[j] <- gnm[j-1]
		gnm <- tolower(gnm)
		qa <- as.numeric(trimws(as.character(b[[13]])))
		pick <- function(g, m) which(!is.na(mea) & mea == m
			& grepl(c("grass", "leaf", "sedge")[g], gnm))
		do.call(rbind, lapply(1:3, function(g) data.frame(
			station = trimws(as.character(b[[5]])),
			plot_id = trimws(as.character(b[[12]])),
			DAP = 35L,
			weed_species = grp[g],
			weed_density = tot(b, pick(g, "Number"), qa, 10000),
			weed_biomass = tot(b, pick(g, "Fresh wt (g)"), qa, 10),
			dmy_weeds = tot(b, pick(g, "Dry wt (g)"), qa, 10),
			stringsAsFactors = FALSE)))
	}
	long <- rbind(
		do.call(rbind, lapply(seq_len(nrow(fi)), w12)),
		do.call(rbind, lapply(seq_len(nrow(fi)), w13)))
	long$trial_id <- tid(long$station)
	long$station <- NULL
	# the weed biomass at crop harvest is a single sample of all weeds together
	harv <- data.frame(plot_id=d$plot_id, DAP=as.integer(round(as.numeric(
			as.Date(d$harvest_date) - as.Date(d$planting_date)))),
		weed_species="all weeds", weed_density=NA_real_, weed_biomass=d$weed_fresh,
		dmy_weeds=d$weed_dry, trial_id=d$trial_id, stringsAsFactors=FALSE)
	long <- rbind(long, harv)
	d$weed_fresh <- NULL
	d$weed_dry <- NULL
	long <- long[rowSums(!is.na(long[, c("weed_density", "weed_biomass", "dmy_weeds")])) > 0, ]
	long <- long[, c("trial_id", "plot_id", "DAP", "weed_species",
		"weed_density", "weed_biomass", "dmy_weeds")]
	stopifnot(!anyDuplicated(long[, c("trial_id", "plot_id", "DAP", "weed_species")]))
	stopifnot(all(paste(long$trial_id, long$plot_id) %in% paste(d$trial_id, d$plot_id)))

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
