# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper: Islam et al. 2019 (doi:10.1016/j.fcr.2019.04.005), 8 districts; Purnea rice 4.17 (RW), 4.3 t/ha (RM); data mean 4.3.
# On-farm, farmers as replicates: CT puddled transplanted (T1), ZT direct seeded (T3), unpuddled transplanted (T4) rice.
# 17 workbooks (5 nodes, 2014-2017): 715 plots in 290 fields; sheets joined on workbook and row order (plot sizes agree in all sheets).
# Empty sheets: water ponding, weeds/pests/diseases, soil analysis, kernel weights, general notes.
# Irrigation events (date, start and end time) in the long table; costs from the sheets' INR/ha columns.

## ISSUES
# 2017 Katheli and Dogachi management sheets are 2016 copies (irrigation times identical to the minute); Puranigarel partly.
# Rows identical to the same row of the previous year (dates ignored; whole sheet if >80%) set NA: fertilizer, irrigation, weeding, herbicide.
# 2017 Puranigarel straw and 2017 Dogachi/Puranigarel/Tikapatti rainfall equal 2016; not used.
# 2017 Puranigarel phenology sheet has 2016 dates (not updated); dates set NA. Farmer names shift in rows 25-30; plot sizes agree.
# Pesticide cost header says Tk/ha in some workbooks (Bangladesh template); taken as INR/ha.
# Some serial dates are day-month swapped; swapped back when closer to the column's text dates or to May-Dec.
# Treatment numbers differ in 2014 (T4 = ZTDSR); establishment taken from the treatment code instead.
# "ZT" (2016) assigned by treatment number (T3 DSR, T4 UPTPR); "FP" taken as T1. Check.
# Rabi tillage for 2016-17 (codes without suffix) taken from paper Table 2 (T1 CT, T3/T4 ZT).
# 2016 Udaynagar farmers 3-21 lie near 25.55N 87.23E, ~40 km from other Udaynagar fields; kept.
# 101 plots (2014, 2015 Puranigarel, some 2015-17 fields) without coordinates; node mean used.
# Paper: five 6 m2 quadrats, sun-dried, 12% moisture; data: five 1.2 m2 samples. yield_moisture 12, yield_isfresh FALSE.
# 2017 grain sheets (except Puranigarel) have biomass in the straw column; straw left NA there.
# Straw and biomass are sun-dried, stored as dmy_residue and dmy_total; not oven-dry.
# Plant counts per m of row: plants or hills not stated; stored as plant_density.
# Rainfall: blank days left out (no rain or not recorded?); Oct-Dec columns left out (year unclear).
# 4 plots with planting date but yield 0 (failure?); kept. Yield 0 on otherwise empty rows set NA.
# Likely data errors kept: N up to 460 kg/ha on small 2017 Puranigarel/Udaynagar plots; flowering after maturity (2 plots).
# Five grain sample weights per plot not stored (long-table key clash with plant counts). Add?
# Rows without treatment and 103 plots without any measurement dropped; 48 plots without yield kept.

## NEW VARIABLES
# stubble_height: height of rice stubble left in the plot, cm (checked: stubble, residue, plant_height, cut)
# rabi_land_prep_method: tillage of the following rabi crop, a treatment factor (checked: land_prep_method, previous_crop, rotation)

## NOT PROCESSED
# Labour and time columns of all operation sheets (no terminag variable for land preparation or harvest labour); product prices.
# Land preparation fuel (L/ha) and threshing cost (mostly empty).
# Site sheet: previous seasons' fertilizer, manure and yields (farmer recall); land type and soil problem empty.
# Phenology sheet: 100% emergence date, row/broadcast flag (all 1), calculated DAS columns.
# Fertilizer, irrigation, pesticide sheets: calculated totals (recomputed here from the applications).
# Irrigation: area irrigated, container filling times, pump discharge (inputs of the authors' ha-cm, which is used).
# Biomass samples sheet: layouts shift between workbooks; straw and biomass taken from the grain sheet.
# Grain sheet: five sample weights (g/1.2 m2), harvest index (computed).
# Harvest operations: dates (harvest date from phenology sheet used) and threshing implement.
# Output price sheet: straw price (INR/kg). "Julian Days" sheets (lookup tables).

carob_script <- function(path) {

"
1.4-Kharif (summer) rice-all nodes-Long term trial (LT)-Purnea-Bihar

Long-term farmers’ participatory researchers managed trails aimed to improve the productivity, profitability, and sustainability of smallholder agriculture in the EGP by activities carried out to address the objectives:
1.	Understand farmer circumstances with respect to cropping systems, natural and economic resources base, livelihood strategies, and capacity to bear risk and undertake technological innovation.
2.	Develop with farmers more productive and sustainable technologies that are resilient to climate risks and profitable for small holders.
3.	Facilitate widespread adoption of sustainable, resilient, and more profitable farming systems.
"

	uri <- "hdl:11529/10547958"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method;planting_method;rabi_land_prep_method",
		response_vars = "yield;dmy_residue;dmy_total",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_LLM = "Claude Opus 5.5",
		carob_date = "2026-12-01",
		carob_completion = 80,
		carob_effort = 1.5
	)

	ff <- ff[grepl("xlsx$", ff)]                 # 17 workbooks, one per node and year
	f15u <- ff[grepl("2015-LT-Udaynagar", ff)]   # its pesticide sheet lacks 3 id columns

## each r binds one sheet of all workbooks; "file" is the workbook
	r1 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("Daily rainfall", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))         # daily rainfall per node
	r2 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("Site information", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))        # plots, treatments, coordinates, field history
	r3 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("Land Prep", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))               # land preparation and planting operations
	r4 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("Stand counts", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))            # variety, seeding, plant counts, phenology
	r5 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("^5-? ?Crop Mgmt", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))     # crop management operations (weeding)
	r6 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("^6 ?- ?Fertili", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))      # fertilizer applications
	r7 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("^7 ?- ?Irrigation", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))  # irrigation events and water applied
	r9 <- do.call(carobiner::bindr, lapply(ff[ff != f15u], function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("^9 ?- ?Pesticide", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))  # pesticide applications
	r9b <- data.frame(file=basename(f15u), carobiner::read.excel(f15u, sheet="9 - Pesticide applications", col_names=FALSE, col_types="text", na=c("", "NA")))   # pesticide applications, 2015 Udaynagar
	r11 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("Harvest operations", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))   # harvest and threshing operations
	r14 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("Grain Harvest", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))        # grain samples, grain and straw yield
	r16 <- do.call(carobiner::bindr, lapply(ff, function(f) data.frame(file=basename(f), carobiner::read.excel(f, sheet=grep("^16-output", readxl::excel_sheets(f), value=TRUE)[1], col_names=FALSE, col_types="text", na=c("", "NA")))))         # grain and straw prices

## d1 from r1: daily rainfall (rows 1-31 = day, columns ...5 to ...13 = Jan to Sep of the trial year)
	s1 <- r1[r1$...1 %in% as.character(1:31), ]
	d1 <- data.frame(
		file = rep(s1$file, 9),
		day = rep(as.integer(s1$...1), 9),
		month = rep(1:9, each=nrow(s1)),
		prec = as.numeric(gsub("[.,]+", ".", unlist(s1[, paste0("...", 5:13)])))   # mm; fixes decimal commas and "32..3"
	)
	d1 <- d1[!is.na(d1$prec), ]
	d1 <- d1[!grepl("2017-LT-(Dogachi|Puranigarel|Tikapatti)", d1$file), ]   # identical to the 2016 workbooks
	d1$date <- as.character(as.Date(paste(substr(d1$file, 11, 14), d1$month, d1$day, sep="-"), format="%Y-%m-%d"))

## d2 from r2: one row per plot
	s2 <- r2[grepl("^20[0-9]{2}$", r2$...1), ]
	d2 <- data.frame(
		file = s2$file,
		row = as.integer(ave(seq_along(s2$file), s2$file, FUN=seq_along)),
		farmer = s2$...8,                                              # used to number the fields only
		treatment = trimws(s2$...9),
		tmnt_no = s2$...10,
		crop_rotation = c("R-M"="rice;maize", "R-W"="rice;wheat")[s2$...4],
		plot_area = as.numeric(s2$...11),                              # m2
		soil_texture = c(caly="clay", Clay="clay", sand="sand", Sand="sand")[s2$...13],
		latitude = as.numeric(s2$...15),
		longitude = as.numeric(s2$...16),
		previous_crop = c(maize="maize", Maize="maize")[s2$...18]      # crop of the last rabi season; numbers here in shifted 2016-17 rows
	)
	d2$plot_area[d2$plot_area == 0] <- NA                              # template default
	d2$year <- substr(d2$file, 11, 14)
	d2$location <- c(Dogachi="Dogachi", Katheli="Katheli", Puranigarel="Puranigarel", Tikapatti="Tikapatti", Udaynagar="Udaynagar")[regmatches(d2$file, regexpr("Dogachi|Katheli|Puranigarel|Tikapatti|Udaynagar", d2$file))]
	fieldno <- ave(as.integer(factor(paste(d2$file, d2$farmer))), d2$file, FUN=function(v) match(v, unique(v)))
	d2$trial_id <- paste(d2$location, d2$year, fieldno, sep="_")        # one farmer's field in one season
	d2$farmer <- NULL
	# 2017 Tikapatti coordinates lack the decimal point (e.g. 2551475, 8720044, 872142)
	d2$latitude <- ifelse(d2$latitude > 90, d2$latitude / 10^(floor(log10(d2$latitude)) - 1), d2$latitude)
	d2$longitude <- ifelse(d2$longitude > 180, d2$longitude / 10^(floor(log10(d2$longitude)) - 1), d2$longitude)
	# coordinates are given on the first plot of each field only
	d2$latitude <- ave(d2$latitude, d2$trial_id, FUN=function(v) mean(v, na.rm=TRUE))
	d2$longitude <- ave(d2$longitude, d2$trial_id, FUN=function(v) mean(v, na.rm=TRUE))
	d2$geo_from_source <- !is.na(d2$latitude)
	# fields without coordinates: mean of the fields of the same node in other years
	nodelat <- tapply(d2$latitude, d2$location, mean, na.rm=TRUE)
	nodelon <- tapply(d2$longitude, d2$location, mean, na.rm=TRUE)
	d2$geo_uncertainty <- ifelse(d2$geo_from_source, NA, 3000)          # nodes span about 3 km
	d2$latitude[is.na(d2$latitude)] <- as.vector(nodelat[d2$location[is.na(d2$latitude)]])
	d2$longitude[is.na(d2$longitude)] <- as.vector(nodelon[d2$location[is.na(d2$longitude)]])

	# rice establishment from the treatment code; paper Table 2
	est <- regmatches(d2$treatment, regexpr("^(CTTPR|UPTPR|UPTR|ZTDSR|ZT-DSR|ZT|FP)", d2$treatment))
	d2$est <- NA
	d2$est[!is.na(d2$treatment)] <- c(CTTPR="CTTPR", UPTPR="UPTPR", UPTR="UPTPR", ZTDSR="ZTDSR", "ZT-DSR"="ZTDSR", ZT="ZT", FP="CTTPR")[est]   # FP (farmers' practice) labelled T1
	zt <- d2$est %in% "ZT"
	d2$est[zt] <- c(T3="ZTDSR", T4="UPTPR")[d2$tmnt_no[zt]]            # 2016 numbering: T3 = ZTDSR, T4 = UPTPR
	d2$land_prep_method <- c(CTTPR="puddled", UPTPR="not puddled", ZTDSR="none")[d2$est]
	d2$planting_method <- c(CTTPR="transplanting", UPTPR="transplanting", ZTDSR="direct seeding")[d2$est]
	# tillage of the following rabi crop: from the code suffix (2014-15); else paper Table 2 (T1 CT, T2-T4 ZT)
	d2$rabi_land_prep_method <- ifelse(d2$est == "CTTPR", "conventional", "none")
	d2$rabi_land_prep_method[grepl("-CT[MW]$", d2$treatment)] <- "conventional"
	d2$rabi_land_prep_method[grepl("-ZT[MW]$", d2$treatment)] <- "none"
	d2$tmnt_no <- NULL

## dates come as Excel serial numbers or as dd-mm-yy / dd.mm.yyyy text
## where a column of a workbook also holds text dates, some serial dates were read month-first (e.g. 2015-12-07 among July dates):
## the day-month swapped date is used when it is closer to the median of the text dates of that column and workbook
## dates outside the trial year come from sheets copied from the previous year: set to NA
	todate <- function(x, fl, yr=NULL) {
		x <- sub("20107$", "2017", gsub(",", ".", gsub("[.]+", ".", trimws(x))))   # typos such as "15.07,16", "11.7..2017", "30.10.20107"
		d <- as.Date(rep(NA, length(x)))
		ser <- grepl("^[0-9]{5}$", x)
		d[ser] <- as.Date(as.numeric(x[ser]), origin="1899-12-30")
		txt <- grepl("^[0-9]{1,2}[-.][0-9]{1,2}[-.][0-9]{2,4}$", x)
		p <- matrix(unlist(c(list(character(0)), strsplit(x[txt], "[-.]"))), ncol=3, byrow=TRUE)
		d[txt] <- as.Date(paste(ifelse(nchar(p[,3]) == 2, paste0("20", p[,3]), p[,3]), p[,2], p[,1], sep="-"), format="%Y-%m-%d")
		txtmed <- ave(ifelse(txt, as.numeric(d), NA), fl, FUN=function(v) median(v, na.rm=TRUE))
		alt <- as.Date(format(d, "%Y-%d-%m"), format="%Y-%m-%d")
		swap <- ser & !is.na(alt) & !is.na(txtmed) & abs(as.numeric(alt) - txtmed) < abs(as.numeric(d) - txtmed)
		kharif <- sprintf("%02d", 5:12)
		swap2 <- ser & !is.na(alt) & is.na(txtmed) & !(format(d, "%m") %in% kharif) & format(alt, "%m") %in% kharif   # e.g. herbicide on 2015-02-08
		d[swap | swap2] <- alt[swap | swap2]
		if (!is.null(yr)) d[format(d, "%Y") != yr] <- NA
		d
	}

## the sheets' calculated columns (costs, fuel) are not in the same position in all workbooks: found by header text
	hcol <- function(r, pattern) {
		plot <- grepl("^20[0-9]{2}$", r$...1)
		v <- r[, names(r) != "file"]
		out <- rep(NA_character_, nrow(r))
		for (f in unique(r$file)) {
			i <- r$file == f
			h <- sapply(v[i & !plot, ], function(x) paste(na.omit(x), collapse=" "))
			j <- grep(pattern, h, ignore.case=TRUE)
			if (length(j) > 0) out[i] <- v[i, max(j)]
		}
		as.numeric(out[plot])
	}

## a management row identical to the same row of the previous year's workbook of the same node (dates ignored) is a copy
	copied <- function(s, datecols) {
		node <- regmatches(s$file, regexpr("Dogachi|Katheli|Puranigarel|Tikapatti|Udaynagar", s$file))
		yr <- as.integer(substr(s$file, 11, 14))
		rw <- ave(seq_along(s$file), s$file, FUN=seq_along)
		v <- as.matrix(s[, setdiff(names(s), c("file", paste0("...", c(1:11, datecols))))])
		v[is.na(v)] <- ""
		key <- apply(v, 1, paste, collapse="|")
		same <- paste(node, yr - 1, rw, key) %in% paste(node, yr, rw, key)
		share <- ave(same & rowSums(v != "") > 2, s$file, FUN=mean)       # a sheet with >80% copied rows is copied as a whole (zero rows too)
		(same & rowSums(v != "" & v != "0") > 2) | share > 0.8
	}

## Excel times are fractions of a day
	totime <- function(x) {
		m <- round(as.numeric(x) * 1440)
		ifelse(is.na(m) | m <= 0 | m >= 1440, NA, sprintf("%02d:%02d", m %/% 60, m %% 60))
	}

## d3 from r3: land preparation and planting operations
	s3 <- r3[grepl("^20[0-9]{2}$", r3$...1), ]
	opname3 <- s3[, paste0("...", c(14, 20, 26, 32, 38))]
	opimpl3 <- s3[, paste0("...", c(15, 21, 27, 33, 39))]
	opdate3 <- sapply(paste0("...", c(13, 19, 25, 31, 37)), function(j) as.character(todate(s3[[j]], s3$file, substr(s3$file, 11, 14))))
	till3 <- matrix(grepl("till|pud", as.matrix(opname3), ignore.case=TRUE), ncol=5)
	tp3 <- matrix(grepl("transplant", as.matrix(opname3), ignore.case=TRUE), ncol=5)
	impl3 <- c(Cultivator="cultivator", Rotavator="rotavator", "Wopoden Plank"="levelling board", "Wooden Plank"="levelling board", Tractor="4 wheel tractor", Manual="manual")
	d3 <- data.frame(
		file = s3$file,
		row = as.integer(ave(seq_along(s3$file), s3$file, FUN=seq_along)),
		land_prep_times = rowSums(till3),                                 # tillage, wet tillage, puddling passes
		land_prep_implement = apply(ifelse(till3, impl3[as.matrix(opimpl3)], NA), 1, function(v) if (all(is.na(v))) NA else paste(unique(na.omit(v)), collapse=";")),
		land_prep_date = apply(ifelse(till3, opdate3, NA), 1, function(v) if (all(is.na(v))) NA else min(v, na.rm=TRUE)),
		transplanting_method = apply(ifelse(tp3, as.matrix(opimpl3), NA), 1, function(v) c(Manual="manual", MANNUAL="manual", "Rice transplanter"="mechanized")[na.omit(v)[1]]),
		land_prep_cost = hcol(r3, "Operation cost-till")              # INR/ha, tillage and seeding operations
	)
	d3$land_prep_times[rowSums(!is.na(opname3)) == 0] <- NA               # no operations recorded

## d4 from r4: variety, planting, phenology
	s4 <- r4[grepl("^20[0-9]{2}$", r4$...1), ]
	yr4 <- substr(s4$file, 11, 14)
	d4 <- data.frame(
		file = s4$file,
		row = as.integer(ave(seq_along(s4$file), s4$file, FUN=seq_along)),
		variety = c(Sahbhagi="Sahbhagi", SAHBHAGI="Sahbhagi", "6444"="6444", "Rajendra Mansoori"="Rajendra Mansoori", "Rajendra mansoori"="Rajendra Mansoori", Subhasni="Subhasni")[trimws(s4$...13)],
		stubble_height = as.numeric(sub("cm$", "", s4$...14)),         # cm
		planting_date = as.character(todate(s4$...15, s4$file, yr4)),  # seeding (nursery seeding for transplanted rice)
		transplanting_date = as.character(todate(s4$...16, s4$file, yr4)),
		row_spacing = as.numeric(s4$...18),                            # cm
		seed_rate = as.numeric(s4$...19),                              # kg/ha
		seed_price = as.numeric(s4$...20),                             # INR/kg
		seed_cost = hcol(r4, "Seed cost \\(INR/ha"),                    # INR/ha
		emergence_date = as.character(todate(s4$...21, s4$file, yr4)), # 50% emergence
		anthesis = todate(s4$...31, s4$file, yr4),                     # 50% anthesis
		flowering_date = as.character(todate(s4$...32, s4$file, yr4)), # 50% first flowering
		maturity_date = as.character(todate(s4$...33, s4$file, yr4)),  # 80% physiological maturity
		harvest_date = as.character(todate(s4$...34, s4$file, yr4))
	)
	d4$anthesis_days <- as.numeric(d4$anthesis - as.Date(d4$planting_date))
	d4$anthesis <- NULL

## d4long from r4: plant counts in up to 5 places, 1 m of row each
	cnt4 <- s4[, paste0("...", 26:30)]
	d4long <- data.frame(
		file = rep(s4$file, 5),
		row = rep(as.integer(ave(seq_along(s4$file), s4$file, FUN=seq_along)), 5),
		date = rep(as.character(todate(s4$...23, s4$file, yr4)), 5),
		order = rep(1:5, each=nrow(s4)),
		plant_density = as.numeric(unlist(cnt4)) / (as.numeric(s4$...24) * as.numeric(s4$...18) / 100) * 10000   # per m of row -> per ha
	)
	d4long <- d4long[!is.na(d4long$plant_density), ]

## d5 from r5: weeding operations
	s5 <- r5[grepl("^20[0-9]{2}$", r5$...1), ]
	cols5 <- paste0("...", c(12, 18, 24, 30, 36))
	opdate5 <- sapply(cols5, function(j) as.character(todate(s5[[j]], s5$file, substr(s5$file, 11, 14))))
	old5 <- copied(s5, c(12, 18, 24, 30, 36))                             # row copied from the previous year
	weed5 <- matrix(grepl("weeding", as.matrix(s5[, paste0("...", c(13, 19, 25, 31, 37))]), ignore.case=TRUE), ncol=5)
	d5 <- data.frame(
		file = s5$file,
		row = as.integer(ave(seq_along(s5$file), s5$file, FUN=seq_along)),
		weeding_times = rowSums(weed5),
		weeding_dates = apply(ifelse(weed5, opdate5, NA), 1, function(v) if (all(is.na(v))) NA else paste(sort(na.omit(v)), collapse=";"))
	)
	d5$weeding_method <- ifelse(d5$weeding_times > 0, "manual", NA)        # all weeding operations by hand
	d5[old5, c("weeding_times", "weeding_dates", "weeding_method")] <- NA

## d6 from r6: five fertilizer applications (product, date, g/plot); DAP 18-46-0, MOP 0-0-60, urea 46-0-0
	s6 <- r6[grepl("^20[0-9]{2}$", r6$...1), ]
	area6 <- as.numeric(s6$...11)
	area6[area6 == 0] <- NA
	prod6 <- as.matrix(s6[, paste0("...", c(12, 19, 26, 33, 40))])
	prod6 <- matrix(c(DAP="DAP", Muriate="KCl", MOP="KCl", Urea="urea")[prod6], ncol=5)
	kgha6 <- sapply(paste0("...", c(17, 24, 31, 38, 45)), function(j) as.numeric(s6[[j]])) / area6 * 10   # g/plot -> kg/ha
	cols6 <- paste0("...", c(16, 23, 30, 37, 44))
	date6 <- sapply(cols6, function(j) as.character(todate(s6[[j]], s6$file, substr(s6$file, 11, 14))))
	old6 <- copied(s6, c(16, 23, 30, 37, 44, 51))                         # row copied from the previous year
	Nfr <- c(DAP=0.18, KCl=0, urea=0.46)
	Pfr <- c(DAP=0.201, KCl=0, urea=0)
	Kfr <- c(DAP=0, KCl=0.498, urea=0)
	used6 <- !is.na(prod6) & kgha6 > 0
	rec6 <- rowSums(!is.na(prod6)) > 0 & !is.na(area6)                 # no product recorded: not known if fertilized
	d6 <- data.frame(
		file = s6$file,
		row = as.integer(ave(seq_along(s6$file), s6$file, FUN=seq_along)),
		N_fertilizer = ifelse(rec6, rowSums(kgha6 * Nfr[prod6], na.rm=TRUE), NA),
		P_fertilizer = ifelse(rec6, rowSums(kgha6 * Pfr[prod6], na.rm=TRUE), NA),
		K_fertilizer = ifelse(rec6, rowSums(kgha6 * Kfr[prod6], na.rm=TRUE), NA),
		fertilizer_amount = ifelse(rec6, rowSums(ifelse(is.na(prod6), NA, kgha6), na.rm=TRUE), NA),
		fertilizer_type = apply(ifelse(used6, prod6, NA), 1, function(v) if (all(is.na(v))) NA else paste(unique(na.omit(v)), collapse=";")),
		fertilizer_date = apply(ifelse(used6, date6, NA), 1, function(v) if (all(is.na(v))) NA else paste(sort(unique(na.omit(v))), collapse=";")),
		fertilizer_cost = ifelse(rec6, hcol(r6, "fertilizer cost \\(INR/ha"), NA)   # INR/ha
	)
	d6[old6, -(1:2)] <- NA

## d7 from r7: irrigation
	s7 <- r7[grepl("^20[0-9]{2}$", r7$...1), ]
	cols7 <- paste0("...", c(12, 18, 24, 30, 36))
	date7 <- sapply(cols7, function(j) as.character(todate(s7[[j]], s7$file, substr(s7$file, 11, 14))))
	old7 <- copied(s7, c(12, 18, 24, 30, 36))                             # row copied from the previous year
	raw7 <- !is.na(as.matrix(s7[, cols7])) & as.matrix(s7[, cols7]) != "0"
	d7 <- data.frame(
		file = s7$file,
		row = as.integer(ave(seq_along(s7$file), s7$file, FUN=seq_along)),
		irrigation_number = rowSums(raw7),
		irrigation_dates = apply(date7, 1, function(v) if (all(is.na(v))) NA else paste(sort(na.omit(v)), collapse=";")),
		irrigation_amount = as.numeric(s7$...44) * 10,                # ha-cm per ha (authors' calculation from duration and pump discharge) -> mm
		irrigation_cost = hcol(r7, "Total irrigation cost"),           # INR/ha
		irrigation_fuel = hcol(r7, "Total irri-fuel")                  # L/ha
	)
	d7$irrigation_amount[d7$irrigation_amount == 0 & d7$irrigation_number > 0] <- NA   # pump discharge not recorded
	d7$irrigated <- d7$irrigation_number > 0
	d7[old7, -(1:2)] <- NA

## d7long from r7: one row per irrigation event (date, start and end time)
	d7long <- data.frame(
		file = rep(s7$file, 5),
		row = rep(d7$row, 5),
		date = as.vector(date7),
		irrigation_start_time = totime(unlist(s7[, paste0("...", c(14, 20, 26, 32, 38))])),
		irrigation_end_time = totime(unlist(s7[, paste0("...", c(15, 21, 27, 33, 39))]))
	)
	d7long <- d7long[!rep(old7, 5) & as.vector(raw7) & !(is.na(d7long$date) & is.na(d7long$irrigation_start_time)), ]

## d9 from r9 and d9b from r9b: herbicides (no insecticides or fungicides recorded)
	herb <- c(Glyphosate="glyphosate", "Spray pendimethalin"="pendimethalin", Pendamathiline="pendimethalin", pendamethalin="pendimethalin", pendamathline="pendimethalin", pendimethalin="pendimethalin", Pendamethalin="pendimethalin", "Spray Nominee Gold"="bispyribac-sodium", Nomnigold="bispyribac-sodium", "Nomni gold"="bispyribac-sodium")   # Nominee Gold = bispyribac-sodium 10% (a.i. in data)
	s9 <- r9[grepl("^20[0-9]{2}$", r9$...1), ]
	prod9 <- matrix(herb[trimws(as.matrix(s9[, paste0("...", c(13, 22, 31, 40, 49))]))], ncol=5)
	cols9 <- paste0("...", c(12, 21, 30, 39, 48))
	date9 <- sapply(cols9, function(j) as.character(todate(s9[[j]], s9$file, substr(s9$file, 11, 14))))
	old9 <- copied(s9, c(12, 21, 30, 39, 48))                             # row copied from the previous year
	ai9 <- sapply(paste0("...", c(14, 23, 32, 41, 50)), function(j) as.numeric(s9[[j]]))
	rate9 <- sapply(paste0("...", c(16, 25, 34, 43, 52)), function(j) as.numeric(s9[[j]]))
	d9 <- data.frame(
		file = s9$file,
		row = as.integer(ave(seq_along(s9$file), s9$file, FUN=seq_along)),
		herbicide_times = rowSums(!is.na(prod9)),
		herbicide_product = apply(prod9, 1, function(v) if (all(is.na(v))) NA else paste(unique(na.omit(v)), collapse=";")),
		herbicide_dates = apply(ifelse(is.na(prod9), NA, date9), 1, function(v) if (all(is.na(v))) NA else paste(sort(na.omit(v)), collapse=";")),
		herbicide_amount = rowSums(ifelse(is.na(prod9), 0, rate9 * ai9 / 100), na.rm=TRUE) / 1000,   # g or ml product/ha x % a.i. (taken as w/v) -> kg a.i./ha
		herbicide_cost = hcol(r9, "Pesticide cost")                    # INR/ha; only herbicides were applied
	)
	d9[old9, -(1:2)] <- NA
	s9b <- r9b[grepl("^20[0-9]{2}$", r9b$...1), ]
	prod9b <- matrix(herb[trimws(as.matrix(s9b[, paste0("...", c(10, 19, 28, 37, 46))]))], ncol=5)
	date9b <- sapply(paste0("...", c(9, 18, 27, 36, 45)), function(j) as.character(todate(s9b[[j]], s9b$file, "2015")))
	ai9b <- sapply(paste0("...", c(11, 20, 29, 38, 47)), function(j) as.numeric(s9b[[j]]))
	rate9b <- sapply(paste0("...", c(13, 22, 31, 40, 49)), function(j) as.numeric(s9b[[j]]))
	d9b <- data.frame(
		file = s9b$file,
		row = seq_len(nrow(s9b)),
		herbicide_times = rowSums(!is.na(prod9b)),
		herbicide_product = apply(prod9b, 1, function(v) if (all(is.na(v))) NA else paste(unique(na.omit(v)), collapse=";")),
		herbicide_dates = apply(ifelse(is.na(prod9b), NA, date9b), 1, function(v) if (all(is.na(v))) NA else paste(sort(na.omit(v)), collapse=";")),
		herbicide_amount = rowSums(ifelse(is.na(prod9b), 0, rate9b * ai9b / 100), na.rm=TRUE) / 1000,
		herbicide_cost = hcol(r9b, "Pesticide cost")
	)

## d11 from r11: harvest method
	s11 <- r11[grepl("^20[0-9]{2}$", r11$...1), ]
	d11 <- data.frame(
		file = s11$file,
		row = as.integer(ave(seq_along(s11$file), s11$file, FUN=seq_along)),
		harvest_method = c(Manual="manual", Mannual="manual")[s11$...14]
	)

## d14 from r14: grain yield (air-dry), straw and total biomass
	s14 <- r14[grepl("^20[0-9]{2}$", r14$...1), ]
	straw14 <- as.numeric(s14$...27)
	straw14[s14$...27 %in% s14$...28] <- NA                              # 2017: this column holds total biomass
	d14 <- data.frame(
		file = s14$file,
		row = as.integer(ave(seq_along(s14$file), s14$file, FUN=seq_along)),
		yield = as.numeric(s14$...26) * 1000,                           # t/ha -> kg/ha
		dmy_residue = straw14 * 1000,                                   # sun-dried straw
		dmy_total = as.numeric(s14$...28) * 1000
	)
	d14$dmy_residue[grepl("2017-LT-Puranigarel", d14$file)] <- NA     # straw identical to the 2016 workbook (biomass sheet copied)

## d16 from r16: grain price
	s16 <- r16[grepl("^20[0-9]{2}$", r16$...1), ]
	d16 <- data.frame(
		file = s16$file,
		row = as.integer(ave(seq_along(s16$file), s16$file, FUN=seq_along)),
		crop_price = as.numeric(s16$...12)                              # INR/kg
	)

## combine on workbook and row
	d <- Reduce(function(a, b) merge(a, b, by=c("file", "row"), all.x=TRUE), list(d2, d3, d4, d5, d6, d7, carobiner::bindr(d9, d9b), d11, d14, d16))
	d <- d[!is.na(d$est), ]                                              # placeholder rows without a treatment
	d$plot_id <- paste(d$trial_id, d$row, sep="_")
	d$est <- NULL
	# yield 0 on plots with nothing else recorded (no planting date) is the sheet formula on empty cells
	empty <- d$yield %in% 0 & is.na(d$planting_date)
	d$yield[empty] <- NA
	d$dmy_total[empty & d$dmy_total %in% 0] <- NA
	# plots without any measurement (yield, biomass, phenology, plant counts)
	meas <- rowSums(!is.na(d[, c("yield", "dmy_residue", "dmy_total", "emergence_date", "flowering_date", "maturity_date", "anthesis_days")])) > 0
	d <- d[meas | paste(d$file, d$row) %in% paste(d4long$file, d4long$row), ]
	d$year <- NULL
	d$land_prep_times <- as.integer(d$land_prep_times)
	d$weeding_times <- as.integer(d$weeding_times)
	d$irrigation_number <- as.integer(d$irrigation_number)
	d$herbicide_times <- as.integer(d$herbicide_times)
	d$herbicide_used <- d$herbicide_times > 0
	d$currency <- "INR"
	d$country <- "India"
	d$adm1 <- "Bihar"
	d$adm2 <- "Purnia"                                                    # GADM spelling of Purnea
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 12                                                # paper 2.7: sun-dried to 12% moisture
	d$yield_isfresh <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$season <- "kharif"

	dlong <- merge(d[, c("file", "row", "plot_id")], carobiner::bindr(d4long, d7long), by=c("file", "row"))
	dlong$file <- NULL
	dlong$row <- NULL

	nodes <- unique(d[, c("file", "location")])
	wth <- merge(d1, nodes, by="file")
	wth$latitude <- as.vector(nodelat[wth$location])                               # mean of the fields of the node; gauge position not given
	wth$longitude <- as.vector(nodelon[wth$location])
	wth$country <- "India"
	wth$geo_from_source <- FALSE
	wth <- wth[, c("country", "location", "latitude", "longitude", "geo_from_source", "date", "prec")]

	d$file <- NULL
	d$row <- NULL

	carobiner::write_files(path, meta, d, long=dlong, wth=wth)
}
