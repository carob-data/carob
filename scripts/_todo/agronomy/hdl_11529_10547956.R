# R script for "carob"
# license: GPL (>=3)

## NOTES
# On-farm long-term aman rice trials in Madhubani, Bihar, 2015-2017.
# The site sheet puts Bihar in the Country cell and Madhubani in the District cell. The title names Madhubani-Bihar, so the country is India and Bihar is adm1.
# Grain yield is t/ha, stored as kg/ha. The sheet is the SRFSI air-dry grain calculation. yield_isfresh is FALSE.
# P2O5.kg.ha is oxide and is divided by 2.29. K2O.kg.ha is oxide and is divided by 1.2051.
# Zinc sulfate is not stored, because the hydrate is not stated.
# The same site and treatment can be entered twice. Those rows are kept as separate plots.
# Row spacing 0 is empty. A harvest date after the 2018-06-05 publication date is not stored.
# Negative anthesis and maturity values are Excel dates stored in the days columns. They are not kept.
# Korahiya 2015 and the 2017 Khiari, Korahiya, and Shukhet workbooks name the harvest sheet "13 - Grain Harvest ". The others use "14 - Grain Harvest ".

## ISSUES

## NOT PROCESSED
# Irrigation, ponding, weeds, pesticides, biomass subsamples, soil analysis, prices, and fertilizer product names.
# Farmer names.
# Daily rainfall sheets.
# ZnSO4.kg.ha, because the hydrate is not stated.


carob_script <- function(path) {

"
1.3-Kharif (summer) rice-all nodes-Long-term trial (LT)-Madhubani-Bihar

Farmers' participatory researcher-managed long-term trials of aman rice in Madhubani, Bihar, India.
"

	uri <- "hdl:11529/10547956"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method;planting_method",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	read_rain <- function(files, country, adm1, adm2, lat, lon, unc = 15000) {
		mon_map <- c(jan=1, feb=2, mar=3, apr=4, may=5, jun=6, jul=7, aug=8, sep=9, oct=10, nov=11, dec=12)
		out <- list()
		for (f in files) {
			bn <- basename(f)
			m2 <- regmatches(bn, regexpr("20[0-9]{2}-[0-9]{2}", bn))
			if (length(m2) && nzchar(m2)) {
				y1 <- as.integer(substr(m2, 1, 4))
				y2 <- as.integer(paste0("20", substr(m2, 6, 7)))
				is_rabi <- TRUE
			} else {
				m1 <- regmatches(bn, regexpr("20[0-9]{2}", bn))
				if (!length(m1) || !nzchar(m1)) next
				y1 <- as.integer(m1); y2 <- y1; is_rabi <- FALSE
			}
			sh <- readxl::excel_sheets(f)
			rsh <- sh[grepl("daily\\s*rain|dialy\\s*rain", sh, ignore.case=TRUE)]
			for (s in rsh) {
				r <- as.data.frame(carobiner::read.excel(f, sheet=s, col_names=FALSE, col_types="text"))
				if (nrow(r) < 8 || ncol(r) < 5) next
				r1 <- trimws(as.character(unlist(r[1, ])))
				ni <- grep("Community|Node", r1, ignore.case=TRUE)
				loc <- NA_character_
				if (length(ni)) {
					rest <- r1[(ni[1] + 1):length(r1)]
					rest <- rest[!is.na(rest) & nzchar(rest) & rest != "0"]
					if (length(rest)) loc <- carobiner::fix_name(rest[1], "title")
				}
				if (is.na(loc) || tolower(loc) == "aaa") loc <- adm2
				hrow <- which(apply(r[1:min(10, nrow(r)), , drop=FALSE], 1, function(z) any(grepl("^Date$", trimws(z), ignore.case=TRUE))))
				if (!length(hrow)) next
				hrow <- hrow[1]
				hdr <- trimws(as.character(unlist(r[hrow, ])))
				dstr <- trimws(as.character(r[[1]]))
				ok_d <- which(dstr %in% as.character(1:31) & seq_len(nrow(r)) > hrow)
				if (!length(ok_d)) next
				days <- as.integer(dstr[ok_d])
				for (j in 2:min(ncol(r), length(hdr))) {
					hj <- hdr[j]
					if (is.na(hj) || !nzchar(hj)) next
					mon <- NA_integer_; yr <- NA_integer_
					if (nchar(hj) == 5 && !grepl("[^0-9]", hj)) {
						dt0 <- as.Date(as.numeric(hj), origin="1899-12-30")
						mon <- as.integer(format(dt0, "%m"))
						yr <- as.integer(format(dt0, "%Y"))
					} else {
						mk <- tolower(substr(hj, 1, 3))
						if (mk %in% names(mon_map)) {
							mon <- mon_map[[mk]]
							if (is_rabi) yr <- if (mon >= 10) y1 else y2 else { if (mon >= 10) next; yr <- y1 }
						}
					}
					if (is.na(mon) || is.na(yr)) next
					rawv <- trimws(as.character(r[ok_d, j]))
					rawv <- gsub("\\.\\.+", ".", gsub(",", ".", rawv))
					rawv[rawv %in% c("", "-", "NA", "na", "X", "x")] <- NA_character_
					keep <- !is.na(rawv)
					if (!any(keep)) next
					dts <- as.Date(sprintf("%04d-%02d-%02d", yr, mon, days[keep]), format="%Y-%m-%d")
					ok_dt <- !is.na(dts)
					if (!any(ok_dt)) next
					out[[length(out) + 1]] <- data.frame(
						country = country, adm1 = adm1, adm2 = adm2, location = loc,
						latitude = lat, longitude = lon, geo_from_source = FALSE,
						geo_uncertainty = unc, geo_source = "gazetteer",
						date = as.character(dts[ok_dt]), prec = as.numeric(rawv[keep][ok_dt])
					)
				}
			}
		}
		if (!length(out)) return(NULL)
		w <- do.call(rbind, out)
		w[!duplicated(w[, c("location", "date")]), ]
	}

	read_irr <- function(f, site_no, tmnt, seq_id, tmnt_no = NULL) {
		n <- length(site_no)
		empty <- data.frame(irrigated=rep(NA, n), irrigation_number=rep(NA_integer_, n), irrigation_amount=rep(NA_real_, n))
		sh <- readxl::excel_sheets(f)
		ish <- sh[grepl("irrig", sh, ignore.case=TRUE)]
		if (!length(ish)) return(empty)
		ri <- tryCatch(as.data.frame(carobiner::read.excel.hdr(f, sheet=ish[1], skip=4, hdr=2, col_types="text")), error=function(e) NULL)
		if (is.null(ri) || !nrow(ri)) return(empty)
		if (!"Site.No" %in% names(ri) && "Unique.Farmer.s.code" %in% names(ri)) ri$Site.No <- ri$Unique.Farmer.s.code
		if (!"Site.No" %in% names(ri)) return(empty)
		# drop blank rows
		keep <- !is.na(ri$Site.No) & nzchar(trimws(as.character(ri$Site.No)))
		ri <- ri[keep, , drop=FALSE]
		if (!nrow(ri)) return(empty)
		dcols <- grep("Date\\.of\\.irrigation|Irrigation\\.[0-9]+_Date", names(ri), ignore.case=TRUE)
		nirr <- if (length(dcols)) apply(ri[, dcols, drop=FALSE], 1, function(z) sum(!is.na(z) & !(trimws(as.character(z)) %in% c("", "0", "-", "NA", "na")))) else rep(NA_integer_, nrow(ri))
		wcols <- grep("Irrigation\\.water\\.(ha\\.cm|cm\\.ha)", names(ri), ignore.case=TRUE)
		iamt <- rep(NA_real_, nrow(ri))
		if (length(wcols)) {
			wv <- trimws(as.character(ri[[wcols[1]]]))
			wv[wv %in% c("", "-", "NA", "na", "#DIV/0!", "#VALUE!", "#REF!")] <- NA_character_
			# ha-cm to mm (x 10)
			iamt <- as.numeric(wv) * 10
		}
		# match on (Site.No, Tmnt, seq) then fallback to (Site.No, Tmnt.No, seq) or (Site.No, seq)
		idx <- rep(NA_integer_, n)
		if (!is.null(tmnt) && "Tmnt" %in% names(ri)) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), trimws(as.character(tmnt)), seq_id), paste(trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt)), ri_seq))
		}
		if (all(is.na(idx)) && !is.null(tmnt_no) && "Tmnt.No" %in% names(ri)) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt.No)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), trimws(as.character(tmnt_no)), seq_id), paste(trimws(as.character(ri$Site.No)), trimws(as.character(ri$Tmnt.No)), ri_seq))
		}
		if (all(is.na(idx))) {
			ri_seq <- ave(seq_len(nrow(ri)), trimws(as.character(ri$Site.No)), FUN=seq_along)
			idx <- match(paste(trimws(as.character(site_no)), seq_id), paste(trimws(as.character(ri$Site.No)), ri_seq))
		}
		m_nirr <- as.integer(nirr[idx])
		m_iamt <- iamt[idx]
		m_nirr[!is.na(m_nirr) & m_nirr == 0 & is.na(m_iamt)] <- NA_integer_
		m_irr <- ifelse((!is.na(m_nirr) & m_nirr > 0) | (!is.na(m_iamt) & m_iamt > 0), TRUE, ifelse(!is.na(m_iamt) & m_iamt == 0, FALSE, NA))
		data.frame(irrigated=m_irr, irrigation_number=m_nirr, irrigation_amount=m_iamt)
	}

	as_date <- function(x) {
		if (is.null(x)) return(NA_character_)
		if (inherits(x, "POSIXt") || inherits(x, "Date")) return(as.character(as.Date(x)))
		if (is.numeric(x)) return(as.character(as.Date(x, origin="1899-12-30")))
		x <- trimws(as.character(x))
		x[!nzchar(x)] <- NA_character_
		out <- rep(NA_character_, length(x))
		iso <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)
		if (any(iso)) out[iso] <- substr(x[iso], 1, 10)
		out
	}
	num <- function(x) {
		if (is.null(x)) return(NA_real_)
		if (is.numeric(x) && !inherits(x, "POSIXt")) return(as.numeric(x))
		x <- trimws(as.character(x))
		x[x %in% c("", "-", "NA")] <- NA_character_
		as.numeric(x)
	}
	take <- function(df, idx, nms) {
		n <- nms[nms %in% names(df)]
		if (length(n) == 0) return(rep(NA_real_, length(idx)))
		num(df[[n[1]]])[idx]
	}
	header_value <- function(cells, label) {
		i <- which(cells == label)
		if (!length(i)) return(NA_character_)
		rest <- cells[(i[1] + 1):length(cells)]
		rest <- rest[!is.na(rest) & nzchar(rest)]
		if (!length(rest)) return(NA_character_)
		rest[1]
	}
	grain_sheet <- function(bn) {
		if (grepl("2015-LT-Korahiya", bn)) return("13 - Grain Harvest ")
		if (grepl("2017-LT-Khiari|2017-LT-Korahiya|2017-LT-Shukhet", bn)) return("13 - Grain Harvest ")
		"14 - Grain Harvest "
	}

	one <- function(f) {
		bn <- basename(f)
		r1 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="4- Stand counts & Phenology", skip=4, hdr=2))
		r2 <- as.data.frame(carobiner::read.excel.hdr(f, sheet=grain_sheet(bn), skip=4, hdr=2))
		r3 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="6 - Fertilizer amounts ", skip=4, hdr=2))
		r4 <- carobiner::read.excel(f, sheet="2 - Site information", col_names=FALSE)
		cells <- trimws(as.character(unlist(r4[1, ])))
		cells[is.na(cells)] <- ""
		raw_c <- header_value(cells, "Country:")
		adm2 <- header_value(cells, "District:")
		country <- raw_c
		adm1 <- NA_character_
		if (raw_c %in% c("Bihar", "West Bengal")) {
			country <- "India"
			adm1 <- raw_c
		}
		if (!is.na(raw_c) && toupper(raw_c) == "INDIA") {
			country <- "India"
			adm1 <- "Bihar"
		}
		r1 <- r1[!is.na(r1$Tmnt) & !is.na(r1$Node), ]
		r2 <- r2[!is.na(r2$Tmnt), ]
		r3 <- r3[!is.na(r3$Tmnt.No), ]
		if (!"Site.No" %in% names(r1) && "Unique.Farmer.s.code" %in% names(r1)) r1$Site.No <- r1$Unique.Farmer.s.code
		if (!"Site.No" %in% names(r2) && "Unique.Farmer.s.code" %in% names(r2)) r2$Site.No <- r2$Unique.Farmer.s.code
		if (!"Site.No" %in% names(r3) && "Unique.Farmer.s.code" %in% names(r3)) r3$Site.No <- r3$Unique.Farmer.s.code
		add_seq <- function(x, tm) ave(seq_len(nrow(x)), x$Site.No, x[[tm]], FUN=seq_along)
		r1$seq <- add_seq(r1, "Tmnt")
		r2$seq <- add_seq(r2, "Tmnt")
		r3$seq <- add_seq(r3, "Tmnt.No")
		keyp <- paste(r1$Site.No, r1$Tmnt.No, r1$seq)
		ig <- match(keyp, paste(r2$Site.No, r2$Tmnt, r2$seq))
		ifr <- match(keyp, paste(r3$Site.No, r3$Tmnt.No, r3$seq))
		irr <- read_irr(f, r1$Site.No, r1$Tmnt, r1$seq, if ("Tmnt.No" %in% names(r1)) r1$Tmnt.No else NULL)
		y <- take(r2, ig, c("Grain.yield.t.ha", "Calculation_Grain.yield.t.ha", "Calculation_Grain.Yield.t.ha", "Calulation_Grain.Yield.t.ha"))
		sp <- num(r1$Row.spacing.cm)
		sp[!is.na(sp) & sp < 1] <- NA_real_
		hd <- as_date(r1$Datw.of.harvest.dd.mm.yy)
		hd[!is.na(hd) & hd > "2018-06-05"] <- NA_character_
		crop <- tolower(trimws(as.character(r1$Crop)))
		crop[grepl("rice", crop)] <- "rice"
		crop[grepl("wheat", crop)] <- "wheat"
		crop[grepl("lentil", crop)] <- "lentil"
		crop[grepl("maize", crop)] <- "maize"
		crop[grepl("chick", crop)] <- "chickpea"
		crop[grepl("potato", crop)] <- "potato"
		part <- rep("grain", length(crop))
		part[crop %in% c("lentil", "chickpea")] <- "seed"
		part[crop == "potato"] <- "tubers"
		hi <- take(r2, ig, "HI")
		hi <- ifelse(!is.na(hi) & hi <= 1.5, hi * 100, hi)
		ad <- num(r1$X50pct.anthesis.DAS)
		md <- num(r1$X80pct.physiological.maturity.DAS)
		ad[!is.na(ad) & ad < 0] <- NA_real_
		md[!is.na(md) & md < 0] <- NA_real_
		data.frame(
			country = country,
			adm1 = adm1,
			adm2 = carobiner::fix_name(adm2, "title"),
			location = carobiner::fix_name(r1$Node, "title"),
			latitude = 26.354,
			longitude = 86.071,
			season = "kharif",
			trial_id = paste(r1$Year, r1$Node, r1$Trial.Code),
			plot_id = paste(r1$Site.No, r1$Tmnt, r1$seq),
			treatment = r1$Tmnt,
			crop = crop,
			variety = r1$Variety,
			yield_part = part,
			planting_date = as_date(r1$Date.of.seeding.dd.mm.yy),
			harvest_date = hd,
			row_spacing = sp,
			seed_rate = num(r1$Seedrate.kg.ha),
			plot_area = num(r1$Plot.size.m2),
			yield = y * 1000,
			yield_isfresh = FALSE,
			y_total = take(r2, ig, "Biomass.t.ha") * 1000,
			harvest_index = hi,
			anthesis_days = ad,
			maturity_days = md,
			N_fertilizer = take(r3, ifr, "N.kg.ha"),
			P_fertilizer = take(r3, ifr, "P2O5.kg.ha") / 2.29,
			K_fertilizer = take(r3, ifr, "K2O.kg.ha") / 1.2051,
			gypsum = take(r3, ifr, c("Gypsum.kg.ha", "Gypsum.Kg.ha")),
			irrigated = irr$irrigated,
			irrigation_number = irr$irrigation_number,
			irrigation_amount = irr$irrigation_amount,
			on_farm = TRUE,
			is_survey = FALSE,
			geo_from_source = FALSE
		)
	}

	ff <- ff[basename(ff) %in% c(
		"Aman rice 2015-LT-Khiari-Madhubani.xlsx",
		"Aman rice 2015-LT-Korahiya-Madhubani.xlsx",
		"Aman rice 2015-LT-Mahuwai-Madhubani.xlsx",
		"Aman rice 2015-LT-Nanaur-Madhuban.xlsx",
		"Aman rice 2015-LT-Shukhet-Madhubai.xlsx",
		"Aman rice 2016-LT-Khiari-Madhubani.xlsx",
		"Aman rice 2016-LT-Korahiya-Madhubani.xlsx",
		"Aman rice 2016-LT-Mahuwai-Madhubani.xlsx",
		"Aman rice 2016-LT-Nanaur-Madhubani.xlsx",
		"Aman rice 2016-LT-Shuket-Madhubani.xlsx",
		"Aman rice 2017-LT-Khiari-Madhubani.xlsx",
		"Aman rice 2017-LT-Korahiya-Madhubani.xlsx",
		"Aman rice 2017-LT-Shukhet-Madhbani.xlsx"
	)]
	d <- do.call(rbind, lapply(ff, one))
	d$land_prep_method <- ifelse(grepl("^CT", d$treatment), "conventional", ifelse(grepl("^(UP|ZT)", d$treatment), "none", NA_character_))
	d$planting_method <- ifelse(grepl("TPR", d$treatment), "transplanting", ifelse(grepl("DSR", d$treatment), "direct seeding", NA_character_))
	d$geo_uncertainty <- 15000
	d$geo_source <- "gazetteer"
	wth <- read_rain(ff, "India", "Bihar", "Madhubani", 26.354, 86.071)
	carobiner::write_files(path, meta, d, wth=wth)
}
