# R script for "carob"
# license: GPL (>=3)

## NOTES
# On-farm maize intercropping at Premtoli, Rajshahi, rabi 2014-15 and 2015-16.
# The site-sheet header says Country: Bangladesh and District: Rajshahi. The node column says Premtoli.
# Grain yield is Grain.yield.t.ha of air-dry grain, stored as kg/ha. yield_isfresh is FALSE for maize.
# Intercrop yield is Ccalculaation_Intercrop.t.ha, calculated from fresh above-ground samples. yield_isfresh is TRUE for those rows.
# P2O5.kg.ha is oxide and is divided by 2.29. K2O.kg.ha (2015-16 column name K2.Okg.ha) is oxide and is divided by 1.2051.
# Gypsum.kg.ha is the product. Elemental S is 19 percent of gypsum (terminag fertilizer type gypsum).
# ZnSO4 summary is 0, so zinc fertilizer is 0.
# Sites 1 and 2 have latitude and longitude in the site sheet. Site 3 does not.
# The same site and treatment is one row per replicate. plot_id keeps the replicate.

## ISSUES
# Plot area is 400 m2. Anthesis is 127 to 164 days. Site 3 has no coordinates. Those values were not changed.

## NOT PROCESSED
# Irrigation, ponding, weeds, pesticides, biomass subsamples, soil analysis, prices, and fertilizer product names.
# Straw yield.
# Farmer names.
# Daily rainfall sheets.
# Field history.


carob_script <- function(path) {

"
5.1-Rabi (winter) crops-all nodes-Inter-cropping trial-Rajshahi-Bangladesh

Farmer participatory on-farm trials with CA technologies comparing with farmers' practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory intercropping leafy vegetables in maize trials were conducted comparing to existing practices and to find out suitable and more profitable crop production practices, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

	uri <- "hdl:11529/10548001"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "intercrops",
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
		if (inherits(x, "POSIXt") || inherits(x, "Date")) return(as.character(as.Date(x)))
		if (is.numeric(x)) return(as.character(as.Date(x, origin="1899-12-30")))
		x <- trimws(as.character(x))
		x[!nzchar(x)] <- NA_character_
		out <- rep(NA_character_, length(x))
		iso <- !is.na(x) & nchar(x) >= 10 & substr(x, 5, 5) == "-"
		out[iso] <- substr(x[iso], 1, 10)
		out
	}
	num <- function(x) {
		if (is.null(x)) return(rep(NA_real_, 1))
		if (is.numeric(x)) return(x)
		x <- trimws(as.character(x))
		x[x %in% c("", "-", "NA")] <- NA_character_
		as.numeric(x)
	}
	blank <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	pick <- function(x, nms) {
		n <- nms[nms %in% names(x)]
		if (length(n) == 0) return(rep(NA_real_, nrow(x)))
		num(x[[n[1]]])
	}

	second <- c(
		"Maize+Red Amaranth"="red amaranth",
		"Maize+Spinach"="spinach",
		"Maize+Green pea"="pea"
	)
	part <- c("red amaranth"="leaves", "spinach"="leaves", "pea"="pod")

	one <- function(f) {
		r1 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="4- Stand counts & Phenology", skip=4, hdr=2))
		r2 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="13 - Grain Harvest ", skip=4, hdr=2))
		r3 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="6 - Fertilizer amounts ", skip=4, hdr=2))
		r4 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="15-Intercrop", skip=4, hdr=2))
		r5 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="2 - Site information", skip=4, hdr=2))
		r1 <- r1[!is.na(r1$Tmnt) & !is.na(r1$Site.No), ]
		r2 <- r2[!is.na(r2$Tmnt), ]
		r3 <- r3[!is.na(r3$Tmnt), ]
		r4 <- r4[!is.na(r4$Tmnt), ]
		add_seq <- function(x) ave(seq_len(nrow(x)), x$Site.No, x$Tmnt, FUN=seq_along)
		r1$seq <- add_seq(r1)
		r2$seq <- add_seq(r2)
		r3$seq <- add_seq(r3)
		r4$seq <- add_seq(r4)
		key <- function(x) paste(x$Site.No, x$Tmnt, x$seq)
		ig <- match(key(r1), key(r2))
		ifr <- match(key(r1), key(r3))
		irr <- read_irr(f, r1$Site.No, r1$Tmnt, r1$seq, if ("Tmnt.No" %in% names(r1)) r1$Tmnt.No else NULL)
		ii <- match(key(r1), key(r4))

		site <- data.frame(
			Site.No = r5$Site.No.Unique.farmer.ID,
			latitude = num(r5$Latitude.North.Degree.and.decimal.format.only),
			longitude = num(r5$Longitude.East.Degree.and.decimal.format.only)
		)
		site <- site[!is.na(site$Site.No), ]
		site <- site[!duplicated(site$Site.No), ]
		isite <- match(r1$Site.No, site$Site.No)

		K <- pick(r3, c("K2O.kg.ha", "K2.Okg.ha")) / 1.2051
		gypsum <- pick(r3, c("gypsum.kg.ha", "Gypsum.Kg.ha"))
		veg <- unname(second[as.character(r1$Tmnt)])
		base <- data.frame(
			country = "Bangladesh",
			adm1 = "Rajshahi",
			adm2 = "Rajshahi",
			location = "Premtoli",
			season = "rabi",
			latitude = site$latitude[isite],
			longitude = site$longitude[isite],
			site_no = as.character(r1$Site.No),
			year = as.character(r1$Year),
			seq = r1$seq,
			treatment = as.character(r1$Tmnt),
			variety = blank(r1$Variety),
			plot_area = num(r1$Plot.size.m2),
			row_spacing = num(r1$Row.spacing.cm),
			planting_date = as_date(r1$Date.of.seeding.dd.mm.yy),
			harvest_date = as_date(r1$Date.of.harvest.dd.mm.yy),
			anthesis_days = num(r1$X50pct.anthesis.DAS),
			maturity_days = num(r1$X80pct.physiological.maturity.DAS),
			seed_rate = num(r1$Seedrate.kg.ha),
			yield = pick(r2, "Grain.yield.t.ha")[ig] * 1000,
			N_fertilizer = pick(r3, "N.kg.ha")[ifr],
			P_fertilizer = pick(r3, "P2O5.kg.ha")[ifr] / 2.29,
			K_fertilizer = K[ifr],
			# Gypsum is CaSO4.2H2O. terminag gives 19 percent S.
			S_fertilizer = gypsum[ifr] * 0.19,
			Zn_fertilizer = pick(r3, "ZnSO4.kg.ha.1")[ifr],
			irrigated = irr$irrigated,
			irrigation_number = irr$irrigation_number,
			irrigation_amount = irr$irrigation_amount,
			crop = "maize",
			intercropped = !is.na(veg),
			intercrops = ifelse(is.na(veg), "none", veg),
			yield_part = "grain",
			yield_isfresh = FALSE
		)
		veg_rows <- !is.na(veg)
		leaf <- base[veg_rows, ]
		leaf$crop <- veg[veg_rows]
		leaf$intercropped <- TRUE
		leaf$intercrops <- "maize"
		leaf$yield_part <- unname(part[leaf$crop])
		leaf$yield <- pick(r4, "Ccalculaation_Intercrop.t.ha")[ii][veg_rows] * 1000
		leaf$seed_rate <- pick(r4, "Seed.rate.of.intercrop.kg.ha")[ii][veg_rows]
		leaf$variety <- blank(r4$Variety[ii])[veg_rows]
		leaf$anthesis_days <- NA_real_
		leaf$yield_isfresh <- TRUE
		rbind(base, leaf)
	}

	ff <- ff[basename(ff) %in% c("Inter-cropping 2014-15-Premtoli-Rajshahi.xlsx", "Inter-cropping 2015-16-Premtoli-Rajshahi.xlsx")]
	d <- do.call(rbind, lapply(ff, one))
	d$trial_id <- paste(d$location, d$year, sep="_")
	d$plot_id <- paste(d$site_no, d$treatment, d$seq, sep="_")
	d$site_no <- NULL
	d$year <- NULL
	d$seq <- NULL
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	miss_geo <- is.na(d$latitude) | is.na(d$longitude)
	d$geo_from_source <- !miss_geo
	d$latitude[miss_geo] <- 24.4107
	d$longitude[miss_geo] <- 88.4323

	d$intercrops[is.na(d$intercrops)] <- "none"
	d$geo_uncertainty <- ifelse(d$geo_from_source, NA_real_, 15000)
	d$geo_source <- ifelse(d$geo_from_source, NA_character_, "gazetteer")
	wth <- read_rain(ff, "Bangladesh", "Rajshahi", "Rajshahi", 24.4107, 88.4323)
	carobiner::write_files(path, meta, d, wth=wth)
}
