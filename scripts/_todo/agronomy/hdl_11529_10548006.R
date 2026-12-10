# R script for "carob"
# license: GPL (>=3)

## NOTES
# On-farm maize and leafy-vegetable intercropping at Malda nodes, rabi 2016-17.
# The title names Malda, West Bengal. The site sheet puts West Bengal in the Country cell and Malda in the District cell. Country is India from that place.
# Grain yield is Calculation_Grain.yield.t.ha of air-dry grain, stored as kg/ha. yield_isfresh is FALSE.
# P2O5.kg.ha is oxide and is divided by 2.29. K.kg.ha is elemental K.
# Intercrop rows use the leafy crop and Intercrop.t.ha. Fenugreek is harvested as leaves in this trial.
# Napashak is stored as napa shak.

## ISSUES

## NOT PROCESSED
# Irrigation, ponding, weeds, pesticides, biomass subsamples, soil analysis, and prices.
# Fertilizer product names.
# Farmer names.
# Daily rainfall sheet.


carob_script <- function(path) {

"
5.6-Rabi (winter) crops-all nodes- Inter-cropping trial -Malda-West Bengal

Farmer participatory on-farm trials with CA technologies comparing with farmers' practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory intercropping leafy vegetables in maize trials were conducted comparing to exiting practices and to find out suitable and more profitable crop production practices, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

	uri <- "hdl:11529/10548006"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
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
		carob_completion = 70,
		carob_effort = 0
	)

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
		slash <- !is.na(x) & grepl("/", x)
		if (any(slash)) {
			p <- strsplit(x[slash], "/")
			n <- lengths(p)
			keep <- n == 3
			idx <- which(slash)[keep]
			pp <- p[keep]
			dd <- as.integer(vapply(pp, function(z) z[1], ""))
			mm <- as.integer(vapply(pp, function(z) z[2], ""))
			yy <- as.integer(vapply(pp, function(z) z[3], ""))
			yy[!is.na(yy) & yy < 100] <- yy[!is.na(yy) & yy < 100] + 2000
			good <- !is.na(dd) & !is.na(mm) & !is.na(yy) & mm >= 1 & mm <= 12 & dd >= 1 & dd <= 31
			out[idx[good]] <- sprintf("%04d-%02d-%02d", yy[good], mm[good], dd[good])
		}
		out
	}
	num <- function(x) {
		if (is.null(x)) return(NA_real_)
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

	second <- c(
		"Maize+Red Amaranth"="red amaranth",
		"Maize+Spinach"="spinach",
		"Maize+Napashak"="napa shak",
		"Maize+Coriander"="coriander",
		"Maize+Fenugreek"="fenugreek"
	)
	leaf_part <- c(
		"red amaranth"="leaves",
		"spinach"="leaves",
		"napa shak"="leaves",
		"coriander"="leaves",
		"fenugreek"="leaves"
	)

	one <- function(f) {
		r1 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="4- Stand counts & Phenology", skip=4, hdr=2))
		r2 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="13 - Grain Harvest ", skip=4, hdr=2))
		r3 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="6 - Fertilizer amounts ", skip=4, hdr=2))
		r4 <- as.data.frame(carobiner::read.excel.hdr(f, sheet="15-Intercrop", skip=4, hdr=2))
		r1 <- r1[!is.na(r1$Tmnt) & !is.na(r1$Node), ]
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

		hv_name <- intersect(c("Datw.of.harvest.dd.mm.yy", "Date.of.harvest.dd.mm.yy"), names(r1))[1]
		sp <- num(r1$Row.spacing.cm)
		sp[!is.na(sp) & sp == 0] <- NA_real_
		hi <- num(r2$HI[ig])
		hi <- ifelse(!is.na(hi) & hi <= 1.5, hi * 100, hi)
		veg <- unname(second[as.character(r1$Tmnt)])
		loc <- carobiner::fix_name(trimws(as.character(r1$Node)), "title")
		base <- data.frame(
			country = "India",
			adm1 = "West Bengal",
			adm2 = "Malda",
			location = loc,
			latitude = 25.011,
			longitude = 88.141,
			trial_id = paste(loc, r1$Year, r1$seq),
			plot_id = paste(r1$Site.No, r1$Tmnt, r1$seq),
			season = "rabi",
			treatment = as.character(r1$Tmnt),
			variety = blank(r1$Variety),
			plot_area = num(r1$Plot.size.m2),
			row_spacing = sp,
			planting_date = as_date(r1$Date.of.seeding.dd.mm.yy),
			harvest_date = as_date(r1[[hv_name]]),
			anthesis_days = num(r1$X50pct.anthesis.DAS),
			maturity_days = num(r1$X80pct.physiological.maturity.DAS),
			seed_rate = num(r1$Seedrate.kg.ha),
			yield = num(r2$Calculation_Grain.yield.t.ha[ig]) * 1000,
			harvest_index = hi,
			N_fertilizer = num(r3$N.kg.ha[ifr]),
			P_fertilizer = num(r3$P2O5.kg.ha[ifr]) / 2.29,
			K_fertilizer = num(r3$K.kg.ha[ifr]),
			irrigated = irr$irrigated,
			irrigation_number = irr$irrigation_number,
			irrigation_amount = irr$irrigation_amount,
			on_farm = TRUE,
			is_survey = FALSE,
			geo_from_source = FALSE,
			yield_isfresh = FALSE
		)
		base$crop <- "maize"
		base$intercropped <- !is.na(veg)
		base$intercrops <- ifelse(is.na(veg), "none", veg)
		base$yield_part <- "grain"
		veg_rows <- !is.na(veg)
		leaf <- base[veg_rows, ]
		leaf$crop <- veg[veg_rows]
		leaf$intercropped <- TRUE
		leaf$intercrops <- "maize"
		leaf$yield_part <- unname(leaf_part[leaf$crop])
		leaf$yield <- num(r4$Intercrop.t.ha[ii])[veg_rows] * 1000
		leaf$yield_isfresh <- TRUE
		leaf$seed_rate <- num(r4$Seed.rate.of.intercrop.kg.ha[ii])[veg_rows]
		leaf$variety <- NA_character_
		leaf$anthesis_days <- NA_real_
		leaf$harvest_index <- NA_real_
		rbind(base, leaf)
	}

	ff <- ff[basename(ff) == "Inter-cropping 2016-17-all nodes-Malda.xlsx"]
	d <- do.call(rbind, lapply(ff, one))
	d$intercrops[is.na(d$intercrops)] <- "none"
	d$geo_uncertainty <- 15000
	d$geo_source <- "gazetteer"
	carobiner::write_files(path, meta, d)
}
