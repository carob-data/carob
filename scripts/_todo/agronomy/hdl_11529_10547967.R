# R script for "carob"
# license: GPL (>=3)

## NOTES
# On-farm long-term wheat and lentil trials in Dhanusha, Nepal, 2014-2017.
# The title names Dhanusha-Nepal. The site sheet country cell is used when it says Nepal.
# Grain yield is t/ha, stored as kg/ha. The sheet is the SRFSI air-dry grain calculation. yield_isfresh is FALSE.
# P2O5.kg.ha is oxide and is divided by 2.29. K2O.kg.ha is oxide and is divided by 1.2051.
# Zinc sulfate is not stored, because the hydrate is not stated.
# The same site and treatment can be entered twice. Those rows are kept as separate plots.
# Row spacing 0 is empty. A harvest date after the 2018-06-05 publication date is not stored.
# Negative anthesis and maturity values are Excel dates stored in the days columns. They are not kept.
# A crop cell that says "crop failure" does not name a crop. Those rows are not stored.

## ISSUES
# Rows whose crop cell says crop failure are not stored.

## NOT PROCESSED
# Irrigation, ponding, weeds, pesticides, biomass subsamples, soil analysis, prices, and fertilizer product names.
# Farmer names.
# Daily rainfall sheets.
# ZnSO4.kg.ha, because the hydrate is not stated.


carob_script <- function(path) {

"
2.5-Rabi (winter) crops-all nodes-Long term trial (LT)-Dhanusha-Nepal

Farmers' participatory researcher-managed long-term trials of wheat and lentil in Dhanusha, Nepal.
"

	uri <- "hdl:11529/10547967"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method",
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
		if (!is.na(raw_c) && toupper(raw_c) == "NEPAL") country <- "Nepal"
		if (!is.na(raw_c) && toupper(raw_c) == "BANGLADESH") country <- "Bangladesh"
		if (!is.na(raw_c) && toupper(raw_c) == "INDIA") country <- "India"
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
		crop[crop == "crop failure"] <- NA_character_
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
			adm1 = ifelse(country == "Nepal", "Madhesh", adm1),
			adm2 = carobiner::fix_name(adm2, "title"),
			location = carobiner::fix_name(r1$Node, "title"),
			latitude = 26.820,
			longitude = 85.970,
			season = "rabi",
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
		"Wheat & Lentil-2014-15-LT-all nodes-Dhanusha.xlsx",
		"Wheat & Lentil 2015-16-LT-Giddha-Dhanusha.xlsx",
		"Wheat & lentil 2015-16-LT-Laldadh-Dhanush.xlsx",
		"Wheat & lentil 2015-16-LT-Phulgama-Dhanusha.xlsx",
		"Wheat & lentil 2015-16-LT-Ragunathpur-Dhanusha.xlsx",
		"Wheat & lentil 2015-16-LT-Sinurjoda-Dhanusha.xlsx",
		"Wheat & Lentil 2016-17-Giddha-Dhanusha.xlsx",
		"Wheat & Lentil 2016-17-Lalgadh-Dhanusha-Nepal.xlsx",
		"Wheat & Lentil 2016-17-Phulgama-Dhanusha-Nepal.xlsx",
		"Wheat & Lentil 2016-17-Raghunathpur-Dhanusha-Nepal.xlsx",
		"Wheat & Lentil 2016-17-Sinurjoda-Dhanuasha-Nepal.xlsx"
	)]
	d <- do.call(rbind, lapply(ff, one))
	d <- d[!is.na(d$crop), ]
	d$land_prep_method <- ifelse(grepl("-CT", d$treatment), "conventional", ifelse(grepl("-ZT|-RL|-Relay", d$treatment), "none", NA_character_))
	d$geo_uncertainty <- 15000
	d$geo_source <- "gazetteer"
	carobiner::write_files(path, meta, d)
}
