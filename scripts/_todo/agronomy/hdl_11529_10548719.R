# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Michoacan.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Michoacán.
"

	issues <- "
	Source Wheather sheet contains a tmin outlier of 75.5 C (likely decimal typo), kept as reported.
	"

	notes <- "
	Maize N-rate trials for GreenSeeker calibration in Michoacan, Mexico (2012-21); approximate municipality centroids imputed.
	Yield is kg/ha at 14% moisture; DAP (20.1% P, N not added to treatment N), SSP (8.74% P), and KCl (49.8% K) converted; dash stored as 0.
	Rainfed stored as irrigated = FALSE; irrigation dates and text \"Irrigation\"/\"Irrigation tip\" stored as irrigated = TRUE.
	NDVI readings stored in long table; daily temperatures from Wheather sheets stored in wth.
	MISSING: harvest_date (not reported in workbooks).
	NOT PROCESSED: map sheet and phenology stage names.
	"

	uri <- "hdl:11529/10548719"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer",
		response_vars = "yield;NDVI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	read_gs_wth <- function(files, adm1, default_loc, default_lat, default_lon, coord_fn) {
		parse_wdate <- function(x) {
			x <- trimws(as.character(x))
			out <- rep(NA_character_, length(x))
			ser <- !is.na(x) & nchar(x) == 5 & !grepl("[^0-9]", x)
			if (any(ser)) {
				v <- as.numeric(x[ser])
				ok <- v > 35000 & v < 50000
				out[which(ser)[ok]] <- as.character(as.Date(v[ok], origin="1899-12-30"))
			}
			iso <- is.na(out) & !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)
			if (any(iso)) out[iso] <- substr(x[iso], 1, 10)
			dmy <- is.na(out) & !is.na(x) & grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}$", x)
			if (any(dmy)) {
				parts <- strsplit(x[dmy], "/")
				a <- vapply(parts, function(p) as.integer(p[1]), 0L)
				b <- vapply(parts, function(p) as.integer(p[2]), 0L)
				y <- vapply(parts, function(p) as.integer(p[3]), 0L)
				y <- ifelse(y < 100L, y + 2000L, y)
				mdy <- any(b > 12L, na.rm=TRUE) && !any(a > 12L, na.rm=TRUE)
				mon <- ifelse(mdy, a, b); day <- ifelse(mdy, b, a)
				ok <- !is.na(mon) & mon >= 1L & mon <= 12L & !is.na(day) & day >= 1L & day <= 31L & y >= 2000L & y <= 2030L
				dts <- as.Date(sprintf("%04d-%02d-%02d", y[ok], mon[ok], day[ok]), format="%Y-%m-%d")
				out[which(dmy)[ok]] <- as.character(dts)
			}
			out
		}
		w_num <- function(x) {
			x <- trimws(gsub(",", ".", as.character(x)))
			x[x %in% c("", "-", "NA", "na", "N/A", "SD", "s/d", "#VALUE!", "#DIV/0!")] <- NA_character_
			bad <- !is.na(x) & grepl("[A-Za-z/]", x)
			x[bad] <- NA_character_
			as.numeric(x)
		}
		out <- list()
		for (f in files) {
			if (!grepl("\\.xlsx$", f)) next
			sh <- readxl::excel_sheets(f)
			ws <- sh[grepl("wheather|weather", sh, ignore.case=TRUE)]
			for (s in ws) {
				rw <- as.data.frame(carobiner::read.excel(f, sheet=s, col_names=FALSE, col_types="text"))
				if (nrow(rw) < 5 || ncol(rw) < 3) next
				# Find header row (contains Date/Dia/Day or Temp/Max) in rows 1..6
				hrow <- which(apply(rw[1:min(6, nrow(rw)), , drop=FALSE], 1, function(z) any(grepl("^(Date|Dia|Day|Fecha)$", trimws(z), ignore.case=TRUE))))
				if (!length(hrow)) {
					# Some sheets have data directly from row 4 with row 3 header
					hrow <- which(apply(rw[1:min(6, nrow(rw)), , drop=FALSE], 1, function(z) any(grepl("max", z, ignore.case=TRUE))))
				}
				if (!length(hrow)) next
				hrow <- hrow[1]
				hdr <- trimws(as.character(unlist(rw[hrow, ])))
				dcols <- which(grepl("^(Date|Dia|Day|Fecha)$", hdr, ignore.case=TRUE))
				if (!length(dcols)) {
					# fallback: column immediately before each T.Max column
					mc <- which(grepl("max", hdr, ignore.case=TRUE))
					dcols <- mc[mc > 1] - 1L
				}
				for (dc in dcols) {
					if (dc + 2L > ncol(rw)) next
					# Station name from rows 1..(hrow-1) near column dc..dc+2
					loc <- default_loc
					if (hrow > 1L) {
						cand <- trimws(as.character(unlist(rw[1:(hrow - 1L), max(1L, dc - 1L):min(ncol(rw), dc + 2L)])))
						cand <- cand[!is.na(cand) & nzchar(cand) & !grepl("^(Municipio|Estaci|JULIO|AGOSTO|JUNIO|MAYO|Date|Dia)", cand, ignore.case=TRUE)]
						if (length(cand)) loc <- cand[1]
					}
					sub <- rw[(hrow + 1L):nrow(rw), , drop=FALSE]
					dts <- parse_wdate(sub[[dc]])
					ok <- !is.na(dts)
					if (!any(ok)) next
					# Check next 2-3 cols for max/min/rain
					jend <- min(ncol(rw), dc + 3L)
					hblk <- tolower(hdr[dc:jend])
					jmax <- which(grepl("max", hblk))[1]
					jmin <- which(grepl("min", hblk))[1]
					jrain <- which(grepl("rain|lluvia|prec", hblk))[1]
					tmax <- if (!is.na(jmax)) w_num(sub[[dc + jmax - 1L]][ok]) else w_num(sub[[dc + 1L]][ok])
					tmin <- if (!is.na(jmin)) w_num(sub[[dc + jmin - 1L]][ok]) else w_num(sub[[dc + 2L]][ok])
					prec <- if (!is.na(jrain)) w_num(sub[[dc + jrain - 1L]][ok]) else rep(NA_real_, sum(ok))
					cc <- coord_fn(loc, default_lat, default_lon)
					w <- data.frame(
						country = "Mexico", adm1 = adm1, location = loc,
						latitude = cc[1], longitude = cc[2],
						geo_from_source = FALSE, geo_uncertainty = 10000, geo_source = "gazetteer",
						date = dts[ok], tmax = tmax, tmin = tmin, prec = prec
					)
					w <- w[!(is.na(w$tmax) & is.na(w$tmin) & is.na(w$prec)), ]
					if (nrow(w)) out[[length(out) + 1L]] <- w
				}
			}
		}
		if (!length(out)) return(NULL)
		w <- do.call(rbind, out)
		if (all(is.na(w$prec))) w$prec <- NULL
		w[!duplicated(w[, c("location", "date")]), ]
	}

	num <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "NA")] <- NA_character_
		kept <- gsub("[^0-9.]", "", x)
		bad <- !is.na(x) & (kept != x | !grepl("[0-9]", x) | grepl("\\..*\\.", x))
		x[bad] <- NA_character_
		as.numeric(x)
	}

	parse_date <- function(x, dmy) {
		x <- trimws(gsub("[\r\n]", "", as.character(x)))
		out <- rep(NA_character_, length(x))
		for (i in seq_along(x)) {
			v <- x[i]
			if (is.na(v) || !nzchar(v) || v == "NA") next
			whole <- sub("\\.0+$", "", v)
			digits <- gsub("[^0-9]", "", whole)
			if (whole == digits && nchar(whole) >= 5) {
				out[i] <- as.character(as.Date(as.numeric(whole), origin="1899-12-30"))
				next
			}
			if (grepl("[A-Za-z]", v)) {
				p <- strsplit(v, "-")[[1]]
				if (length(p) != 3) next
				mon <- match(tolower(substr(p[2], 1, 3)), c("jan","feb","mar","apr","may","jun","jul","aug","sep","oct","nov","dec"))
				if (is.na(mon)) next
				day <- as.numeric(p[1])
				yr <- as.numeric(p[3])
				if (is.na(day) || is.na(yr)) next
				if (yr < 100) yr <- yr + 2000
				out[i] <- sprintf("%04d-%02d-%02d", yr, mon, day)
				next
			}
			p <- strsplit(v, "/")[[1]]
			if (length(p) != 3) next
			a <- as.numeric(p[1])
			b <- as.numeric(p[2])
			yr <- as.numeric(p[3])
			if (any(is.na(c(a, b, yr)))) next
			if (yr < 100) yr <- yr + 2000
			if (yr < 1990 || yr > 2030) next
			if (a > 12) {
				day <- a
				mon <- b
			} else if (b > 12) {
				day <- b
				mon <- a
			} else if (isTRUE(dmy)) {
				day <- a
				mon <- b
			} else if (isFALSE(dmy)) {
				day <- b
				mon <- a
			} else {
				next
			}
			if (mon < 1 || mon > 12 || day < 1 || day > 31) next
			out[i] <- sprintf("%04d-%02d-%02d", yr, mon, day)
		}
		out
	}

	day_order <- function(x) {
		a <- c()
		b <- c()
		for (v in x) {
			p <- strsplit(v, "/")[[1]]
			if (length(p) != 3) next
			a <- c(a, as.numeric(p[1]))
			b <- c(b, as.numeric(p[2]))
		}
		if (any(a > 12, na.rm=TRUE) && !any(b > 12, na.rm=TRUE)) return(TRUE)
		if (any(b > 12, na.rm=TRUE) && !any(a > 12, na.rm=TRUE)) return(FALSE)
		NA
	}

	p_rate <- function(x) {
		if (is.null(x) || is.na(x)) return(NA_real_)
		x <- trimws(as.character(x))
		if (!nzchar(x)) return(NA_real_)
		if (x %in% c("-", "–")) return(0)
		low <- tolower(x)
		m <- regmatches(x, regexpr("^[0-9]+(\\.[0-9]+)?", x))
		if (!length(m) || !nzchar(m)) return(NA_real_)
		rate <- as.numeric(m)
		if (grepl("simple", low)) return(rate * 8.74 / 100)
		if (grepl("triple", low)) return(rate * 19.23 / 100)
		if (grepl("dap|diamon", low)) return(rate * 20.1 / 100)
		NA_real_
	}

	k_rate <- function(x) {
		if (is.null(x) || is.na(x)) return(NA_real_)
		x <- trimws(as.character(x))
		if (!nzchar(x)) return(NA_real_)
		if (x %in% c("-", "–")) return(0)
		low <- tolower(x)
		m <- regmatches(x, regexpr("^[0-9]+(\\.[0-9]+)?", x))
		if (!length(m) || !nzchar(m)) return(NA_real_)
		rate <- as.numeric(m)
		if (grepl("cloruro|kcl", low)) return(rate * 49.8 / 100)
		NA_real_
	}

	site_info <- function(f) {
		r1 <- carobiner::read.excel(f, sheet="Variable Description", col_names=FALSE)
		name_at <- which(!is.na(as.character(unlist(r1[1, ]))))
		out <- list()
		for (j in name_at) {
			if (j + 2L > ncol(r1)) next
			site <- trimws(as.character(r1[1, j]))
			if (!nzchar(site)) next
			labs <- trimws(as.character(r1[[j + 1L]]))
			vals <- trimws(as.character(r1[[j + 2L]]))
			getv_pat <- function(pat) {
				i <- grep(pat, labs, ignore.case=TRUE)
				if (length(i) == 0) return(NA_character_)
				vals[i[1]]
			}
			out[[site]] <- list(
				planting = getv_pat("^Planting Date$"),
				variety = getv_pat("Hibrid/Company"),
				tillage = getv_pat("^Tillage$"),
				irrigation = getv_pat("irrigation"),
				P_fertilizer = p_rate(getv_pat("phosphorus")),
				K_fertilizer = k_rate(getv_pat("potassium"))
			)
		}
		out
	}

	site_key <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- sub(" 20[0-9]{2}$", "", x)
		x <- sub("^nuevo ", "", x)
		x <- sub("^el ", "", x)
		x <- gsub(" el ", " ", x)
		gsub("[^a-z0-9]", "", x)
	}

	lookup_site <- function(loc, info) {
		keys <- names(info)
		if (loc %in% keys) return(info[[loc]])
		want <- site_key(loc)
		hit <- keys[vapply(keys, site_key, character(1)) == want]
		if (length(hit) == 1) return(info[[hit]])
		NULL
	}

	books <- list(
		"GreenSeeker Michoacan 2012.xlsx" = c("Data-Indaparapeo(Los Talayotes)", "Data-Indaparapeo (El Rio)", "Data-Indaparapeo (Charo)"),
		"GreenSeeker Michoacan 2013.xlsx" = c("Data-A.Obregon (La Laguna)", "Data Indaparapeo(El Rio)", "Data-Indaparapeo(Los Talayotes)"),
		"GreenSeeker Michoacan 2016.xlsx" = c("Data-Chavinda", "Data-El Alvareño(Vista Hermosa)"),
		"GreenSeeker Michoacan 2017.xlsx" = c("Data-Indaparapeo", "Data-El Alvareño(Vista Hermosa)"),
		"GreenSeeker Michoacan 2018.xlsx" = c("Data-El Alvareño(VistaHermosa) ", "Data-Indaparapeo"),
		"GreenSeeker Michoacan 2019.xlsx" = c("Data-Indaparapeo ", "Data-El Alvareño(Vista Hermosa)"),
		"GreenSeeker Michoacan 2020.xlsx" = "Data-Alvareño(Vista Hermosa) ",
		"GreenSeeker Michoacan 2021.xlsx" = "Data-Alvareño (Vista Hermosa) "
	)

	d_list <- list()
	long_list <- list()
	id0 <- 0L
	for (bn in names(books)) {
		f <- ff[basename(ff) == bn]
		year <- sub("^.*([0-9]{4}).*$", "\\1", bn)
		r1 <- site_info(f)
		sheets <- books[[bn]]
		headers <- unlist(lapply(sheets, function(s) {
			r <- carobiner::read.excel(f, sheet=s, col_names=FALSE)
			hdr <- as.character(unlist(r[1, ]))
			unit <- as.character(unlist(r[2, ]))
			unit[hdr == "NDVI"]
		}))
		dmy <- day_order(headers)
		for (s in sheets) {
			r <- carobiner::read.excel(f, sheet=s, col_names=FALSE)
			hdr <- trimws(as.character(unlist(r[1, ])))
			unit <- as.character(unlist(r[2, ]))
			r <- r[-(1:2), ]
			r <- r[!is.na(r[[1]]), ]
			if (nrow(r) == 0) next
			loc <- trimws(sub("^Data[- ]*", "", s))
			meta_s <- lookup_site(loc, r1)
			n_col <- if ("Total N" %in% hdr) which(hdr == "Total N")[1] else which(hdr == "N at Planting")[1]
			y_col <- which(hdr == "Yield at 14% hum")[1]
			p_col <- which(hdr == "Plot size")
			h_col <- which(hdr == "Harvest Pop.")
			n_fert <- num(r[[n_col]])
			pop <- if (length(h_col) == 0) rep(NA_real_, nrow(r)) else num(r[[h_col[1]]])
			if (length(h_col) >= 1 && isTRUE(grepl("m", unit[h_col[1]])) && is.finite(stats::median(pop, na.rm=TRUE)) && stats::median(pop, na.rm=TRUE) < 100) {
				pop <- pop * 10000
			}
			till <- if (is.null(meta_s)) NA_character_ else meta_s$tillage
			land <- NA_character_
			if (!is.na(till) && grepl("conventional", tolower(till))) land <- "conventional"
			irr_txt <- if (is.null(meta_s)) NA_character_ else meta_s$irrigation
			if (length(irr_txt) != 1) irr_txt <- NA_character_
			irrigated <- NA
			irrigation_dates <- NA_character_
			if (!is.na(irr_txt) && grepl("rain", tolower(irr_txt))) {
				irrigated <- FALSE
			} else if (!is.na(irr_txt) && grepl("irrig", tolower(irr_txt))) {
				irrigated <- TRUE
			} else if (!is.na(irr_txt)) {
				irrigation_dates <- parse_date(irr_txt, dmy)
				if (length(irrigation_dates) == 1 && !is.na(irrigation_dates)) irrigated <- TRUE
			}
			d <- data.frame(
				crop = "maize",
				country = "Mexico",
				adm1 = "Michoacán",
				location = loc,
				trial_id = paste(loc, year, sep="_"),
				plot_id = as.character(r[[which(hdr == "Plot")[1]]]),
				rep = as.integer(num(r[[which(hdr == "Rep")[1]]])),
				treatment = as.character(n_fert),
				N_fertilizer = n_fert,
				P_fertilizer = if (is.null(meta_s)) NA_real_ else meta_s$P_fertilizer,
				K_fertilizer = if (is.null(meta_s)) NA_real_ else meta_s$K_fertilizer,
				plot_area = if (length(p_col) == 0) NA_real_ else num(r[[p_col[1]]]),
				plant_density = pop,
				yield = num(r[[y_col]]),
				yield_moisture = 14,
				yield_part = "grain",
				variety = if (is.null(meta_s)) NA_character_ else meta_s$variety,
				land_prep_method = land,
				planting_date = if (is.null(meta_s)) NA_character_ else parse_date(meta_s$planting, dmy),
				irrigated = irrigated,
				irrigation_dates = irrigation_dates,
				on_farm = NA,
				is_survey = FALSE,
				geo_from_source = FALSE
			)
			d$record_id <- id0 + seq_len(nrow(d))
			id0 <- id0 + nrow(d)
			ndvi_cols <- which(hdr == "NDVI")
			ndvi_dates <- parse_date(unit[ndvi_cols], dmy)
			long <- NULL
			for (i in seq_along(ndvi_cols)) {
				x <- data.frame(
					record_id = d$record_id,
					date = ndvi_dates[i],
					NDVI = num(r[[ndvi_cols[i]]])
				)
				long <- if (is.null(long)) x else rbind(long, x)
			}
			long <- long[!is.na(long$NDVI) & !is.na(long$date), ]
			d_list[[length(d_list) + 1]] <- d
			long_list[[length(long_list) + 1]] <- long
		}
	}

	d <- do.call(rbind, d_list)
	# Approximate municipality coordinates in Michoacán (geo_from_source = FALSE).
	k <- tolower(chartr("áéíóúñü", "aeiounu", d$location))
	d$latitude <- NA_real_
	d$longitude <- NA_real_
	d$latitude[grepl("chavinda", k)] <- 20.008
	d$longitude[grepl("chavinda", k)] <- -102.456
	d$latitude[grepl("alvareno|vistahermosa|vista hermosa", k)] <- 20.273
	d$longitude[grepl("alvareno|vistahermosa|vista hermosa", k)] <- -102.474
	d$latitude[grepl("indaparapeo|charo", k)] <- 19.789
	d$longitude[grepl("indaparapeo|charo", k)] <- -100.969
	d$latitude[grepl("obregon", k)] <- 19.825
	d$longitude[grepl("obregon", k)] <- -101.040
	long <- do.call(rbind, long_list)
	d$geo_uncertainty <- 10000
	d$geo_source <- "gazetteer"
	wth <- read_gs_wth(ff, "Michoacán", "Indaparapeo", 19.789, -100.969, function(loc, dlat, dlon) { k <- tolower(loc); if (grepl("chavinda", k)) c(20.008, -102.456) else if (grepl("alvare|vista", k)) c(20.273, -102.474) else if (grepl("obregon", k)) c(19.825, -101.036) else c(dlat, dlon) })
	if (is.null(wth)) carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes) else carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
