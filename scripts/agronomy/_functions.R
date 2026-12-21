
get_elements_from_product <- function(fertab, products) {
	parts <- strsplit(products, "; ", fixed = TRUE)
	used <- unique(unlist(parts))
	used <- used[!is.na(used)]
	stopifnot(all(fertab$name %in% used))
	fertab <- fertab[fertab$name %in% used, c("name", "N", "P", "K", "S")]
	fmat <- as.matrix(fertab[,-1]) / 100
	out <- matrix(0, ncol=4, nrow=length(products))
	colnames(out) <- paste0(c("N", "P", "K", "S"), "_fertilizer")
	for (fertilizer in used) {
		f <- fmat[fertab$name==fertilizer, ]
		stopifnot(!any(is.na(f)))
		i <- which(vapply(parts, function(p) isTRUE(any(p == fertilizer)), logical(1)))
		out[i, ] <- out[i, ] + rep(f, each=length(i))
	}
	out[is.na(products)] <- NA
	out
}



# UNUSED: superseded by scripts/agronomy/doi_10.7910_DVN_HKX9SF.R (50 yearly scripts moved to scripts/_rejected/agronomy/)
IRRI_LTE <- function(f, path) {

	uri2 <- "doi:10.7910/DVN/HKX9SF"
	group <- "agronomy"
	ff2 <- carobiner::get_data(uri2, path, group)
	f2 <- ff2[basename(ff2) == "LTCCE-HP_2068-2023.csv"]
	v <- read.csv(f2)
	names(v)[names(v) == "GYtha"] <- "GYkgha"
	## 1992 has these "varieties" with otherwise useful info:
	## "D1N1 (20x20cm; 2/3 basal, 1/3PI)", "D1N2 (20x20cm; 30% basal, PI and 20% midT and FL)"
	## "D2N2 (15x15cm; 30%basal, PI and 20% midT and FL)"
	v[grep("^D.N.", v$B_label), "B_label"] <- NA

	rr <- do.call(rbind, lapply(grep("\\.csv$", f, value=TRUE), \(i) read.csv(i, na.strings=".")))
	rr$Site[rr$Site == "B5-B8"] <- "IRRI-B5-B8"
	stopifnot(nrow(unique(rr[, c("Expt", "Site", "Year")])) == 1)

	yr <- rr$Year[1]
	meta_season <- unique(rr[, c("Expt", "Site", "Year", "Season", "Crop_no", "Crop")])
	stopifnot(!anyDuplicated(meta_season$Season))

	v_yr <- v[v$Year == yr & v$Season %in% meta_season$Season,
		c("Season", "Afactor", "A_label", "Bfactor", "B_label", "Rep", "GYkgha")]
	r <- merge(v_yr, meta_season, by="Season", all.x=TRUE)
	sub_id <- stats::ave(seq_len(nrow(r)), r$Season, r$Afactor, r$Bfactor, r$Rep, FUN=seq_along)

	notes <- c(
		"N_fertilizer (A_label), variety (B_label), and unrounded grain yield (kg/ha) are taken from IRRI's compiled LTCCE dataset (doi:10.7910/DVN/HKX9SF).",
		"Grain yield is standardized to 14% moisture per IRRI LTCCE protocol (Dobermann et al., 2000); blanket P (26 kg/ha), K (40 kg/ha), Zn (5 kg/ha), 20x20 cm hills (3 plants/hill), and 14-day transplanting follow https://lte.irri.org/ltcce."
	)
	if (any(v$Year == yr & !(v$Season %in% meta_season$Season))) {
		notes <- c(notes, "Additional season(s) for this year exist in doi:10.7910/DVN/HKX9SF but not in this yearly dataset (duplicate CSV file in source).")
	}

	pmnt <- c("01", "05", "09")
	hmnt <- c("04", "08", "12")
	i <- match(r$Season, c("DS", "EWS", "LWS"))

	# management details from https://lte.irri.org/ltcce 2025/06/13
	x <- data.frame(
		LTE_name = r$Expt,
		country = "Philippines",
		adm1 = "Laguna",
		location = "Los Baños",
		longitude = 121.2571,
		latitude = 14.1678,
		geo_from_source = FALSE,
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		site = r$Site,
		planting_date = paste0(r$Year, "-", pmnt[i]),
		harvest_date = paste0(r$Year, "-", hmnt[i]),
		season = c("dry", "early wet", "late wet")[i],
		crop = tolower(r$Crop),
		yield_part = "grain",
		yield_moisture = 14,
		rep = as.integer(r$Rep),
		plot_id = paste(r$Season, r$Afactor, r$Bfactor, r$Rep, sub_id, sep="_"),
		yield = as.numeric(r$GYkgha),
		N_fertilizer = as.numeric(r$A_label),
		P_fertilizer = 26,
		K_fertilizer = 40,
		Zn_fertilizer = 5,
		planting_method = "transplanting",
		transplanting_days = 14,
		row_spacing = 20,
		plant_spacing = 20,
		plant_density = 750000, # 20x20 cm hills, three plants per hill
		herbicide_used = TRUE,
		variety_code = paste0(r$Year, "_", r$Bfactor),
		variety = trimws(r$B_label),
		trial_id = as.character(r$Crop_no)
	)

	list(x=x, comm=paste0("\n\t", paste(notes, collapse="\n\t"), "\n"))
}



