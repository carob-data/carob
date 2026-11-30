# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
  "
Dataset for: Advanced clones of group B3 cycle 2, population B (B3C2) in Oxapampa-Peru

B3C2 is the second cycle of recombination of advanced B3C1 potato clones. These clones have high levels of  horizontal resistance to late blight in absence of R-genes, and they also have high tuber yield. These clones  were planted in a randomized complete block design (RCBD) with 2-4 replicates at Oxapampa,  located at 1810 masl in Pasco-Peru in the Eastern mountain ranges facing the Amazon.  The trials were established at Oxapampa due to the high disease pressure of late blight in these areas from 1999 to 2005.
"
  
	uri <- "doi:10.21223/P3/9VMENB"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)
  
	meta <- carobiner::get_metadata(uri, path, group, major = 2, minor = 0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable;AUDPC;rAUDPC;disease_severity;fries_color;chip_color_",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-09-28",
		carob_completion = 85,
		carob_effort = 8.0
	)
  
	process <- carobiner::get_function("process_cip_lbvars", path, group)
	xls_files <- ff[grepl("\\.xls$", basename(ff))]
	LBvars <- c("LB1", "LB2", "LB3", "LB4", "LB5", "LB6", "LB7")

	proc <- function(f) {
		x <- process(f)
		fb <- carobiner::read.excel(f, sheet = "Fieldbook", na = c("", "."))
		names(fb) <- trimws(toupper(names(fb)))
		for (v in LBvars) {
			if (v %in% names(fb)) x[[v]] <- as.numeric(fb[[v]])
		}
		if ("SAUDPC" %in% names(fb)) x$sAUDPC_ <- as.numeric(fb$SAUDPC)
		if ("FFR" %in% names(fb)) x$fries_color <- as.numeric(fb$FFR)
		if ("CHIP_COLOR" %in% names(fb)) x$chip_color_ <- as.numeric(fb$CHIP_COLOR)
		if ("TEXFR" %in% names(fb)) x$texture_fries_ <- as.numeric(fb$TEXFR)
		x
	}

	d <- lapply(xls_files, proc)
	d <- do.call(carobiner::bindr, d)

	# Soil texture is recorded in the companion _processed.xlsx files
	pfiles <- ff[grepl("_processed\\.xlsx$", basename(ff)) & !grepl("Data_dictionary", basename(ff))]
	st <- lapply(pfiles, function(f) {
		r <- carobiner::read.excel(f, na = ".")
		names(r) <- tolower(names(r))
		tid <- sub("_processed\\.xlsx$", "", sub("^[0-9]+_", "", basename(f)))
		val <- unique(na.omit(tolower(as.character(r$soil_texture))))
		data.frame(trial_id = tid, soil_texture = if (length(val) > 0) val[1] else NA_character_)
	})
	st <- unique(do.call(rbind, st))
	d <- merge(d, st, by = "trial_id", all.x = TRUE)

	d$on_farm <- FALSE
	d$irrigated <- NA
	d$record_id <- seq_len(nrow(d))

	present_lb <- intersect(LBvars, names(d))
	dap_map <- c(LB1 = 50L, LB2 = 57L, LB3 = 64L, LB4 = 71L, LB5 = 78L, LB6 = 87L, LB7 = 94L)
	d_long <- reshape(
		d[, c("record_id", "planting_date", present_lb)],
		varying = present_lb,
		v.names = "disease_severity",
		timevar = "DAP",
		times = unname(dap_map[present_lb]),
		direction = "long"
	)
	d_long <- d_long[!is.na(d_long$disease_severity), ]
	d_long$date <- as.character(as.Date(d_long$planting_date) + d_long$DAP)
	d_long$disease <- "potato late blight"
	d_long$disease_severity <- as.character(d_long$disease_severity)
	d_long$DAP <- as.integer(d_long$DAP)
	d_long$id <- d_long$planting_date <- NULL
	rownames(d_long) <- NULL

	d[, present_lb] <- NULL

	carobiner::write_files(path, meta, d, d_long)
}
