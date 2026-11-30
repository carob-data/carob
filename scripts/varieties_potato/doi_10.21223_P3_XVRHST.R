# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"
  Dataset for: Phenotypic Stability for Tuber Yield and Late Blight Resistance in Advanced Clones from B3C3
  
  The objective of these experiments were to study the phenotypic stability of late blight resistance and tuber yield in 30 advanced clones belonging to population B group B3, third cycle 3 - B3C3. From 2016 to 2018, eight experiments were performed. Three in Oxapampa (2000masl) to study the phenotypic stability of resistance to late blight. And five in La Molina (150masl), Huancayo (3200 masl) and San Ramon (800masl) for the tuber yield. The randomized complete block statistical design was used, with three repetitions of 10 plants each. Information of late blight resistance was recorded, such as: percentage of leaf area damaged by this disease for 6 weeks, at 7-day intervals. With the information obtained, the area under the disease progress curve (AUDPC) and the scale of susceptibility to late blight (SAUDPC), were calculated. At harvest, for tuber yield: the number of plants harvested, the number and weight of commercial and non-commercial tubers were recorded. Then, the commercial (MTY) and total yield (TTY) per hectare were calculated.
"
  
	uri <- "doi:10.21223/P3_XVRHST"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)
  
	meta <- carobiner::get_metadata(uri, path, group, major = 3, minor = 0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable;AUDPC;rAUDPC;sAUDPC_;disease_severity",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-09-16",
		carob_completion = 90,
		carob_effort = 4.0
	)
  
	process <- carobiner::get_function("process_cip_lbvars", path, group)
	raw_files <- ff[grepl("^PT.*\\.xlsx$", basename(ff)) & !grepl("_processed", basename(ff))]
	lb_cols <- c("LB1", "LB2", "LB3", "LB4", "LB5", "LB6")

	proc <- function(f) {
		x <- process(f)
		fb <- carobiner::read.excel(f, sheet = "Fieldbook", na = c("", "."))
		names(fb) <- trimws(toupper(names(fb)))
		for (v in lb_cols) {
			if (v %in% names(fb)) x[[v]] <- as.numeric(fb[[v]])
		}
		if ("SAUDPC" %in% names(fb)) x$sAUDPC_ <- as.numeric(fb$SAUDPC)
		x
	}

	d <- lapply(raw_files, proc)
	d <- do.call(carobiner::bindr, d)

	# Soil texture and maturity date are recorded in the companion _processed.xlsx files
	pfiles <- ff[grepl("_processed\\.xlsx$", basename(ff))]
	pmeta <- lapply(pfiles, function(f) {
		r <- carobiner::read.excel(f, na = ".")
		names(r) <- tolower(names(r))
		tid <- sub("_processed\\.xlsx$", "", sub("^[0-9]+_", "", basename(f)))
		st <- unique(na.omit(tolower(as.character(r$soil_texture))))
		md <- unique(na.omit(as.character(as.Date(r$maturity_date))))
		data.frame(
			trial_id = tid,
			soil_texture = if (length(st) > 0) st[1] else NA_character_,
			maturity_date = if (length(md) > 0) md[1] else NA_character_
		)
	})
	pmeta <- unique(do.call(rbind, pmeta))
	d <- merge(d, pmeta, by = "trial_id", all.x = TRUE)

	d$on_farm <- FALSE
	d$irrigated <- NA
	d$record_id <- seq_len(nrow(d))

	present_lb <- intersect(lb_cols, names(d))
	dap_map <- c(LB1 = 35L, LB2 = 42L, LB3 = 49L, LB4 = 56L, LB5 = 63L, LB6 = 70L)
	rLB <- d[!is.na(d$LB1), c("record_id", present_lb)]
	d_long <- reshape(
		rLB,
		varying = present_lb,
		v.names = "disease_severity",
		timevar = "DAP",
		times = unname(dap_map[present_lb]),
		direction = "long"
	)
	d_long <- d_long[!is.na(d_long$disease_severity), ]
	d_long$id <- NULL
	d_long$order <- as.integer(d_long$DAP)
	d_long$disease <- "potato late blight"
	d_long$disease_severity <- as.character(d_long$disease_severity)
	d_long$severity_scale <- "0-100"
	rownames(d_long) <- NULL

	d[, present_lb] <- NULL

	carobiner::write_files(path, meta, d, long = d_long)
}
