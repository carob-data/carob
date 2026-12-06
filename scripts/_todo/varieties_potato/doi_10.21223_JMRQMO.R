# R script for "carob"
# license: GPL (>=3)

## NOTES
# Planting date (2006-05-09) is from Minimal (Installation lists an inconsistent 2005-04-18).
# Fresh-weight mineral columns (mg/100g FW) are omitted because they equal DW * DM / 1000 across all rows; below-detection "<" values are set to 0.
# Vitamin C (mg/100g FW) from TVIT200605 is joined to TMIN200605 by Identification, Block, and Code laboratory (454 of 499 rows matched).

## ISSUES
# No yield, fertilizer, or irrigation data.
# TPHEN (polyphenols/carotenoids) and TMORP (morphology) workbooks are not joined.

## NOT PROCESSED
# TMORP200605_COMAS_Phureja_Collection.xls: morphological descriptor scores.
# TPHEN200605_COMAS_Phureja_Collection_Field.xls: carotenoid and polyphenol evaluations.


carob_script <- function(path) {

"
Dataset for: Field Evaluation and Nutritional Analysis of Phureja Collection Native Potatoes in Comas - Junin, 2006

An evaluation was carried out on 192 varieties from the Phureja potato collection. The assessment took place in the Comas locality in Junin during the 2006 growing season. Additionally, nutritional analyses were conducted for micronutrients, vitamin C, carotenoids, polyphenols, and a morphological characterization.
"

	uri <- "doi:10.21223/JMRQMO"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn;vitamin_C",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	txt <- function(x) {
		z <- trimws(as.character(x))
		z[!nzchar(z) | z %in% c("NA", "-")] <- NA_character_
		z
	}
	num <- function(x) {
		z <- txt(x)
		# Below-detection results (e.g. "< 0.1") are approximated as 0.
		z[grepl("^<", z)] <- "0"
		as.numeric(z)
	}

	f1 <- ff[basename(ff) == "TMIN200605_COMAS_Phureja_Collection_Field.xls"]
	r_id <- carobiner::read.excel(f1, sheet="Identification")
	id_val <- function(nm) {
		hit <- r_id$Value[trimws(as.character(r_id$Factor)) == nm]
		if (length(hit) == 0) NA_real_ else as.numeric(hit[1])
	}

	r1 <- as.data.frame(carobiner::read.excel(f1, sheet="Minerals", col_names=FALSE))
	hdr <- trimws(as.character(unlist(r1[6, ])))
	hdr[!nzchar(hdr) | is.na(hdr)] <- paste0("blank_", seq_along(hdr))[!nzchar(hdr) | is.na(hdr)]
	body <- r1[7:nrow(r1), ]
	names(body) <- make.unique(hdr)
	col <- function(pattern) {
		nm <- names(body)[grepl(pattern, names(body))][1]
		if (is.na(nm)) return(rep(NA_real_, nrow(body)))
		num(body[[nm]])
	}

	variety <- txt(body[["Accession name"]])
	cip <- txt(body[["Identification"]])
	variety[is.na(variety)] <- cip[is.na(variety)]
	country <- txt(body[["Country"]])
	country[country %in% c("Perú", "Peru")] <- "Peru"

	d <- data.frame(
		variety = variety,
		variety_code = cip,
		treatment = variety,
		rep = as.integer(num(body[["Block"]])),
		country = country,
		adm1 = txt(body[["Departament"]]),
		adm2 = txt(body[["Province"]]),
		adm3 = txt(body[["District"]]),
		location = txt(body[["Locality"]]),
		latitude = id_val("Latitude"),
		longitude = id_val("Longitude"),
		elevation = id_val("Elevation"),
		geo_from_source = TRUE,
		planting_date = "2006-05-09",
		harvest_date = "2006-09-21",
		crop = "potato",
		plot_area = 2.16,
		plant_spacing = 30,
		row_spacing = 90,
		plant_density = 37037.037,
		yield_moisture = 100 - col("^Percentage Dry matter"),
		trial_id = "Comas_phureja_2006",
		on_farm = FALSE,
		is_survey = FALSE,
		key = paste(cip, txt(body[["Block"]]), txt(body[["Code laboratory"]]))
	)
	elems <- c("Fe", "Mn", "B", "Cu", "Zn", "Ca", "Mg", "K", "P", "S", "Na", "Al", "Ti", "Cr", "Se", "Pb", "Cd", "Mo", "Co", "Ni")
	for (el in elems) {
		dw <- col(paste0("^", el, " +\\(mg/kg"))
		if (!all(is.na(dw))) d[[paste0("tuber_", el)]] <- dw / 1000
	}
	d <- d[!is.na(d$variety), ]

	f2 <- ff[basename(ff) == "TVIT200605_COMAS_Phureja_Collection_Field.xls"]
	r2 <- as.data.frame(carobiner::read.excel(f2, sheet="VitaminC", col_names=FALSE))
	vhdr <- trimws(as.character(unlist(r2[5, ])))
	vbody <- r2[6:nrow(r2), ]
	names(vbody) <- make.unique(vhdr)
	vv <- data.frame(
		key = paste(txt(vbody[["Identification"]]), txt(vbody[["Block"]]), txt(vbody[["Code laboratory"]])),
		vitamin_C = num(vbody[["Ascorbic acid (mg/100g,FW)"]])
	)
	vv <- vv[!is.na(vv$vitamin_C) & !duplicated(vv$key), ]
	d <- merge(d, vv, by="key", all.x=TRUE)
	d$key <- NULL
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
