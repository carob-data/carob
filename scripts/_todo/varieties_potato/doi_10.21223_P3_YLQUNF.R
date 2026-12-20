# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial for micronutrient content

Iron (Fe), zinc (Zn) and vitamins A and C are among the most widespread nutrient deficiencies in developing countries. Potato genotypes display from moderate to large ranges of mineral content. A survey of advanced breeding clones and cultivars showed broad range of iron contents extending from 18 to 65 μg/g DW, while less overall variation of Zinc contents was true, ranging from 12.5 to 20 μg/g DW. Some evidence of consistency of genotype effects across environments suggest that significant gains for iron and zinc can be expected through breeding, particularly for iron if coupled with a high content of vitamin C considering the close association between iron availability and vitamin C. Concentration of vitamin C in potatoes is moderate to low compared with fruits and other vegetables, yet as a staple food, potatoes may be one of the highest contributors of vitamin C in the diets of people in many places around the world. Inheritance study using low and high concentration parents suggested that vitamin C concentration in tubers is highly heritable and hence increased levels could rapidly be achieved through selection of high concentration parents  Standard evaluation trials assessed iron, zinc and vitamin C contents in tuber samples from advanced breeding clones to document their nutritional values. Healthy and representative tubers with regard to tuber size of each clone  are picked up  from plots of two replications of 10 hill plots from trials conducted in pathogen and pest protected fields and grown following local procedures. Iron and Zinc content are determined by inductively coupled plasma–optical emission spectrophotometry (ICP) and concentrations expressed in mg/kg, dry weight (DW), while vitamin C is quantified by the spectrophotometric method and expressed in mg/100 g, fresh weight (FW).
"

	issues <- "
	No yield, fertilizer, irrigation, or exact calendar dates (single evaluation years mapped to planting_date; multi-year \"2005-2006\" left NA); Vitamin C (mentioned in abstract) is absent from the workbook.
	CIP Huancayo coordinates (-12.0264, -75.2449) are from gazetteer (geo_from_source = FALSE).
	"

	notes <- "
	Fresh-weight Fe/Zn columns (mg/100g FW) are omitted because they equal DW * DM / 1000.
	La Victoria is CIP's Huancayo station; Fe CONT. labels 2005-2006 rows Huancayo and Zn CONT. labels them La Victoria.
	Not processed: Standard Evaluation Trial for micronutrient content Dictionary.xls: documentation or a codebook, not an observation table.
	"

	uri <- "doi:10.21223/P3/YLQUNF"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Standard Evaluation Trial for micronutrient content Data.xls"]
	one <- function(sheet) {
		r <- as.data.frame(carobiner::read.excel(f, sheet=sheet, col_names=FALSE, col_types="text"))
		y <- r[3:nrow(r), ]
		t1 <- trimws(as.character(y[[1]]))
		v1 <- trimws(as.character(y[[2]]))
		# Drop embedded Control/CIP Number sub-headers and blank rows
		keep <- !is.na(v1) & nzchar(v1) & !(t1 %in% c("Set", "Control")) & !(v1 %in% c("Clone", "CIP Number"))
		y <- y[keep, ]
		num <- function(v) {
			z <- trimws(as.character(v))
			z[!nzchar(z) | z %in% c("NA", "Pend")] <- NA_character_
			as.numeric(z)
		}
		lab <- trimws(as.character(y[[11]]))
		lab[!nzchar(lab)] <- NA_character_
		data.frame(
			trial_id = trimws(as.character(y[[1]])),
			variety = trimws(as.character(y[[2]])),
			yield_moisture = 100 - num(y[[4]]),
			dw = num(y[[6]]),
			eval_label_ = lab
		)
	}
	fe <- one("Fe CONT.")
	zn <- one("Zn CONT.")
	fe$dw <- fe$dw / 1000
	zn$dw <- zn$dw / 1000
	names(fe)[names(fe) == "dw"] <- "tuber_Fe"
	names(zn)[names(zn) == "dw"] <- "tuber_Zn"
	fe$location <- sub("-[0-9]{4}(-[0-9]{4})?$", "", fe$eval_label_)
	zn$location <- sub("-[0-9]{4}(-[0-9]{4})?$", "", zn$eval_label_)
	fe$year_ <- sub("^.*-([0-9]{4}(-[0-9]{4})?)$", "\\1", fe$eval_label_)
	zn$year_ <- sub("^.*-([0-9]{4}(-[0-9]{4})?)$", "\\1", zn$eval_label_)
	fe$row_seq_ <- ave(seq_len(nrow(fe)), fe$trial_id, fe$variety, fe$year_, FUN=seq_along)
	zn$row_seq_ <- ave(seq_len(nrow(zn)), zn$trial_id, zn$variety, zn$year_, FUN=seq_along)
	key <- c("trial_id", "variety", "year_", "row_seq_")
	d <- merge(fe, zn[, c(key, "yield_moisture", "eval_label_", "location", "tuber_Zn")], by=key, all=TRUE, suffixes=c("", "_zn"))
	for (col in c("yield_moisture", "eval_label_", "location")) {
		zc <- paste0(col, "_zn")
		miss <- is.na(d[[col]])
		d[[col]][miss] <- d[[zc]][miss]
		d[[zc]] <- NULL
	}
	d$planting_date <- ifelse(grepl("^[0-9]{4}$", d$year_), d$year_, NA_character_)
	d$trial_id <- ifelse(!is.na(d$year_) & nzchar(d$year_), paste0("Set", d$trial_id, "_", d$year_), paste0("Set", d$trial_id))
	d$row_seq_ <- NULL
	d$year_ <- NULL
	d$eval_label_ <- NULL
	d$crop <- "potato"
	d$treatment <- d$variety
	d$country <- "Peru"
	d$adm1 <- "Junín"
	d$adm2 <- "Huancayo"
	d$location[is.na(d$location) | !nzchar(d$location)] <- "Huancayo"
	# CIP Huancayo / La Victoria station gazetteer coordinates
	d$latitude <- -12.0264
	d$longitude <- -75.2449
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
