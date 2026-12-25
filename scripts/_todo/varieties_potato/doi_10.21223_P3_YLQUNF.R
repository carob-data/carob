# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial for micronutrient content

Iron (Fe), zinc (Zn) and vitamins A and C are among the most widespread nutrient deficiencies in developing countries. Potato genotypes display from moderate to large ranges of mineral content. A survey of advanced breeding clones and cultivars showed broad range of iron contents extending from 18 to 65 μg/g DW, while less overall variation of Zinc contents was true, ranging from 12.5 to 20 μg/g DW. Some evidence of consistency of genotype effects across environments suggest that significant gains for iron and zinc can be expected through breeding, particularly for iron if coupled with a high content of vitamin C considering the close association between iron availability and vitamin C. Concentration of vitamin C in potatoes is moderate to low compared with fruits and other vegetables, yet as a staple food, potatoes may be one of the highest contributors of vitamin C in the diets of people in many places around the world. Inheritance study using low and high concentration parents suggested that vitamin C concentration in tubers is highly heritable and hence increased levels could rapidly be achieved through selection of high concentration parents  Standard evaluation trials assessed iron, zinc and vitamin C contents in tuber samples from advanced breeding clones to document their nutritional values. Healthy and representative tubers with regard to tuber size of each clone  are picked up  from plots of two replications of 10 hill plots from trials conducted in pathogen and pest protected fields and grown following local procedures. Iron and Zinc content are determined by inductively coupled plasma–optical emission spectrophotometry (ICP) and concentrations expressed in mg/kg, dry weight (DW), while vitamin C is quantified by the spectrophotometric method and expressed in mg/100 g, fresh weight (FW).
"

issues <- "
	The Control (high/low) rows give values that do not match the main block for the same clones.
	Vitamin C is described in the abstract but is not in this workbook.
	The clone evaluated in \"Huancayo-2005-2006\" has no single evaluation year, so no planting_date.
"

notes <- "
	MISSING: yield, yield_part, planting and harvest dates (evaluation year only), fertilizer, irrigation.
	The Fe and the Zn sheet are merged on Set and Clone, which is a unique key in both sheets.
	Dry matter and evaluation year agree for the 131 clones in both sheets; 2 are only in Fe, 3 only in Zn.
	Iron and zinc are converted from mg/kg dry weight to mg/g.
	yield_moisture is 100 - the percentage dry matter of the tubers.
	The Fe sheet labels the highland site Huancayo and the Zn sheet La Victoria for the same clones.
	La Victoria is in the CIP Santa Ana station area near Huancayo, so location is Huancayo throughout.
	NOT PROCESSED
	S.D. columns (5, 7 and 9) and the repeated dry-weight column 10, which equals column 6.
	Fe and Zn in mg/100 g fresh weight (column 8): computed from the dry weight and the dry matter.
	Control (high/low for dw/fw) rows; they name CIP381381.9 \"Rukinzo\" and CIP399052.3 B1C5.
	Standard Evaluation Trial for micronutrient content Dictionary.xls: a codebook, not data.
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
		response_vars = "tuber_Fe;tuber_Zn;yield_moisture",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Standard Evaluation Trial for micronutrient content Data.xls"]

	## Both sheets have the same layout: two header rows, then the clones, then a blank row and a
	## "Control" block that reports which clone was highest and lowest on a dry and a fresh weight
	## basis. Column 4 is the percentage dry matter and column 6 the content in mg/kg dry weight.
	one <- function(sheet, nutrient) {
		r <- as.data.frame(carobiner::read.excel(f, sheet=sheet, col_names=FALSE, col_types="text"))
		b <- r[3:(which(trimws(as.character(r[[2]])) == "CIP Number") - 2), ]
		x <- data.frame(
			set = trimws(as.character(b[[1]])),
			variety = trimws(as.character(b[[2]])),
			variety_population = trimws(as.character(b[[3]])),
			yield_moisture = 100 - as.numeric(b[[4]]),
			label = trimws(as.character(b[[11]]))
		)
		x[[nutrient]] <- as.numeric(b[[6]]) / 1000
		x
	}
	fe <- one("Fe CONT.", "tuber_Fe")
	zn <- one("Zn CONT.", "tuber_Zn")

	d <- merge(fe, zn, by=c("set", "variety"), all=TRUE, suffixes=c("", "_zn"))
	## the clones measured in only one of the two sheets take their Primary Trait, dry matter and
	## evaluation label from that sheet
	for (v in c("variety_population", "yield_moisture", "label")) {
		z <- paste0(v, "_zn")
		d[[v]][is.na(d[[v]])] <- d[[z]][is.na(d[[v]])]
		d[[z]] <- NULL
	}

	## the label gives the site and the year of evaluation, e.g. "Huancayo-2005" or "La Victoria-2006"
	year <- sub("^[^-]+-", "", d$label)
	d$trial_id <- paste0("Huancayo_", year)
	d$planting_date <- ifelse(grepl("^[0-9]{4}$", year), year, NA_character_)
	d$label <- NULL
	d$set <- NULL
	d$variety_code <- d$variety
	d$treatment <- d$variety
	d$crop <- "potato"
	d$country <- "Peru"
	d$adm1 <- "Junín"
	d$adm2 <- "Huancayo"
	d$location <- "Huancayo"
	## CIP Santa Ana station, https://www.cgiar.org/locations/peru-cip-station-santa-ana
	d$latitude <- -12.0111
	d$longitude <- -75.2235
	d$geo_uncertainty <- 10000
	d$geo_source <- "https://www.cgiar.org/locations/peru-cip-station-santa-ana"
	d$geo_from_source <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
