# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Standard evaluation trial for Vitamin C content documentation of CIP advanced breeding clones

Iron (Fe), zinc (Zn) and vitamins A and C are among the most widespread nutrient deficiencies in developing countries. Potato genotypes display from moderate to large ranges of mineral content. A survey of advanced breeding clones and cultivars showed broad range of iron contents extending from 18 to 65 μg/g DW, while less overall variation of Zinc contents was true, ranging from 12.5 to 20 μg/g DW.  Some evidence of consistency of genotype effects across environments suggest that significant gains for iron and zinc can be expected through breeding, particularly for iron if coupled with a high content of vitamin C considering the close association between iron availability and vitamin C. Concentration of vitamin C in potatoes is moderate to low compared with fruits and other vegetables, yet as a staple food, potatoes may be one of the highest contributors of vitamin C in the diets of people in many places around the world. Inheritance study using low and high concentration parents suggested that vitamin C concentration in tubers is highly heritable and hence increased levels could rapidly be achieved through selection of high concentration parents  Standard evaluation trials assessed iron, zinc and vitamin C contents in tuber samples from advanced breeding clones to document their nutritional values. Healthy and representative tubers with regard to tuber size of each clone  are picked up  from plots of two replications of 10 hill plots from trials conducted in pathogen and pest protected fields and grown following local procedures. Iron and Zinc content are determined by inductively coupled plasma–optical emission spectrophotometry (ICP) and concentrations expressed in mg/kg, dry weight (DW), while vitamin C is quantified by the spectrophotometric method and expressed in mg/100 g, fresh weight (FW)
"

issues <- "
	No yield, fertilizer, irrigation or exact planting and harvest dates (year only); the clone evaluated in \"Huancayo-2005-2006\" has no planting_date.
"

notes <- "
	Coordinates are for the CIP Huancayo station (gazetteer).
	Dry matter is \"Pend\" (pending) for 29 clones evaluated in 2008, so yield_moisture is NA for them.
	vitamin_C is from the first fresh-weight column; the repeated column at the end of the sheet has a typo for CIP391930.1 (20 instead of 29; 125 mg/100g DW x 23% DM = 28.75).
	Not processed: S.D. columns, Vict. C (mg/100DW) (dry-weight basis of vitamin_C), and the two control rows (high and low for dw/fw) at the end of the sheet.
"

	uri <- "doi:10.21223/P3/AZUJB4"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "vitamin_C;yield_moisture",
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-20",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Standard Evaluation Trial for Vitamin C Content Data.xls"]
	r <- carobiner::read.excel(f, sheet="VIT.C", na=c("", "NA", "Pend"))
	names(r) <- trimws(names(r))

	clone <- trimws(as.character(r$Clone))
	loc <- trimws(as.character(r[["Locality and Year of Evaluation"]]))
	dm <- trimws(as.character(r[["Highland Tropic"]]))
	ok <- !is.na(clone) & nzchar(clone) & clone != "Clone"
	ok <- ok & !(dm %in% c("Highland Tropic", "Dry Matter"))
	ok <- ok & !is.na(loc) & nzchar(loc) & loc != "Locality and Year of Evaluation"
	r <- r[ok, ]
	clone <- clone[ok]
	loc <- loc[ok]
	place <- sub("-.*", "", loc)
	year <- sub("^[^-]+-?", "", loc)

	d <- data.frame(
		trial_id = paste0(place, "_", year),
		country = "Peru",
		adm1 = "Junín",
		adm2 = "Huancayo",
		location = place,
		latitude = -12.0264,
		longitude = -75.2449,
		geo_uncertainty = 2000,
		geo_source = "gazetteer",
		planting_date = ifelse(grepl("^[0-9]{4}$", year), year, NA_character_),
		crop = "potato",
		variety = clone,
		variety_code = clone,
		treatment = clone,
		variety_population = r[["Primary Trait"]],
		yield_moisture = 100 - as.numeric(r[["Highland Tropic"]]),
		vitamin_C = as.numeric(r[["...8"]]),
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
