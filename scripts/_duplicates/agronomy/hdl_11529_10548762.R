# R script for "carob"
# license: GPL (>=3)

## REJECTED
# The 36 yields are the three-year means of the yields by plot and year in hdl:11529/10548753.

## NEW VARIABLES
# scenario: climate-smart agriculture management portfolio (Sc1-Sc6)

carob_script <- function(path) {

"
Intensive tillage operations, indiscriminate use of irrigation water, chemical fertilizers, and pesticides and crop biomass burning have made the conventional rice-wheat (RW) system highly energy intensive and inefficient. In the recent past, portfolios of climate-smart agricultural practices (CSAP) have been promoted as a potential alternative to improve the energy efficiency in conventional RW system. Therefore, to evaluate the energy input-output relation, energy flow and economic efficiency in various combinations of crop management options, a 3-year (2014-2017) on-farm study was conducted at Karnal, India. Various portfolio of management practices; Sc1-Business as usual (BAU) or Conventional tillage (CT) without residue, Sc2-CT with residue, Sc3-Reduce tillage (RT) with residue + recommended dose of fertilizer (RDF), Sc4-RT/Zero tillage (ZT) with residue + RDF, Sc5-ZT with residue + RDF + GreenSeeker + Tensiometer, Sc6-Sc5 + Nutrient expert were investigated.
"

issues <- "
	DUPLICATE. The 36 yields are the means of the yields of three years in hdl:11529/10548753.
"

notes <- "
	On-farm 3-year mean rice-wheat scenarios across three villages in Karnal, Haryana, India, 2014-2017 (Kakraliya et al. 2022, Scientific Reports).
	RCBD, 1000 m2 plots, irrigated system from Methods; Karnal district centroid imputed because replicates 1-3 omit village names.
	Table 5 specifies Sc4 tillage as reduced tillage in rice and zero tillage (none) in wheat (confirmed by tillage energy columns).
	Grain yield is kg/ha; workbook Fertilizers column is energy input (MJ/ha), not nutrient rate; Sc1-Sc6 summary rows excluded.
	MISSING: N_fertilizer, P_fertilizer, K_fertilizer (Table 5 reports scenario averages only), yield_moisture, planting_date, harvest_date.
	NOT PROCESSED: calculated energy, GHG, and economic columns; System, RW energy, and Economics sheets; bundled paper PDF.
"

	uri <- "hdl:11529/10548762"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; CSSRI; HAU",
		publication = "doi:10.1038/s41598-022-12686-4",
		project = NA,
		design = "RCBD",
		data_type = "on-farm experiment",
		treatment_vars = "scenario;land_prep_method;residue_prevcrop_used",
		response_vars = "yield",
		related_to = "overlaps:hdl_11529_10548753",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 50
	)

	f <- ff[basename(ff) == "Kakraliya et al Scientific Reports 2022.xlsx"]
	label <- c(
		"1" = "Sc1 conventional tillage without residue",
		"2" = "Sc2 conventional tillage with residue",
		"3" = "Sc3 reduced tillage with residue and recommended fertilizer",
		"4" = "Sc4 reduced tillage (rice) / zero tillage (wheat) with residue and recommended fertilizer",
		"5" = "Sc5 zero tillage with residue, recommended fertilizer, GreenSeeker and tensiometer",
		"6" = "Sc6 Sc5 plus Nutrient Expert"
	)

	one <- function(sheet, crop) {
		r <- carobiner::read.excel(f, sheet=sheet)
		y <- as.numeric(r$`Grain yield`)
		sc <- as.character(r$Scenarios)
		keep <- as.character(r$Rep) %in% c("1", "2", "3") & sc %in% names(label) & !is.na(y)
		sc <- sc[keep]
		# Table 5 (p. 10): Sc4 is reduced tillage in rice and zero tillage (none) in wheat
		prep <- c("1"="conventional", "2"="conventional", "3"="reduced tillage",
			"4"=if (crop == "rice") "reduced tillage" else "none", "5"="none", "6"="none")
		data.frame(
			country = "India",
			adm1 = "Haryana",
			adm2 = "Karnal",
			location = "Karnal",
			latitude = 29.793,
			longitude = 76.947,
			trial_id = paste("Karnal", crop, "2014-2017"),
			crop = crop,
			rep = as.integer(as.character(r$Rep[keep])),
			treatment = unname(label[sc]),
			scenario = paste0("Sc", sc),
			land_prep_method = unname(prep[sc]),
			residue_prevcrop_used = sc != "1",
			plot_area = 1000,
			yield = y[keep],
			yield_part = "grain",
			irrigated = TRUE,
			on_farm = TRUE,
			is_survey = FALSE,
			geo_from_source = FALSE,
			geo_uncertainty = 15000
		)
	}

	d <- carobiner::bindr(one("Rice", "rice"), one("Wheat", "wheat"))
	d$record_id <- as.integer(seq_len(nrow(d)))
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
