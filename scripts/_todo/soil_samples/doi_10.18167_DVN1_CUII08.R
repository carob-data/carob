# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_P_water: water-extractable inorganic P in soil solution, mg/L (checked soil_P, soil_P_total)
# soil_P_DGT: DGT-measured inorganic P in soil solution, mg/L (checked soil_P, soil_P_total)

carob_script <- function(path) {

"
Replication Data for: \"Phosphorus sorption capacity and availability along a toposequence of agricultural soils: distinct effects of soil type and decadal fertilizer applications\"

Dataset of the paper entitled \"Phosphorus sorption capacity and availability along a toposequence of agricultural soils: distinct effects of soil type and decadal fertilizer applications\".
Five field trials where mineral and organic fertilizers were applied for a decade along a toposequence (two andosols, one andic cambisol, one nitisol and one arenosol) were investigated. Legacy phosphorus (i‧e. phosphorus accumulated in soil with fertilizer applications minus phosphorus lost by plant uptake, erosion and leaching) was used to study the effect of fertilizer application rate. Phosphorus availability was determined by classic extractions and by the diffusive gradients in thin films technique. The solid-solution partitioning coefficient of inorganic phosphorus was determined to assess the soil Pi sorption capacity.
"

	issues <- "
	Fertilizer history, trial site names, and exact plot coordinates are absent from data and paper.
	Sampling depths (0-15 cm on no-till Andosols/Arenosol, incorporation depth on tilled soils) are not in the data table.
	Olsen, Olsen-Dabin, and total P exceed terminag maxima on volcanic Andosols; Pi-DGT has one slightly negative value (-0.00036 mg/L).
	"

	notes <- "
	Laboratory phosphorus extractions on soil collected from five field trials along a toposequence in Réunion (Nobile et al., 2018, doi:10.1111/sum.12457).
	Dataverse_Nobile et al_SUM_230323.xlsx is used; the older 180919 file has the same extractions without P-total.
	All three mg/kg inorganic P extractions (Pi-Olsen, Pi-Olsen-Dabin, Pi-CaCl2) are stored in long format (soil_P + soil_P_method).
	Pi-water and Pi-DGT are solution concentrations in mg/L (readme), stored in d as soil_P_water and soil_P_DGT.
	P-total is g/kg, converted to mg/kg (* 1000).
	Approximate Réunion Island centroid is used (geo_from_source = FALSE, geo_uncertainty = 30000 m).
	Not processed: Dataverse_Nobile et al_SUM_180919.xlsx: older version of the 230323 workbook without P-total.
	Not processed: Pr-24h and Pr-1min: calculated isotopic-exchange values (Eq. 2 in paper).
	"

	uri <- "doi:10.18167/DVN1/CUII08"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIRAD; IRD",
		publication = "doi:10.1111/sum.12457",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_contributor = "Robert Hijmans",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Dataverse_Nobile et al_SUM_230323.xlsx"]
	r <- carobiner::read.excel(f, sheet="Data", na=c("", "NA"), fix_names=TRUE)

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		country = "Réunion",
		# Approximate Réunion Island centroid (exact trial coordinates not in doi:10.1111/sum.12457)
		latitude = -21.115,
		longitude = 55.536,
		geo_uncertainty = 30000,
		sample_id = paste(r$Number, r$Replicate, sep="-"),
		rep = as.integer(r$Replicate),
		soil_type = r$Soil.type,
		soil_P_water = r$Pi.water,
		soil_P_DGT = r$Pi.DGT,
		# g/kg -> mg/kg
		soil_P_total = r$P.total * 1000,
		on_farm = FALSE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)

	dlong <- rbind(
		data.frame(record_id = d$record_id, soil_P_method = "Olsen", soil_P = r$Pi.Olsen),
		data.frame(record_id = d$record_id, soil_P_method = "Olsen-Dabin", soil_P = r$Pi.Olsen.Dabin),
		data.frame(record_id = d$record_id, soil_P_method = "CaCl2", soil_P = r$Pi.CaCl2)
	)
	dlong <- dlong[!is.na(dlong$soil_P), ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
