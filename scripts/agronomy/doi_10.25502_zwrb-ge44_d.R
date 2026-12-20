# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Under best planting practices, the effect of land preparation on cassava root yield in Nigeria

ACAI is a 5 year Bill & Melinda Gates Foundation funded project in 5 countries in Africa (Nigeria and Tanzania) providing tailored agronomic advice to small scale cassava growers in the target countries. The project delivers agronomic solutions to improve cassava root yield and quality and the necessary knowledge base and applications for accessing this knowledge to cassava scaling partners and ultimately farmers in the target countries while instituting the necessary capacity and skills for national system scientists to engage in transformative cassava agronomy.
"

issues <- "
	Fertilizer use is a treatment (F0 vs F1), but nutrient amounts and fertilizer type are not provided.
	Herbicide application method (HB protocol vs FC farmer's choice) lacks product/timing details.
"

notes <- "
	harvestDate in bpp_ckan.csv uses m/d/Y format (e.g. 4/29/2017) and is parsed with %m/%d/%Y.
	Four exact duplicate plot records in bpp_ckan.csv (ACPONG001309, ACPONG002122, ACPONG001185) were removed with unique().
	plant_density (10,000 vs 12,500 plants/ha) is a treatment factor (P10 vs P12.5 in Trt_Code).
	root_infection is computed as diseased / (diseased + small + marketable) fresh root weight * 100.
	Not reported in source: location/coordinates, planting_date, plot_area, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, fertilizer_type, yield_moisture.
	Not processed: tuberizedRootsFW, tuberizedMarketableRootsFW, tuberizedSmallRootsFW, and *FWss (per-plot weights with no plot area, so cannot be converted to kg/ha); bpp_ckan_treatment.csv and data_dictionary_acai_bpp_ckan.csv (codebooks).
"

	uri <- "doi:10.25502/zwrb-ge44/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization="IITA",
		publication=NA,
		project="ACAI",
		design=NA,
		data_type="on-farm experiment",
		treatment_vars="fertilizer_used;land_prep_method",
		response_vars="root_infection",
		carob_contributor="Illiana Kwenda",
		carob_date="2026-07-17",
		carob_completion=100,
		carob_effort=5
	)

	f1 <- ff[basename(ff) == "bpp_ckan.csv"]
	r1 <- read.csv(f1)

	tot_fw <- r1$tuberizedDiseasedRootsFW + r1$tuberizedSmallRootsFW + r1$tuberizedMarketableRootsFW
	d <- data.frame(
		trial_id=as.character(r1$trial_ID),
		country="Nigeria",
		plot_id=as.character(r1$plotID),
		harvest_date=as.character(as.Date(r1$harvestDate, format="%m/%d/%Y")),
		treatment=as.character(r1$Trt_Code),
		plant_density=as.numeric(r1$plant_density_per_.ha),
		land_prep_method=paste(r1$ploughing, r1$flat_ridge),
		root_infection=ifelse(tot_fw > 0, (r1$tuberizedDiseasedRootsFW / tot_fw) * 100, NA_real_),
		fertilizer_used=r1$Fertilizer == "Fertilizers applied",
		crop="cassava"
	)

	d$land_prep_method <- carobiner::replace_values(d$land_prep_method,
		c("Single plough Flat", "Single plough Ridged", "Double plough Flat",
		  "Double plough Ridged", "Zero tillage Flat", "Zero tillage Ridged"),
		c("single ploughing", "single ploughing;ridge tillage", "double ploughing",
		  "double ploughing;ridge tillage", "none", "ridge tillage"))

	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$yield_part <- "roots"
	d$yield_isfresh <- TRUE
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

