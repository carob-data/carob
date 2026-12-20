# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Land and Soil Health Assessment in the Nile-Congo Sentinel Landscape

The LDSF was carried out at two-100 km2 sites within the Nile-Congo Sentinel Landscape: Kericho in Kenya.  
The LDSF is a spatially stratified, randomized sampling design, developed to provide a biophysical baseline at landscape level and a monitoring and evaluation framework for assessing processes of land degradation and effectiveness of rehabilitation measures over time. 
Measured variables include: land cover, tree and shrub densities, tree biodiversity, erosion prevalence, infiltration capacity, along with an assessment of impact to habitat and occurrence of soil conservation structures. Soil samples were also collected (320 top (0-20 cm) and sub (20-50 cm) soil samples per site) and were processed in Burkina Faso.  Processed samples were subjected to infrared spectroscopy and wet chemistry analysis. These combined data sets will be used to assess soil and ecosystem health for the landscape in more detail.
"

	issues <- "
	Soil IR spectra and wet-chemistry analyses mentioned in the abstract are not included in this deposit.
	"

	notes <- "
	Kericho LDSF field protocol survey (156 plots of 1000 m2 in Kericho, Kenya, Aug-Sep 2015).
	Plot area (1000 m2) comes from the LDSF codebook (4. ldsf_description of codesv4.tab).
	land_slope is the mean of downhill and uphill slope measurements (SlopeDn, SlopeUp); VegStructure is mapped to land_use.
	Not processed: Subplot-level cover ratings (WdCovRate1-4, HerbCovRate1-4, RockCover1-4), erosion codes (Erosion1-4), auger depths (AugDepth1-4), and hand-texture feel/ribbon codes (TS*/SS*).
	Not processed: Tree and shrub subplot counts, heights, DBH, and species lists (Tr*/Sh*).
	Not processed: Vegetation presence flags, land-use history text, human impact scores, and observer notes.
	Not processed: 0.Disclaimer.pdf, 1. ldsfFieldGuide_2013_v4.pdf, 4. ldsf_description of codesv4.tab: field guide and codebook, not data tables.
	"

	uri <- "doi:10.34725/DVN/BOFN8B"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=2,
		data_organization = "ICRAF",
		publication = NA,
		project = "LDSF Nile-Congo Sentinel Landscape",
		design = "LDSF spatially stratified randomized plots",
		data_type = "survey",
		treatment_vars = NA,
		response_vars = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 50,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Kericho ldsf for database.csv"]
	r <- read.csv(f, check.names=FALSE, na.strings=c("", "NA"))

	cult <- tolower(trimws(as.character(r$PlotCultMgd)))
	fl <- tolower(trimws(as.character(r$PlotFlood)))
	slope <- rowMeans(cbind(as.numeric(r$SlopeDn), as.numeric(r$SlopeUp)), na.rm=TRUE)
	slope[is.nan(slope)] <- NA_real_
	sdate <- carobiner::parse_dates(r$Date, order="mdy")

	d <- data.frame(
		country = carobiner::fix_name(r$Country, "title"),
		adm1 = "Kericho",
		location = carobiner::fix_name(r$Site, "title"),
		plot_id = as.character(r$Plot),
		# Codebook: plot area is 1000 sq. meters
		plot_area = 1000,
		sample_id = paste(r$Site, r$Cluster, r$Plot, sep="_"),
		latitude = as.numeric(r$Latitude),
		longitude = as.numeric(r$Longitude),
		elevation = as.numeric(r$Altitude),
		geo_uncertainty = as.numeric(r$Accuracy),
		geo_from_source = TRUE,
		date = sdate,
		soil_sample_date = sdate,
		land_use = tolower(trimws(as.character(r$VegStructure))),
		land_form = r$MajLform,
		landscape_position = r$PosTopoSeq,
		land_slope = slope,
		flooded = ifelse(fl == "yes", TRUE, ifelse(fl == "no", FALSE, NA)),
		on_farm = ifelse(cult == "yes", TRUE, ifelse(cult == "no", FALSE, NA)),
		is_survey = TRUE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
