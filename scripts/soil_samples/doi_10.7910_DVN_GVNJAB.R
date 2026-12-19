# R script for "carob"


carob_script <- function(path) {
  
"Physical topsoil properties in Murugusi, Western Kenya"
  
	uri <- "doi:10.7910/DVN/GVNJAB"
	group <- "soil_samples"

	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4,
		project= NA,
		publication= NA,
		data_organization = "CIAT; WWF",
		data_type = "survey", 
		response_vars = "none",
		treatment_vars = "none",
		carob_contributor="Andrew Sila", 
		carob_effort = NA,
		carob_date="2023-09-28"
	)
  
  # No need to read the table with MIR data
	f <- ff[basename(ff) == "02 soil_samples-data.xlsx"]
	r <- data.frame(carobiner::read.excel(f))

	v <- terra::vect(as.matrix(r[, c("POINT_X_utm36N", "POINT_Y_utm36N")]), 
							crs="+proj=utm +zone=36")
	v <- terra::project(v, "+proj=longlat") |> terra::crds()

	d <- data.frame(
		trial_id = r$Lab_id,
		soil_bd = r$bd_020,
		soil_total_carbon = r$TC_020,
		soil_clay = r$clay_020,
		soil_sand = r$sand_020,
		latitude = v[, 2],
		longitude = v[, 1],
		geo_from_source = TRUE,
		country = "Kenya",
		depth_top = 0,
		depth_bottom = 20
	)
	
	carobiner::write_files(meta, d, path=path)
}



