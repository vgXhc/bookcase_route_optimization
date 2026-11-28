get_bookcases <- function(bbox) {
  query <- opq(bbox = bbox) |> 
    add_osm_feature(key = "amenity", value = "public_bookcase")
  osmdata(query)
}

write_query_json <- function(start_location, bookcases, transpo_mode, return_to_start) {
  paste0(
    "\{
  \"vehicles\": [
    {
      "vehicle_id": "my_vehicle",
      "type_id": "my_bike",
      "shifts": [
      {
         "shift_id": "shift_1",
         "return_to_depot": false,
         "start_address": {
            "location_id": "route_start",
            "lon": -89.423975,
            "lat": 43.068260
         }
      }
      ]
    }
  ],
  "vehicle_types": [
    {
      "type_id": "my_mode",
      "profile": "foot"
    }
  ],
  "services": [{"id":"9667199097","name":"Little Free Library","address":{"location_id":"test","lon":-89.4422365,"lat":43.0454977}},{"id":"12879121853","name":null,"address":{"location_id":"test","lon":-89.4444519,"lat":43.0467249}},{"id":"13835850733","name":"Little Free Library","address":{"location_id":"test","lon":-89.4403377,"lat":43.0565323}},{"id":"13835990998","name":"Little Free Library","address":{"location_id":"test","lon":-89.4420675,"lat":43.0413984}},{"id":"13835990999","name":"Little Free Library","address":{"location_id":"test","lon":-89.4435387,"lat":43.0427912}},{"id":"13836000266","name":"Little Free Library","address":{"location_id":"test","lon":-89.4395002,"lat":43.0460808}},{"id":"13836000267","name":"Little Free Library","address":{"location_id":"test","lon":-89.4478696,"lat":43.0422198}},{"id":"13836000268","name":"Little Free Library","address":{"location_id":"test","lon":-89.4448195,"lat":43.0409589}},{"id":"13836000269","name":"Little Free Library","address":{"location_id":"test","lon":-89.4445881,"lat":43.0411268}}],
  "configuration": {
    "routing": {
      "calc_points": false
    }
  }
}"
  )
}