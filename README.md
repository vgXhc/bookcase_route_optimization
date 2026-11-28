# bookcase_route_optimization
Surveying public bookcases in an efficient manner

1. Get the bookcase locations 

Because the Overpass public APIs are generally overloaded, go to [the Overpass Turbo website](https://overpass-turbo.eu/#) and run this query to retrieve all public bookcases that likely don't have imagery in a bounding box.

```
[out:json][timeout:60];
(
  node["amenity"="public_bookcase"][!"panoramax"]({{bbox}});
);
out body;
>;
out skel qt;
```

Here's a [direct link](https://overpass-turbo.eu/?Q=%5Bout%3Ajson%5D%5Btimeout%3A60%5D%3B%0A%28%0A%20%20node%5B%22amenity%22%3D%22public_bookcase%22%5D%5B%21%22panoramax%22%5D%28%7B%7Bbbox%7D%7D%29%3B%0A%29%3B%0Aout%20body%3B%0A%3E%3B%0Aout%20skel%20qt%3B&C=43.069139%3B-89.40279%3B12) to the Overpass query.

1. Download the results as a geojson file

![Screenshot](img/screenshot_geojson.png)
