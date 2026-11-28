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

1. Download the results as a geojson file

![Screenshot]("img/screenshot_geojson.png")