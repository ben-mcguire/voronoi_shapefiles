# Custom Precinct Shapefiles

### Purpose
There are many ways that Senate campaigns use the concept of a voting precinct. In many cases, this constitutes the best and most granular geographic concept for a voting result - which means that it becomes the cornerstone of election projection, score validation, and score correction in both live scenarios (e.g., election night reporting) and general analysis (e.g., logit swinging support scores to match actual precinct results).

In the cases mentioned above, precision in the concept of a precinct is crucial; it is our best lever to accurately impute many characteristics to a person, and guess their support level for our candidates. For this reason, precinct tracking and collection of up-to-date precinct shapefiles is a constant challenge for state parties and campaigns.

However, there are also points in the cycle when the precise mapping of precincts might not actually serve a real functional purpose. For example, if we are thinking through turfs and the allocation of precincts to paid versus volunteer canvassers for a campaign phase, having a hyper-accurate map of precinct boundaries is no more useful than having a good idea of where the precinct lies (e.g., 'On that same side of town', 'South of the main highway'). Similarly, if we are providing a summary analysis on how support has changed across a whole county or state, having basic fidelity to precinct shapes is likely just as effective in communicating our point as a perfect precinct shapefile.

For these reporting tasks, we can substitute the very manual effort required to track down and maintain precise shapefiles, with an automated process that estimates likely precinct boundaries based on the voting addresses of the voters who are assigned that precinct on the voterfile.

### Process
This repo holds R code that can be used to coerce the latitude and longitude pairs from voter's addresses into estimated precinct shapefiles using Voronoi tessellation as an estimator. Voronoi tessellations are a simple way to classify two-dimensional space and are hardly the only method one could use for this process (e.g., k-means clustering) - I use it here because it is relatively flexible to user inputs and adjustments, the shapes produced using this method run quickly and relatively cheaply on a local machine even for large states / counties, and they have reasonably good visible fidelity to actual precinct lines.

#### Voronoi Tessellation
![Voronoi tessellation example](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/Euclidean_Voronoi_diagram.svg.png)

We start by picking a geography - as an example, I've selected Columbiana County, Ohio. It has some useful features that we can examine for the purposes of this mapping process - both regular and irregular geometries, smooth and complex boundaries, and some non-contiguous geometries.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/1.png)

For context, we can see that households are mapped on a grid pattern in most of the more rural areas, and clustered into neighborhoods in denser regions.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/2.png)

First, we run a naive voronoi classification for every point - what is the two-dimensional region for which that space is closer to that address than any other address on the map?

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/3.png)

Now, we can check for areas where slivers are next to others from the same precinct, or whether they are disconnected from the largest contiguous grouping of like slivers.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/4.png)

Based on an arbitrary classifier (e.g., we will only keep secondary fragments if they're at least 50% as large as the largest contiguous group), we reclassify secondary segments.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/5.png)

To reduce file size and complexity, and to make the precincts visually usable for reporting, we apply some basic smoothing.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/6.png)

Physical addresses in rural areas are frequently located on the boundaries of precincts, but this is not frequently not the case in urban areas.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/7.png)

Now, we have smoothed, estimated precinct shapes to do any kind of reporting we want, all run locally and using only our *democrats.analytics.person* dataset.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/8.png)

It's useful to remember the kinds of error that this method will be most prone to - the reassignment process will make lots of mistakes depending on the complexity of the actual shapes involved, and we'll frequently make mistakes when smoothing boundaries, especially given variance in the quality of the latitude-longitude data we have access to.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/9.png)

However, the boundaries produced with this method have reasonable fidelity to the actual precinct boundaries of a county, which makes them useful for reporting in a pinch, and **much** cheaper to build and maintain than actual legal boundaries.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/10.png)

The process works relatively well and quickly, even in very dense areas, and - this is a quick and dirty precinct map for Washington, DC, using a free public voterfile geocoded for free using public USPS APIs.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/11.png)

It's definitely not perfect - particularly around larger parks and water features - but gives us a free, controllable tool for precinct reporting, for any geography where we have a voter file.

![](https://github.com/SenateDems/26_analytics/blob/main/custom_precinct_shapefiles/images/12.png)
