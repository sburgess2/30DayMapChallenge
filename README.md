# 30 Day Map Challenge

My contributions to the #30DayMapChallenge. This challenge is hosted by Topi Tjukanov (https://github.com/tjukanovt/30DayMapChallenge). Each day has a different theme.

## 2026

This was my first year participating in this challenge. The only goal I had was to complete at least 15 maps and to learn more about maps along the way. 

### Day 2: Lines

At the end of March / beginning of April I spent two weeks in Bhutan on holiday with a friend. This is such a beautiful country. For my first map for this challenge I plotted the travel route that we took on day 3 of our holiday in Bhutan. Note the very windy road! I don't think we ever drove faster than 50 km/h because the roads were so windy.


<img src="2026/Day2/output/day3_bhutan.png" width="100%">

### Day 3: Polygons

After two work trips and one holiday, Bhutan holds a special place in my heart. Here's another Bhutan map. This time, showing the protected areas of Bhutan. Just over 50% of Bhutan is protected! Apparently, the Torsa Strict Nature Reserve has no human inhabitants.

<img src="2026/Day3/output/day03-bhutan-protected-areas.png" width="100%">

### Day 4: Clusters

For this challenge, I recreated a map from a project about the invasive weed *Phragmites karka*, which I worked on last year for the Awahuri Forest Kitchener Park Trust. *P. karka* spreads rapidly and it has been located across the North Island of New Zealand with heavy infestations in the Manawatū-Whanganui region, including a park located just outside of the town of Feilding called Awahuri Forest Park. This weed can grow up to heights of 4 m and its rhizomes can grow up to 6-8 m per year. This weed is an issue in New Zealand because it can outcompete native shrubs and grasses, it can block streams and even lift concrete and penetrate roads. For this map I used QGIS to make a template of where this weed clusters around the park and saved these patches as a GeoPackage. Then I loaded the patches into R with the sf package. The basemap is built from OpenStreetMap data (the park area, roads and stream).

<img src="2026/Day4/output/day04-karka-clusters.png" width="100%">

### Day 7: 10 minute map

For this challenge I adapted some code from another project to show where Dwarf Mistletoe (*Korthalsella salicornioides*) has been logged in New Zealand using iNaturalist. This plant is an endemic plant and grows on Mānuka or Kānuka. See https://www.nzpcn.org.nz/flora/species/korthalsella-salicornioides/ for some more information on this plant and some beautiful pictures. iNaturalist is a great example of a citizen science platform. If you're not familiar with it, you can use it for identifying plants and animals and your data can be used for tracking species and communicating biodiversity data around the world.

<img src="2026/Day7/output/korthalsella.png" width="100%">

### Day 9: Urban-rural

Generally I bike into work, but I have had one scary near miss with a truck on a 70 km/h road where the road transitions from a rural highway to an urban area. I think the town I live in isn't very cyclist friendly (except for a cycle track that runs alongside the river). For this challenge, I looked at where bike crashes occurred around the city and the surrounding rural area. Tragically there have been two deaths over the past 5 years. Both were on the same 60 km/h peri-urban road.

<img src="2026/Day9/output/palmerston_north_bike_crashes.png" width="100%">

### Day 10: Prompting only

I love dance (particularly jazz) so for this challenge I gave Claude the following prompt: "Generate a world map for me with the origins of different dance styles. Include an icon for each different dance style." I've always associated gumboots with New Zealand so I was quite surprised to see a gumboot dance in South Africa. I found an example of a gumboot dance on YouTube https://lnkd.in/eFP-7FgD. It would be neat to see this dance in person. It looks like a very powerful and beautiful dance.

<img src="2026/Day10/dance-styles.png" width="100%">

### Day 11: Sound

For this challenge I wanted to visualise my Spotify playlist in some way. Initially I played around with mapping some of my favourite artists onto a world map, but it looked very sparse in some parts of the world and the points were dense in other parts. I knew that I wanted to use music notes and after discussing it with Claude we came up with the idea of visualising my playlist as sheet music. Where each note represents an artist and the position of each note is based on the longitude and latitude coordinates of the birthplace for each singer or lead singer for a band. I added in a minimum gap between each note on the x axis so these don't quite represent the longitude values. Rather than using one type of note I've used four types: the semibreve (whole note) for artists with four or more songs on my playlist, a dotted minim (dotted half note) for three songs, a minim (half note) for two songs and a crotchet (quarter note) for one song. The semibreves are black and the other notes are grey, and only the artists with four or more songs are labelled. The notes sit on treble and bass staves, and bar lines separate the regions of the world.

<img src="2026/Day11/output/day11_all_artists_pitch.png" width="100%">

### Day 13: Interactions

For this challenge, I used a project from the D3 loves React course (which I'd recommend to anyone who wants to learn more about creating interactive data visuals). In one live session, Yan Holtz walked through using Claude Code to create a Vite app with React and JavaScript. I used this approach to recreate my entire Bhutan holiday map (built with Leaflet) and added some photos. This is still a work in progress, but I love that I can now see photos from each location. Check out this map here 
https://sburgess2.github.io/bhutan_interactive_map/

### Day 15: Inside out

Inside out (or upside down). I love reading, so for this challenge I recreated a map from one of my favourite book series – Penric and Desdemona by Lois McMaster Bujold. Penric and his demon, Desdemona, live in the World of the Five Gods. The first three books are set in the Cantons and the Weald (two countries from the World of the Five Gods). Apparently, the Cantons is based on Switzerland, and the Weald on an upside-down version of Germany. So, for this map, I generated upside-down versions of Germany and Switzerland, then used Claude to help me plot some of the towns Penric lived in or visited. At the same time to refamiliarise myself with the different towns that Penric visit I reread the first three novellas. 

<img src="2026/Day15/output/day15-upside-down-germany.png" width="100%">

### Day 17: Light & dark

For this challenge I plotted the locations of our New Zealand Dark Sky certified and aspiring places. You can learn more about the NZ Dark Sky Network at https://lnkd.in/dBkcPgvm. Only one Dark Sky Reserve (Wairarapa Dark Sky Reserve) is certified in the North Island (something I didn't know), mainly located in Aorangi Forest Park.

<img src="2026/Day17/output/nz_dark_sky_places.png" width="100%">

### Day 19: Smell

Out of all the maps I generated for this challenge this is the map I like the least, and it took me the longest to make. I thought I'd try learning more about using QGIS. It was a steep learning curve, and there is still so much more to learn about adjusting patterns, colours, and polygons. I'd love to change so many things on this map if I had the time. For this map, I attempted to map out the different areas of my parents' garden (the dark green is bush) as well as some of the plants, including the ones that smell.

<img src="2026/Day19/output/garden_scent_annotated.png" width="100%">

### Day 20: Hexagons

I love hiking so for this challenge I mapped the huts and bivies per 100 km<sup>2</sup> hexagon. Not surprisingly most of New Zealand's backcountry huts are located along its mountain ranges. Some of my favourites are in the Tararua Ranges. The data for this map was sourced from the Department of Conservation's data portal https://doc-deptconservation.opendata.arcgis.com/. We're lucky to have such a rich, freely available resource for conservation data.

<img src="2026/Day20/output/doc_huts_hexmap.png" width="100%">

### Day 21: OpenStreetMap (OSM)

This was my favourite challenge. I learnt a lot about OSM and how you can contribute to it, and I made my first edit. OSM is a remarkable resource that is run by volunteers. Anyone can contribute to OSM. Check out their beginners' guide https://lnkd.in/eWVqZpn8. I particularly enjoyed this challenge because it gave me an excuse to go for a short hike down our local stream with my husband. In the process I got very wet! One of the streams in our local area isn't marked on OSM and it's very difficult to see in the OSM editor (a satellite view) because it's surrounded by trees. Hence we walked down it so that I could record a GPS track using Go Map!!, which I then uploaded to OSM. 

<img src="2026/Day21/output/aokautere_osm_before_after.png" width="100%">

### Day 24: Network

At the beginning of 2026, many school bus routes changed, and some were removed. This has made it difficult for many parents to get their kids to school, particularly those living in rural areas. However, I found it strange that some areas were losing buses while the area where I live had one bus replaced with three. For this challenge, I plotted only the school bus routes in my area. I couldn't find any 2025 data for school bus routes, so the "before" map is based on my knowledge (some routes may be incorrect).

<img src="2026/Day24/output/polson_hill_before_after.png" width="100%">

### Day 26: Water

For this challenge I did a makeover of a map I made earlier this year for the Aotea Great Barrier Island community. It shows how often water samples were above the safe swimming limits. *E. coli* is the bacterial indicator used for freshwater and enterococci is the indicator used for marine water. At some sites where water can be both fresh and marine (e.g. estuaries), the water is tested for both indicators. However, to keep this map simple I've only plotted *E. coli* for these 'transitional' waters.  

For the makeover I focused on only the swimming seasons (October to April). I also coloured the sites by how often they were above the limit. When I looked at the data more closely, surprisingly the high counts were not always associated with rainfall.

<img src="2026/Day26/output/20260814-aotea_maps.png" width="100%">
