

# ggrewindr

<!-- badges: start -->

<!-- badges: end -->

`ggrewindr` is a collection of late 90s `ggplot2` themes in 16 families:
sodas, cars, shoes, sports, consoles, handhelds, movies, TV shows, cartoons, the internet,
tech, media, PC games, toys, snacks, and DNA and biotech. Pick a reference with `variant`
and switch between dark and light with `mode`. Most themes sample their
palette from a freely licensed image of their reference, and every palette
is checked for text contrast and color blind separation. Nine themes
sample non-free, restricted, or unclearly licensed images, which are linked or credited rather than bundled:
`theme_consoles("genesis")` (the *Sonic the Hedgehog* box art),
`theme_media("wired")` (a WIRED cover), `theme_cars("travtek")` (TravTek video stills), `theme_cars("crt")` (a GM CRT touchscreen photo), `theme_shoes("jordan")` (a photo that doesn't allow changes), `theme_shoes("lagear")` (a print ad and photos of a pair), `theme_shoes("britishknights")` and `theme_shoes("reebokpump")` (print ads), and `theme_shoes("airmax")` (a store's product photo). `theme_media("goosebumps")`
cites no image. The themes
started in [`fmggp2`](https://mjfrigaard.github.io/fmggp2/), the support
package for [ggplot2: field
manual](https://mjfrigaard.github.io/fm-ggp2/).

## Installation

Install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("mjfrigaard/ggrewindr")
```

## Themes

Each theme pairs with simulated data that fits its reference.

| Theme | Reference | Example data |
|----|----|----|
| `theme_soda("surge")` | Surge | Hexagon bins (cans vs. gaming hours) |
| `theme_internet("geocities")` | GeoCities | 2D histograms (page load times) |
| `theme_toys("bopit")` | Bop It | Density contours (reaction times) |
| `theme_tech("cuseeme")` | CU-SeeMe | Parallel sets (video calls by connection and outcome) |
| `theme_shows("powerrangers")` | Power Rangers | Grouped bubble charts (putties defeated) |
| `theme_shows("seinfeld")` | Seinfeld | Bubble charts (Seinfeld episodes) |
| `theme_consoles("consolewars")` | Console wars | Grouped scatter plots (Sega vs. Nintendo) |
| `theme_pc_games("doom")` | Doom | Scatter plots (frame rate by CPU speed) |
| `theme_snacks("gushers")` | Fruit Gushers | Instance charts (lunch table trades by year) |
| `theme_media("y2k")` | Y2K | Alluvial charts (Y2K prep surveys) |
| `theme_shows("savedbythebell")` | Saved by the Bell | Slope graphs (Bayside quiz averages) |
| `theme_tech("visor")` | Handspring Visor | Bump charts (PDA sales rank by year) |
| `theme_toons("snick")` | SNICK | Grouped line graphs (nightly Nickelodeon ratings) |
| `theme_movies("batman")` | Batman (1989) | Line graphs (weekly box office) |
| `theme_consoles("rzone")` | Tiger R-Zone | Raincloud plots (seconds to clear the first level) |
| `theme_internet("aim")` | AOL Instant Messenger | Grouped violin plots (buddy list sizes) |
| `theme_pc_games("oregontrail")` | The Oregon Trail | Grouped box plots (days to reach Oregon) |
| `theme_snacks("squeezit")` | Squeezit | Ridgeline plots (seconds to finish a bottle) |
| `theme_tech("pager")` | Two-way pagers | Overlapping and stacked densities (message lengths by pager) |
| `theme_handhelds("tetris")` | Tetris | Beeswarm plots (lines cleared by player) |
| `theme_media("goosebumps")` | Goosebumps books | Overlapping dot plots (books read by grade) |
| `theme_toys("supersoaker")` | Super Soaker | Overlapping frequency polygons (range by model) |
| `theme_toys("tamagotchi")` | Tamagotchi | Overlapping histograms (virtual pet lifespans) |
| `theme_toys("koosh")` | Koosh ball | Pie charts (Koosh ball styles) |
| `theme_movies("titanic")` | Titanic (1997) | Mosaic plots (moviegoers and viewings) |
| `theme_internet("netscape")` | Netscape Navigator | Stacked filled densities (modem speeds) |
| `theme_soda("orbitz")` | Orbitz | Diverging bar graphs (Orbitz vs. Surge survey) |
| `theme_tech("walkman")` | Sony Walkman Sports | Cleveland dot plots (battery life by model) |
| `theme_toys("pogs")` | Pogs milk caps | Waffle charts (a collection of 100 Pogs) |
| `theme_shows("freshprince")` | The Fresh Prince of Bel-Air | Heatmaps (running gags per season) |
| `theme_snacks("happymeal")` | McDonald’s Happy Meal box | Summary bar graphs (Happy Meals sold per promotion) |
| `theme_movies("jurassic")` | Jurassic Park (1993) | Grouped bar graphs (dinosaur weights per paddock) |
| `theme_consoles("n64")` | Nintendo 64 | Box plots (Mario Kart 64 lap times) |
| `theme_tech("microdrive")` | IBM Microdrive | Violin plots (photo file sizes) |
| `theme_media("wired")` | WIRED magazine | Density plots (story reading times) |
| `theme_media("blockbuster")` | Blockbuster Video | Dot plots (weekly rentals) |
| `theme_handhelds("gameboy")` | Original Game Boy screen | Bar graphs (Pokémon starters) |
| `theme_handhelds("gamegear")` | Sega Game Gear | Box plots (hours of play per set of batteries) |
| `theme_soda("oksoda")` | OK Soda | Histograms (cans sold per store) |
| `theme_soda("bawls")` | Bawls Guarana | Dodged bar graphs (bottles at a LAN party) |
| `theme_consoles("genesis")` | Sega Genesis (Sonic the Hedgehog box art) | Step plots (rings at the end of each zone) |
| `theme_consoles("nes")` | Nintendo Entertainment System | Stacked bar graphs (cartridges sold by genre) |
| `theme_tech("talkboy")` | Talkboy | Frequency polygons (recorded message lengths) |
| `theme_dna("autorad")` | RFLP autoradiograph on a light box (NCI photo) | Bar graphs (D2S44 allele counts by bin) |
| `theme_dna("str")` | STR electropherogram (NIST) | Faceted spike plots (STR peak heights by locus) |
| `theme_dna("flavrsavr")` | Flavr Savr tomato (1994; USDA photo of transgenic crops) | Scatter plots (firmness by days since picking) |
| `theme_cars("travtek")` | TravTek in-car navigation (1992) | Dodged bar graphs (trip planning time by display) |
| `theme_cars("digitaldash")` | Digital dashboard (Mercury Grand Marquis) | Line graphs (fuel economy by road) |
| `theme_cars("teal")` | Teal paint (Chevrolet Cavalier, Bright Aqua) | Line graphs (teal share of new cars by vehicle type) |
| `theme_cars("crt")` | GM CRT touchscreen (late 80s) | Bar graphs (screen touches by page) |
| `theme_cars("countach")` | Lamborghini Countach 25th Anniversary (1988) | Bar graphs (cars built by version) |
| `theme_cars("f1lm")` | McLaren F1 LM (1995) | Bar graphs (cars built by version) |
| `theme_cars("viper")` | Dodge Viper GTS (1996 to 2002) | Dot plots (power and torque by model) |
| `theme_shoes("jordan")` | Air Jordan XI (1995) | Jittered points (vertical leap by shoe) |
| `theme_shoes("lagear")` | L.A. Gear Regulator (1991 and 1992) | Line graphs (air left after inflating) |
| `theme_shoes("britishknights")` | British Knights print ads | Faceted bar graphs (pairs sold by season) |
| `theme_shoes("reebokpump")` | Reebok Pump print ads | Scatter plots (pressure by pumps) |
| `theme_shoes("airmax")` | Nike Air Max 95 (Grape) | Overlapping densities (mile times) |
| `theme_shoes("docmartens")` | Dr. Martens boots | Violin plots (days to break in) |
| `theme_shoes("timberland")` | Timberland 6 inch boots | Histograms (pairs by size) |
| `theme_sports("dreamteam")` | 1992 Olympic Dream Team | Scatter plots (points by shots attempted) |

The two graphs below use `theme_soda("oksoda")` and
`theme_tech("talkboy")` with simulated data.

``` r
library(ggrewindr)
library(ggplot2)
showtext::showtext_auto()
showtext::showtext_opts(dpi = 150) # match the figure dpi set above
set.seed(1014)
ok_soda_sales <- data.frame(cans = round(rnorm(300, mean = 45, sd = 12)))
ggplot(ok_soda_sales, aes(x = cans)) +
  geom_histogram(bins = 30) +
  labs(title = "OK Soda", caption = "Simulated data",
       x = "Cans sold per store") +
  theme_soda("oksoda", base_size = 13)
```

![](man/figures/README-readme-oksoda-1.png)

``` r
set.seed(1999)
talkboy_clips <- data.frame(seconds = round(rgamma(300, shape = 4, rate = 0.5), 1))
ggplot(talkboy_clips, aes(x = seconds)) +
  geom_freqpoly(bins = 30) +
  labs(title = "Talkboy", caption = "Simulated data",
       x = "Message length (seconds)") +
  theme_tech("talkboy", base_size = 13)
```

![](man/figures/README-readme-talkboy-1.png)

## Reference images

Each theme’s palette is sampled from a photo or screenshot of its 90s
reference. The [theme
vignettes](https://mjfrigaard.github.io/ggrewindr/articles/themes.html),
one per family, show each image with its author and license, and only images licensed
for reuse (public domain, CC0, CC BY, or CC BY-SA) are included. A few
themes, like `theme_media("goosebumps")`, don’t have a freely licensed
image yet, so the vignettes show their graphs without one.
