# ggrewindr (development version)

* `theme_cars("countach")`: the Lamborghini Countach 25th Anniversary (1988 to 1990) in Rosso Siviglia, with a Michroma title. It has a dark and a light `mode` and defaults to dark. The Michroma font (SIL Open Font License) now ships with the package.
* `theme_cars("f1lm")`: the McLaren F1 LM (1995), with a slanted Chakra Petch title. The light `mode` (the default) is the papaya orange exterior, and the dark `mode` is the carbon and suede interior. The Chakra Petch font (SIL Open Font License) now ships with the package.
* `theme_cars("viper")`: the second generation Dodge Viper GTS (1996 to 2002), with a Sedgwick Ave Display title. The dark `mode` (the default) is blue with white stripes, and the light `mode` is silver with blue stripes. The Sedgwick Ave Display font (SIL Open Font License) now ships with the package.

# ggrewindr 0.4.0

* New `theme_sports()` family for 90s sports, with a dark and a light `mode`:
    * `theme_sports("dreamteam")`: the 1992 United States Olympic basketball team, from a U.S. Air Force photo (public domain), with a Russo One title. Defaults to dark.
* `theme_dna("flavrsavr")`: the Flavr Savr tomato (1994), from a USDA photo of transgenic crops (public domain), with a Varela Round title. It has a dark and a light `mode` and defaults to light. `theme_dna()` now covers DNA and biotech.
* `theme_tech("visor", mode = "dark")` gains a fourth discrete color, orange, like the orange Visor Deluxe.
* Each theme family has its own vignette, such as `vignette("theme_shoes")`, with every variant in its dark and light modes. `vignette("themes")` links to them and covers fonts, call stacks, and `theme_set()`.
* New `theme_shoes()` family for popular 90s shoe companies and styles, with a dark and a light `mode`:
    * `theme_shoes("jordan")`: the black and red Air Jordan XI (1995), with an Anton title. Defaults to dark.
    * `theme_shoes("lagear")`: the L.A. Gear Regulator (1991 and 1992), from a print ad and photos, with a Kaushan Script title. Defaults to dark.
    * `theme_shoes("britishknights")`: the shoes in British Knights print ads, with an Archivo Black title. Defaults to light.
    * `theme_shoes("reebokpump")`: the Reebok Pump, from three print ads, with an Archivo Narrow title. Defaults to dark.
    * `theme_shoes("airmax")`: the Nike Air Max 95 in Grape, with a Barlow Condensed title. Defaults to light.
    * `theme_shoes("docmartens")`: Dr. Martens boots, with cherry red (oxblood in light mode) and forest green marks and a Yellowtail title. Defaults to dark.
    * `theme_shoes("timberland")`: Timberland 6 inch boots, with an Arvo title. Defaults to light.
* New `theme_cars()` family for weird 90s car trends, with a dark and a light `mode`:
    * `theme_cars("travtek")`: the 1992 TravTek in-car navigation screen, with a Cousine title. Defaults to dark.
    * `theme_cars("digitaldash")`: a vacuum fluorescent digital dashboard (Mercury Grand Marquis), with an Archivo Narrow title. Defaults to dark.
    * `theme_cars("teal")`: teal paint, from a Chevrolet Cavalier in Bright Aqua Metallic, with a Barlow title. Defaults to light.
    * `theme_cars("crt")`: a late 80s GM CRT touchscreen showing its navigation compass, with a Barlow Condensed title. Defaults to dark.
* `theme_handhelds()` replaces `theme_hh_console()`, and `theme_pc_games()` replaces `theme_games()`; the old functions are removed. Tetris moves to the handhelds: use `theme_handhelds("tetris")` where you used `theme_games("tetris")`, `theme_handhelds("gameboy")` or `"gamegear"` where you used `theme_hh_console()`, and `theme_pc_games("oregontrail")` or `"doom"` where you used `theme_games()`.
* New `theme_dna()` family for 90s forensic DNA typing, as described in the National Research Council report *The Evaluation of Forensic DNA Evidence* (1996). Both variants have a dark and a light `mode`, default to light, and use a bold Arimo title.
    * `theme_dna("autorad")`: an RFLP autoradiograph on a light box (National Cancer Institute photo, public domain), with a cyan glow, blue film, and navy chrome.
    * `theme_dna("str")`: an STR electropherogram (NIST, public domain), with blue, green, black, and red dye channel marks.
* New Sega Genesis variant: `theme_consoles("genesis")`, with colors from the *Sonic the Hedgehog* (1991) box art and an Anton title. It has a dark and a light `mode` and defaults to dark.
* New Nintendo Entertainment System variant: `theme_consoles("nes")`, sampled from the NES console and controller, with a Press Start 2P title. It has a dark and a light `mode` and defaults to light.
* `theme_consoles("n64")` uses its blue, green, yellow, and red buttons for the frame, panel border, strips, and title (they were charcoal), so it no longer looks like the NES.

# ggrewindr 0.3.0

* `theme_soda()` replaces `theme_oksoda()`, `theme_surge()`, and `theme_orbitz()`, which are removed. Pick a soda with `variant` (`"oksoda"`, `"surge"`, `"bawls"`, or `"orbitz"`). Use `theme_soda("surge")` where you used `theme_surge()`.
* New Bawls Guarana variant: `theme_soda("bawls")`, sampled from a cobalt Bawls bottle, with a Libre Caslon Display title.
* Every soda variant has a dark and a light `mode`. OK Soda gains a dark mode, and Bawls has both.
* `theme_consoles()` replaces `theme_consolewars()`, `theme_n64()`, and `theme_rzone()`, which are removed. Pick a console with `variant` (`"consolewars"`, `"n64"`, or `"rzone"`). Every variant has a dark and a light `mode`; the Nintendo 64 gains a dark mode.
* `theme_hh_console()` replaces `theme_gameboy()`, which is removed, and adds a Sega Game Gear variant. Use `theme_hh_console("gameboy")` where you used `theme_gameboy()`; the Game Boy gains a dark mode.
* Nine more families replace the remaining single themes, each with a `variant` and a dark and light `mode` (`mode = NULL` keeps each reference's own look). Use `theme_<family>("<old name>")` where you used `theme_<old name>()`:
  * `theme_movies()`: batman, jurassic, titanic. Batman keeps only the 1989 palette; the `"classic"` and `"darknight"` palettes are gone.
  * `theme_shows()`: freshprince, savedbythebell, seinfeld, powerrangers.
  * `theme_toons()`: snick.
  * `theme_internet()`: aim, geocities, netscape.
  * `theme_tech()`: audrey, cuseeme, cuecat, visor, microdrive, palmpilot, walkman, talkboy, pager.
  * `theme_media()`: wired, y2k, blockbuster, goosebumps.
  * `theme_games()`: oregontrail, tetris, doom.
  * `theme_toys()`: bopit, koosh, pogs, supersoaker, tamagotchi.
  * `theme_snacks()`: squeezit, gushers, happymeal.
* Removed `theme_j2me()`, `theme_javaapplet()`, `theme_netware()`, `theme_vrml()`, and `theme_hypercolor()`.

# ggrewindr 0.2.0

* Every theme now uses open source fonts that ship with the package, so the themes look the same on macOS, Windows, and Linux. The macOS system fonts are replaced with Google Fonts under the SIL Open Font License or the Apache License (for example, Arial becomes Arimo, Herculanum becomes Macondo, and DIN Condensed becomes Barlow Condensed). Each font's license sits next to it in `assets/`.

# ggrewindr 0.1.0

* First release. The 47 late 90s themes and the bundled Press Start 2P font move here from `fmggp2` 0.71.0, which replaced them with Gen Z themes in 1.0.0.
