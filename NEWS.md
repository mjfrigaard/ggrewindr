# ggrewindr (development version)

* `theme_soda()` replaces `theme_oksoda()`, `theme_surge()`, and `theme_orbitz()`, which are removed. Pick a soda with `variant` (`"oksoda"`, `"surge"`, `"bawls"`, or `"orbitz"`). Use `theme_soda("surge")` where you used `theme_surge()`.
* New Bawls Guarana variant: `theme_soda("bawls")`, sampled from a cobalt Bawls bottle, with a Libre Caslon Display title.
* Every soda variant has a dark and a light `mode`. OK Soda gains a dark mode, and Bawls has both.
* `theme_consoles()` replaces `theme_consolewars()`, `theme_n64()`, and `theme_rzone()`, which are removed. Pick a console with `variant` (`"consolewars"`, `"n64"`, or `"rzone"`). Every variant has a dark and a light `mode`; the Nintendo 64 gains a dark mode.

# ggrewindr 0.2.0

* Every theme now uses open source fonts that ship with the package, so the themes look the same on macOS, Windows, and Linux. The macOS system fonts are replaced with Google Fonts under the SIL Open Font License or the Apache License (for example, Arial becomes Arimo, Herculanum becomes Macondo, and DIN Condensed becomes Barlow Condensed). Each font's license sits next to it in `assets/`.

# ggrewindr 0.1.0

* First release. The 47 late 90s themes and the bundled Press Start 2P font move here from `fmggp2` 0.71.0, which replaced them with Gen Z themes in 1.0.0.
