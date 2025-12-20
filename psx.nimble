# Package

version       = "1"
author        = "Nick Smallbone"
description   = "A PlayStation emulator"
license       = "MIT"
srcDir        = "src"
bin           = @["main"]


# Dependencies

requires "https://github.com/dinau/sdl3_nim >= 3.2.16.0"
requires "nim >= 2.0.0", "variant >= 0.3.0", "glm >= 1.0.0", "nimterop >= 0.6.13", "naylib >= 25.51.1"
requires "https://github.com/dinau/imguin >= 1.92.4.0"
