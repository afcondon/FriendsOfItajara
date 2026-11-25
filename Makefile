# Quadrat and Pinakes, and the server both are served by. `make bundle` builds
# them and brings the shared stylesheet alongside.
#
# The Friend (src/Friend, the looper page this repository began with) was
# retired 2026-11-13 and is no longer bundled: `spago build` still compiles it,
# and `spago bundle -p friends-of-itajara` would build its page again.
.PHONY: build bundle serve
build:
	spago build
bundle: build
	spago bundle -p quadrat
	spago bundle -p pinakes
	cp ../itajara/surface/looper.css static/looper.css
serve: bundle
	node server.mjs
