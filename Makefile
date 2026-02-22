PORT ?= 8080

.PHONY: setup data build serve clean

setup:
	opam install -y bonsai yojson ppx_blob

data:
	python3 scripts/normalize_and_prepare_data.py

build: data
	dune build frontend/main.bc.js

serve: build
	python3 -m http.server $(PORT)

clean:
	rm -rf _build
