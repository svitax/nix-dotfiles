.PHONY: home home-build home-switch os os-build os-switch

home: home-build

home-build:
	nh home build --no-rom .

home-switch:
	nh home switch --no-rom .

os: os-build

os-build:
	nh os build --no-rom .

os-switch:
	nh os switch --no-rom .

update:
	nix flake update
