.PHONY: os os-build os-switch darwin darwin-build darwin-switch

os: os-build

os-build:
	nh os build --no-nom .

os-switch:
	nh os switch --no-nom .

darwin: darwin-build

darwin-build:
	nh darwin build --no-nom .#hermes

darwin-switch:
	nh darwin switch --no-nom .#hermes

update:
	nix flake update
