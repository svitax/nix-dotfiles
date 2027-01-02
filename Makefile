.PHONY: home home-build home-switch home-rollback os os-build os-switch os-rollback

home: home-build

home-build:
	nh home build --no-rom .

home-switch:
	nh home switch --no-rom .

home-rollback:
	home-manager switch --rollback

os: os-build

os-build:
	nh os build --no-rom .

os-switch:
	nh os switch --no-rom .

os-rollback:
	nh os rollback

update:
	nix flake update
