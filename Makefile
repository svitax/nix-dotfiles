-include .private.mk
PRIVATE_FLAKE ?= $(error Set PRIVATE_FLAKE in .private.mk)

.PHONY: os os-build os-switch darwin darwin-build darwin-switch update

os: os-build

os-build:
	nh os build --no-nom .

os-switch:
	nh os switch --no-nom .

# Darwin hosts are built from a private flake. Set PRIVATE_FLAKE to its
# checkout in .private.mk, which git ignores.
darwin: darwin-build

darwin-build:
	$(MAKE) -C $(PRIVATE_FLAKE) darwin-build

darwin-switch:
	$(MAKE) -C $(PRIVATE_FLAKE) darwin-switch

update:
	nix flake update
