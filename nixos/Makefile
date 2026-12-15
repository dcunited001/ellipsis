##
# dcunited001/ellipsis nixos
#
# @file
# @version 0.1

MKDIR      ?= $(patsubst %/,%,$(dir $(abspath $(lastword $(MAKEFILE_LIST)))))/..

NSRC := $(MKDIR)/nixos

# make NIXHOST=helius build
NIXHOST=$(shell hostname)
NIXHOST_CONFIG=$(NSRC)/hosts/$(NIXHOST)/configuration.nix

#-----------------------
# flake

# flake_nixpkgs_revcount

# NOTE: unless `flake_nixpkgs_{newest,current}` are in task, they always run
.PHONY: flakeup-nixpkgs
flakeup-nixpkgs:
	flake_nixpkgs_newest=$(shell fh list releases DeterminateSystems/nixpkgs-weekly --json -l3 \
	| jq -r 'map(.simplified_version | split("+")[0]) | first')
	flake_nixpkgs_current=$(shell nix flake metadata --json \
	| jq -r '.locks.nodes | "0.1.\(.nixpkgs.locked.revCount)"')
	@echo $(flake_nixpkgs_newest)
	@echo $(flake_nixpkgs_current)

.PHONY: flakeup
flakeup:
	nix flake update

#-----------------------
# arch
# 
# cd $(pwd)
# nix flake prefetch-inputs
# nix registry add nh github:nix-community/nh
# nix profile add nh#nh

#-----------------------
# nixos-rebuild
.PHONY: build switch repl
build:
	nixos-rebuild build --flake ".#$(NIXHOST)" --show-trace

switch:
	sudo nixos-rebuild switch --flake ".#$(NIXHOST)" --show-trace

repl:
	nix repl ".#nixosConfigurations.$(NIXHOST)"

#-----------------------
# nh os build
.PHONY: nhbuild nhswitch
nhbuild:
	nh os build ".#nixosConfigurations.$(NIXHOST)" -- --show-trace

nhswitch:
	nh os switch ".#nixosConfigurations.$(NIXHOST)" -- --show-trace

#-----------------------
# nixos without flakes
.PHONY: buildhost switchhost liverepl
buildhost:
	nixos-rebuild build -I nixos-config=$(NIXHOST_CONFIG)

switchhost:
	sudo nixos-rebuild switch -I nixos-config=$(NIXHOST_CONFIG)

liverepl:
	nix repl --file '<nixpkgs/nixos>' -I nixos-config=$(NIXHOST_CONFIG)

#-----------------------
# build iso
NIXOS_BUILDER=me@myhost
NIXOS_ISO=anywhere
NIXOS_ISO_SYSTEM=x86_64-linux

.PHONY: buildiso
buildiso:
	nix build .#nixosConfigurations.$(NIXOS_ISO).config.system.build.isoImage

NIXOS_SD=anywhere-rasp4b
NIXOS_SD_SYSTEM=aarch64-linux
.PHONY: buildsd buildsd-remote
buildsd:
	nix build .#nixosConfigurations.$(NIXOS_SD).config.system.build.sdImage
buildsd-remote:
	nix build --builders "ssh://$(NIXOS_BUILDER) $(NIXOS_SD_SYSTEM)" \
	.#nixosConfigurations.$(NIXOS_SD).config.system.build.sdImage

#-----------------------
# fetch iso
ISO_VARIANT=minimal            # or graphical
ISO_PLATFORM=x86_64-linux      # or aarch64-linux
ISO_VERSION=nixos-25.05        # or nixos-unstable

.PHONY: download-nixos
download-nixos:
	isoName=latest-nixos-$(ISO_VARIANT)-$(ISO_PLATFORM)
	isoUrl="https://channels.nixos.org/$(ISO_VERSION)/$(isoName).iso"
	mkdir -p iso
	wget -O iso/$isoName.iso.sha256 $isoUrl.sha256
	wget -O iso/$isoName.iso $isoUrl $isoUrl

#-----------------------
APKG=/run/current-system
BPKG=nixpkgs#libsoup
.PHONY=whydep
whydep:
	nix why-depends "$(APKG)" "$(BPKG)"

#-----------------------
# omarchy nix profile
.PHONY: omaprofile
omaprofile:
	nix profile upgrade --all
	nix profile add '.#hyprdc'
	nix profile add 'nixpkgs#nh'
	nix profile add 'nixpkgs#nixd'
	nix profile add 'nixpkgs#devenv'

#-----------------------
# compare systems
#
# currentSys=$(readlink /run/current-system)
# currentSysDrv=$(nix path-info --derivation /run/current-system)
# nixos-rebuild build -I nixos-config=$(NIXHOST_CONFIG)
# newSys=$(readlink -f ./result)
# newSysDrv=$(nix path-info --derivation $newSys)
#
# newDrv=${newSysDrv/\/nix\/store\//}
# curDrv=${currentSysDrv/\/nix\/store\//}
#
# nix-diff --word-oriented $currentSysDrv $newSysDrv > .diff/$curDrv__to__$newDrv.diff
# nix-diff --word-oriented $currentSysDrv $newSysDrv --json > .diff/$curDrv__to__$newDrv.diff.json

# run `nixpr=config.hardware make nixpr``
# nixpr:
# 	nix repl --file '<nixpkgs/nixos>' -I nixos-config=$(NIXHOST_CONFIG) --expr :p ${nixpr}

# TERM=dumb nix repl --file '<nixpkgs/nixos>' -I "nixos-config=./hosts/kratos/configuration.nix" <<EOF
#   :p config.system.stateVersion
# EOF

# nixos-rebuild build -I \
#   nixos-config=$HOME/.dotfiles/nixos/hosts/kratos/configuration.nix
#
# nh -v os repl -E 'import <nixpkgs/nixos/lib/eval-config.nix> { modules = [ ./hosts/kratos/configuration.nix ]; } '
# nh -v os repl -f '<nixpkgs/nixos' -E 'with import <nixpkgs/nixos/lib/eval-config.nix>; { modules = [ ./hosts/kratos/configuration.nix ]; } '

# update guix channels from here?
# .PHONY:
# update-user-guix-on-nix:
# 	source "bash -c 'source .config/guix/current/etc/profile; '""

#
