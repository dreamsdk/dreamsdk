# KallistiOS Ports Offline Downloader (recipe.mk format).
#
# Download the archives of all the ports, to "<port>/distfiles". The "clean",
# "rebuild" and "uninstall" targets only remove "<port>/build-<arch>", so the
# archives stay available. They are then used by the kos-ports Makefile, thanks
# to "offline.diff". The KallistiOS environment isn't needed. Usage:
#   make -C <kos-ports> -f <path>/fetch-all.mk

include config.mk

PACKAGES := $(patsubst %/recipe.mk,%,$(wildcard */recipe.mk))

$(if $(PACKAGES),,$(error No recipe.mk found: unsupported kos-ports format?))

include $(addsuffix /recipe.mk,$(PACKAGES))

# Some ports have no archive (e.g., the ones only made of a "files" directory)
FETCHABLE_PACKAGES := $(foreach p,$(PACKAGES),$(if $($(p)_DOWNLOAD_URL),$(p)))

.PHONY: fetch-all
.DEFAULT_GOAL := fetch-all

define FETCH_RULE
.PHONY: fetch-$(1)
fetch-$(1):
	@echo "Fetching in $(1)..."
	@mkdir -p $(1)/distfiles
	@cd $(1)/distfiles && \
	curl --fail --silent --show-error --location --retry 3 --remote-name "$(strip $($(1)_DOWNLOAD_URL))"
	@if [ -n "$(strip $($(1)_DOWNLOAD_SHA256))" ] ; then \
		echo "$(strip $($(1)_DOWNLOAD_SHA256)) *$(1)/distfiles/$(notdir $(strip $($(1)_DOWNLOAD_URL)))" | sha256sum --check - ; \
	fi

fetch-all: fetch-$(1)
endef

$(foreach p,$(FETCHABLE_PACKAGES),$(eval $(call FETCH_RULE,$(p))))
