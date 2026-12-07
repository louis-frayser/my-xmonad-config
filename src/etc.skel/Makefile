REPO ?= /usr/lucho/src/GIT/x11-wm/my-xmonad-config.git
BRANCH ?= main

.PHONY: all init

all: init
	$(MAKE)

init:
	@if [ ! -d .git ]; then \
		git init -b $(BRANCH); \
		git remote add origin $(REPO); \
		git fetch origin; \
		git checkout -f $(BRANCH); \
	fi
