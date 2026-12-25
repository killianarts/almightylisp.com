almightylisp: *.asd *.lisp src/* *.ros static/*
	vend get
	ros build almightylisp.ros
dev:
	sbcl --load load-system.lisp
install:
	mv almightylisp ~/.local/bin/almightylisp
	sudo cp almightylisp.service /etc/systemd/system/almightylisp.service
	sudo cp almightylisp.env /etc/systemd/system/almightylisp.env
	sudo cp almightylisp-clearsessions.service almightylisp-clearsessions.timer almightylisp-intel.service almightylisp-intel.timer /etc/systemd/system/
	sudo systemctl daemon-reload
	sudo systemctl enable almightylisp.service
	sudo systemctl enable --now almightylisp-clearsessions.timer almightylisp-intel.timer
update:
	rm ~/.local/bin/almightylisp
	mv almightylisp ~/.local/bin/almightylisp
	sudo cp almightylisp.service /etc/systemd/system/almightylisp.service
	sudo cp almightylisp.env /etc/systemd/system/almightylisp.env
	sudo cp almightylisp-clearsessions.service almightylisp-clearsessions.timer almightylisp-intel.service almightylisp-intel.timer /etc/systemd/system/
	sudo systemctl daemon-reload
	sudo systemctl restart almightylisp.service
	sudo systemctl enable --now almightylisp-clearsessions.timer almightylisp-intel.timer
	$(MAKE) purge
backup:
	cp ~/.local/bin/almightylisp ~/.local/bin/almightylisp.backup
recover:
	rm ~/.local/bin/almightylisp
	cp ~/.local/bin/almightylisp.backup ~/.local/bin/almightylisp
	sudo cp almightylisp.service /etc/systemd/system/almightylisp.service
	sudo cp almightylisp.env /etc/systemd/system/almightylisp.env
	sudo systemctl daemon-reload
	sudo systemctl restart almightylisp.service
	$(MAKE) purge
run:
	sudo systemctl start almightylisp.service

# Cloudflare keeps pages for 30 days (the :page policy in src/settings.lisp),
# so empty its cache once the new build answers. almightylisp.env names the
# provider. The CDN_ENV file holds the secrets, SHISO_CDN_ZONE_ID and
# SHISO_CDN_API_TOKEN, and is not committed.
CDN_ENV ?= $(HOME)/.config/almightylisp/cdn.env
APP_URL ?= http://localhost:5000/
purge:
	@test -r $(CDN_ENV) || { echo "No $(CDN_ENV): Cloudflare's cache was not purged."; exit 1; }
	@for i in $$(seq 1 60); do curl -fs -o /dev/null $(APP_URL) && break; sleep 1; done; \
	curl -fs -o /dev/null $(APP_URL) || { echo "The site isn't answering at $(APP_URL): not purging."; exit 1; }
	@set -a; . ./almightylisp.env; . $(CDN_ENV); set +a; \
	$(HOME)/.local/bin/almightylisp purge-cache --everything
