CFLAGS ?= -ansi -O3

.PHONY: all blynn bootstrap check replay compare
all: blynn

blynn build/blynn: blynn.c
	@mkdir -p $(@D)
	$(CC) $(CPPFLAGS) $(CFLAGS) $(LDFLAGS) -o $@ $<

bootstrap: build/blynn
	sh bootstrap/build.sh

replay: bootstrap
	sh bootstrap/replay.sh

check: bootstrap
	sh bootstrap/check.sh

compare: bootstrap
	python3 -u bootstrap/compare.py "$(ORIANSJ)" "$(BLYNN)"
