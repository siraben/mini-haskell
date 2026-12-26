CFLAGS ?= -ansi -O3

.PHONY: all blynn bootstrap replay
all: blynn

blynn build/blynn: blynn.c
	@mkdir -p $(@D)
	$(CC) $(CPPFLAGS) $(CFLAGS) $(LDFLAGS) -o $@ $<

bootstrap: build/blynn
	sh bootstrap/build.sh

replay: bootstrap
	sh bootstrap/replay.sh
