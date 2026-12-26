CFLAGS ?= -ansi -O3

.PHONY: all blynn bootstrap
all: blynn

blynn build/blynn: blynn.c
	@mkdir -p $(@D)
	$(CC) $(CPPFLAGS) $(CFLAGS) $(LDFLAGS) -o $@ $<

bootstrap: build/blynn
	sh bootstrap/build.sh
