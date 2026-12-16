.PHONY: all build clean update test check lint

all: build

build:
	lake build

clean:
	lake clean

update:
	lake update

test: build
	lake build Examples

check:
	lake lean Monda.lean

lint:
	lake exe runLinter Monda 2>/dev/null || true
