PYTHON ?= python3
BUILD ?= /tmp/wcetac-formal-build

.PHONY: all check clean
all check:
	$(PYTHON) build.py --build-dir $(BUILD)

clean:
	$(PYTHON) build.py --build-dir $(BUILD) --clean
