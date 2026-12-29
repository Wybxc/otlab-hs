GHC ?= ghc
HSC2HS ?= hsc2hs
PKG_CONFIG ?= pkg-config
BUILD ?= .build
COMMON = -v0 -O1 -Wall -XGHC2021 -isrc -iexamples
CORE = $(wildcard src/*.hs src/OTLab/*.hs src/OTLab/Font/*.hs) examples/Programs.hs
HB = $(BUILD)/hb/HarfBuzz.hs
HB_FLAGS = -i$(BUILD)/hb $(shell $(PKG_CONFIG) --libs harfbuzz)
APP = $(BUILD)/otlab-hs
MEASURE = $(BUILD)/otlab-measure

.PHONY: all test reject native demo maps stress calibrate race

all: $(APP)

$(APP): $(CORE) app/Main.hs app/Gallery.hs Makefile
	mkdir -p $(BUILD)/cli
	$(GHC) $(COMMON) -iapp -outputdir $(BUILD)/cli -o $@ app/Main.hs

demo: $(APP) app/Preview.html
	$(APP) demo

$(BUILD)/spec: $(CORE) test/Spec.hs test/ProgramsExtra.hs Makefile
	mkdir -p $(BUILD)/tests
	$(GHC) $(COMMON) -itest -outputdir $(BUILD)/tests -o $@ test/Spec.hs

test: $(BUILD)/spec
	$(BUILD)/spec

reject:
	sh test/reject.sh "$(GHC)" "$(BUILD)/reject"

maps:
	runghc -isrc examples/Maps.hs

stress: $(CORE) test/Stress.hs
	mkdir -p $(BUILD)/stress-obj
	$(GHC) $(COMMON) -outputdir $(BUILD)/stress-obj -o $(BUILD)/stress test/Stress.hs
	$(BUILD)/stress

$(HB): native/HarfBuzz.hsc Makefile
	mkdir -p $(BUILD)/hb
	$(PKG_CONFIG) --exists harfbuzz
	$(HSC2HS) $(shell $(PKG_CONFIG) --cflags harfbuzz) $< -o $@

$(BUILD)/native-spec: $(CORE) test/Spec.hs test/ProgramsExtra.hs $(HB) native/Timing.hs Makefile
	mkdir -p $(BUILD)/native-tests
	$(GHC) $(COMMON) -itest -inative -DWITH_HARFBUZZ $(HB_FLAGS) -outputdir $(BUILD)/native-tests -o $@ test/Spec.hs

native: $(BUILD)/native-spec
	$(BUILD)/native-spec

$(MEASURE): $(CORE) $(wildcard native/*.hs) $(HB) Makefile
	mkdir -p $(BUILD)/timing
	$(GHC) $(COMMON) -inative $(HB_FLAGS) -outputdir $(BUILD)/timing -o $@ native/Measure.hs

calibrate: $(MEASURE)
	mkdir -p build
	$(MEASURE) fit build/local

race: $(MEASURE)
	mkdir -p build
	$(MEASURE) race cascade build/cascade $(wildcard build/local.profile)
