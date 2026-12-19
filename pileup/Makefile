# Build the sequed-pileup helper.  Needs htslib (headers and library):
#   Debian/Ubuntu: apt install libhts-dev     macOS: brew install htslib
#   conda: conda install -c bioconda htslib
# If htslib is installed somewhere pkg-config cannot see, use
#   make HTSLIB_DIR=/path/to/htslib/prefix

CC      ?= cc
CFLAGS  ?= -O2 -Wall -Wextra

ifdef HTSLIB_DIR
HTS_CFLAGS = -I$(HTSLIB_DIR)/include
HTS_LIBS   = -L$(HTSLIB_DIR)/lib -Wl,-rpath,$(HTSLIB_DIR)/lib -lhts
else
HTS_CFLAGS = $(shell pkg-config --cflags htslib 2>/dev/null)
HTS_LIBS   = $(shell pkg-config --libs htslib 2>/dev/null || echo -lhts)
endif

sequed-pileup: sequed-pileup.c
	$(CC) $(CFLAGS) $(HTS_CFLAGS) -o $@ $< $(HTS_LIBS)

clean:
	rm -f sequed-pileup

.PHONY: clean
