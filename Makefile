# ============================================================================
# SAVANNA ver5c - gfortran build (modernization, 2026)
#
# Builds the Fortran sources in src/ver5c/ into a SEPARATE build/ directory,
# producing build/sav6.exe. Does NOT touch the original LF95 build
# (src/ver5c/*.obj, bin/sav5c.exe) - those remain the validation reference.
#
# Usage (from the repo root, with MSYS2 ucrt64 on PATH):
#   mingw32-make            # PRODUCTION build -> build/sav6.exe   (add -j8)
#   mingw32-make checked    # VALIDATION build -> build_checked/sav6.exe
#   mingw32-make strict     # DEBUG/reference build -> build_strict/sav6.exe
#   mingw32-make clean      # remove compiled artifacts (NOT the run dirs - see below)
#
# THREE BUILD MODES (MODE=prod is the default; notes/52):
#
#   prod   -O2, no runtime checks. THE SHIPPED BUILD. ~5x faster than strict:
#          500 m/360 mo 397.4 s -> 76.9 s = 5.17x (interleaved, 2 reps, spreads
#          0.41%/0.16%); 100 m/120 mo 5073 -> 1053 s = 4.82x. NB speedups do NOT
#          transfer across horizons - the same builds give 4.50x at 120 mo - so quote
#          the horizon you measured (notes/52 sec 7.2). BIT-IDENTICAL to strict at
#          BOTH resolutions: 76/76 text + 5/5 binary outputs byte-identical, 13/13
#          notes/13 anchors exact, 0 NaN. Optimisation sat OFF here for years only
#          because of the note below - the "first numerical comparison" it waited on
#          completed long ago (notes/13).
#
#   checked -O2 -fcheck=all. THE VALIDATION BUILD -- use this for hard-rule-5 runs.
#          Full runtime bounds-checking at ~3x the strict build's speed (500 m/360 mo
#          130 s vs 397 s; only ~1.7x slower than prod) and byte-identical to prod.
#          A 100 m validation drops from ~85 min to ~25 min without giving up the
#          safety net. NB this mode was IMPOSSIBLE before v6.1.1: it aborted on the
#          D-87 out-of-bounds read at Fireresp.f:832, which is now fixed.
#
#   strict -O0 -fcheck=all. The unoptimised DEBUG build and numerical reference.
#          Reach for it when you need clean backtraces / gdb, or to rule out the
#          optimiser. Otherwise prefer `checked` -- same checking, ~3x faster.
#          Runtime bounds-checking earns its keep either way: it is what surfaced
#          D-87 (via `checked`), which 30 simulated years of `strict` never flagged
#          because the bad index still landed inside the array.
#
# Each mode builds into its OWN directory. That is deliberate: make tracks
# timestamps, not flags, so sharing one directory would silently mix -O0 and -O2
# objects into one binary. Do not "simplify" this by pointing both at build/.
#
# ONE-TIME TRAP when moving to this Makefile: if build/ already holds objects from
# the old -O0 default, `mingw32-make` says "Nothing to be done" and leaves the SLOW
# binary in place -- the sources have not changed, only the flags, and make cannot
# see flags. Run `mingw32-make clean` once first. Same rule any time you change
# FFLAGS by hand.
#
# Shared flags (all load-bearing - do not drop):
#   -ffixed-line-length-132  keep code past column 72 (avoids silent truncation)
#   -fno-automatic           give locals static storage (mimic legacy SAVE behaviour).
#                            REQUIRED for LF95 fidelity: this code relies on implicit
#                            SAVE of locals (notes/04 B1). It is also what makes the
#                            model un-threadable - see notes/52 Option C.
#   -finit-local-zero        zero-initialise locals
#   -std=legacy              accept old constructs (e.g. PAUSE)
#
# NOT used, deliberately:
#   -ffast-math / -funsafe-math-optimizations  break NaN/Inf semantics; this model
#                            has a NaN history (notes/05). Never enable these.
#   -march=native            ties the binary to the build CPU AND would enable FMA
#                            contraction, which breaks the bit-identity above. The
#                            portable build and the numerically-safest build are the
#                            same build; keep it that way.
# ============================================================================

FC      := gfortran
SRCDIR  := src/ver5c

MODE    ?= prod
# Bind the output dir to the mode so the flag sets can never share objects.
BUILD_prod    := build
BUILD_checked := build_checked
BUILD_strict  := build_strict
BUILD   ?= $(BUILD_$(MODE))
EXE     := $(BUILD)/sav6.exe

FFLAGS_COMMON  := -ffixed-line-length-132 -fno-automatic -finit-local-zero \
                  -std=legacy -I$(SRCDIR)
FFLAGS_prod    := $(FFLAGS_COMMON) -O2
FFLAGS_checked := $(FFLAGS_COMMON) -O2 -fcheck=all
FFLAGS_strict  := $(FFLAGS_COMMON) -O0 -fcheck=all -Wall

FFLAGS  ?= $(FFLAGS_$(MODE))
ifeq ($(FFLAGS),)
  $(error Unknown MODE '$(MODE)' - use MODE=prod, MODE=checked or MODE=strict)
endif
ifeq ($(BUILD),)
  $(error Unknown MODE '$(MODE)' - use MODE=prod, MODE=checked or MODE=strict)
endif

# Link flags, all three modes (A-16, owner decision S88-15, notes/158): link the
# gfortran runtime statically, so sav6.exe needs no MSYS2 folder on PATH and can
# never load a different libgfortran from whatever folder is on PATH. -static is
# the smallest set that leaves only Windows system DLLs (KERNEL32.dll and the UCRT
# api-ms-win-crt-* set) in the import table: -static-libgfortran -static-libgcc
# still imports libquadmath-0.dll and libwinpthread-1.dll. Link step only: the
# compile flags above are unchanged, so every object is the same as before.
# make does not see flags: after changing LDFLAGS, delete sav6.exe so it relinks.
LDFLAGS := -static

# All fixed-form sources (.f and .F), mapped to objects in build/
OBJ := $(patsubst $(SRCDIR)/%.f,$(BUILD)/%.o,$(wildcard $(SRCDIR)/*.f)) \
       $(patsubst $(SRCDIR)/%.F,$(BUILD)/%.o,$(wildcard $(SRCDIR)/*.F))

# Include files (COMMON blocks and dimensions). A-5 / M-347 (notes/139): every
# object depends on EVERY include file, so editing one rebuilds all objects.
# Deliberately conservative: a per-file list could miss an include and leave a
# stale object compiled against an old COMMON layout, which no build error
# reveals. A full rebuild takes about a minute; a stale object can cost a run.
# Both case spellings are listed because the sources use both; sort drops any
# name the two patterns both match.
INC := $(sort $(wildcard $(SRCDIR)/*.inc) $(wildcard $(SRCDIR)/*.INC))

.PHONY: all clean strict checked
all: $(EXE)

# Convenience: `mingw32-make checked` == `mingw32-make MODE=checked`, etc.
checked:
	$(MAKE) MODE=checked

strict:
	$(MAKE) MODE=strict

$(EXE): $(OBJ)
	$(FC) $(OBJ) $(LDFLAGS) -o $@
	@echo Built $@ [MODE=$(MODE)]

# Two pattern rules because sources use both .f and .F extensions. $< is still
# the source file: it is the first prerequisite, ahead of the include files.
$(BUILD)/%.o: $(SRCDIR)/%.f $(INC) | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

$(BUILD)/%.o: $(SRCDIR)/%.F $(INC) | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

# Order-only prerequisite: create build/ if absent. Leading '-' ignores
# "already exists". Plain 'mkdir' works under both cmd.exe and a POSIX shell.
$(BUILD):
	-mkdir $(BUILD)

# `clean` removes compiled artifacts only, then the next build recompiles fully.
#
# Deliberately NOT `rm -rf build/`: that directory also hosts run outputs
# (build/_calib, build/_bench) including saved warm-start statesv states that are
# expensive to regenerate and that notes/00's standing cleanup rule says to KEEP.
# Removing the objects + exe is all that is needed to force a full rebuild.
#
# It must also work under cmd.exe, which is the shell mingw32-make uses on Windows
# when no sh.exe is on PATH -- and MSYS2's ucrt64/bin ships gfortran but NOT rm.
# The previous `-rm -rf $(BUILD)` therefore did NOTHING here: rm was not found, and
# the leading `-` swallowed the error so it still reported success. Anyone who ran
# `clean` and rebuilt kept their stale objects. Do not "tidy" this back to plain rm.
ifeq ($(OS),Windows_NT)
  CLEAN_OBJ     := if exist build\*.o del /Q build\*.o
  CLEAN_EXE     := if exist build\sav6.exe del /Q build\sav6.exe
  CLEAN_CHECKED := if exist build_checked rmdir /S /Q build_checked
  CLEAN_STRICT  := if exist build_strict rmdir /S /Q build_strict
else
  CLEAN_OBJ     := rm -f build/*.o
  CLEAN_EXE     := rm -f build/sav6.exe
  CLEAN_CHECKED := rm -rf build_checked
  CLEAN_STRICT  := rm -rf build_strict
endif

clean:
	-$(CLEAN_OBJ)
	-$(CLEAN_EXE)
	-$(CLEAN_CHECKED)
	-$(CLEAN_STRICT)
	@echo Cleaned [build/*.o build/sav6.exe build_checked/ build_strict/]
