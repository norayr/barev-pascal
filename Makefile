# Makefile for Barev Pascal Library

FPC = fpc
FPCFLAGS = -O2 -gl -Xs -XX
#UNITS = barevtypes.pas barevxml.pas barevnet.pas barev.pas

all: install-units
		$(FPC) $(FPCFLAGS) testbarev.pas
		$(FPC) -fPIC -Cg -Xs barev_c_api.pas
#testbarev: $(UNITS) testbarev.pas
#	$(FPC) $(FPCFLAGS) testbarev.pas

clean:
	rm -f *.o *.ppu testbarev
	rm -f lib/*.o lib/*.ppu

install-units:
#	mkdir -p lib
#	$(FPC) $(FPCFLAGS) -FUlib barevtypes.pas
#	$(FPC) $(FPCFLAGS) -FUlib barevconfig.pas
#	$(FPC) $(FPCFLAGS) -FUlib barevavatar.pas
#	$(FPC) $(FPCFLAGS) -FUlib barevchatstates.pas
#	$(FPC) $(FPCFLAGS) -FUlib barevft.pas
#	$(FPC) $(FPCFLAGS) -FUlib -Fulib barevxml.pas
#	$(FPC) $(FPCFLAGS) -FUlib -Fulib barevnet.pas
#	$(FPC) $(FPCFLAGS) -FUlib -Fulib barev.pas

	$(FPC) $(FPCFLAGS)  -fPIC barevtypes.pas
	$(FPC) $(FPCFLAGS)  -fPIC barevconfig.pas
	$(FPC) $(FPCFLAGS)  -fPIC barevavatar.pas
	$(FPC) $(FPCFLAGS)  -fPIC barevchatstates.pas
	$(FPC) $(FPCFLAGS)  -fPIC barevft.pas
	$(FPC) $(FPCFLAGS)  -fPIC barevxml.pas
	$(FPC) $(FPCFLAGS)  -fPIC barevnet.pas
	$(FPC) $(FPCFLAGS)  -fPIC barev.pas

build_ctest:
		gcc -O2 -Wall test_barev_c_api.c -L. -lbarev_c_api -Wl,-rpath,'$ORIGIN' -o test_barev

TESTDIR ?= build/tests
ZXINGPATH = third_party/zxing/src
TESTFLAGS = -B -gl -Cr -Co -Fu. -Fu$(ZXINGPATH) -FU$(TESTDIR) -FE$(TESTDIR)
PYTHON ?= python3

check:
	mkdir -p $(TESTDIR)
	$(FPC) $(TESTFLAGS) tests/contacttest.pas
	$(FPC) $(TESTFLAGS) tests/qrtest.pas
	$(FPC) $(TESTFLAGS) tests/crypttest.pas
	$(FPC) $(TESTFLAGS) tests/tlstest.pas
	$(FPC) $(TESTFLAGS) tests/streamtest.pas
	$(FPC) $(TESTFLAGS) tests/storetest.pas
	$(FPC) $(TESTFLAGS) tests/replytest.pas
	$(FPC) $(TESTFLAGS) tests/backuptest.pas
	$(TESTDIR)/contacttest
	$(TESTDIR)/qrtest
	$(TESTDIR)/crypttest
	$(TESTDIR)/tlstest selftest
	$(TESTDIR)/streamtest
	$(TESTDIR)/storetest
	$(TESTDIR)/replytest
	$(TESTDIR)/backuptest

check-interop: check
	$(PYTHON) "$(PURPLE)/tests/check-tls.py" $(TESTDIR)/tlstest "$(PURPLE)/tests/tls-test" \
		$(if $(VOC_BUILD),--native "$(VOC_BUILD)/TestTLS")
	$(PYTHON) tests/check-plugins.py $(TESTDIR)/streamtest --purple "$(PURPLE)" \
		$(if $(VOC_BUILD),--voc "$(VOC_BUILD)")

check-session:
	mkdir -p $(TESTDIR)
	$(FPC) $(TESTFLAGS) tests/sessiontest.pas
	$(TESTDIR)/sessiontest "$(HOST)"

.PHONY: all clean install-units check check-interop check-session
