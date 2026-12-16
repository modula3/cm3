# NOTE: This one Makefile works with Microsoft nmake and GNU make.
# They use different conditional syntax, but each can be nested and inverted within the other.

OUT=UnwindTest.exe UnwindTestOpt.exe UnwindTestFullOpt.exe

all: $(OUT)

ifdef MAKEDIR:
!ifdef MAKEDIR

ROOT=..\..\..\..\..\..
OUT=UnwindTest.exe UnwindTestOpt.exe UnwindTestFullOpt.exe

DEP=$(ROOT)\m3-libs\m3core\src\runtime\walker\m3unwind.c \
    $(ROOT)\m3-libs\m3core\src\runtime\walker\m3unwind.h \
    $(ROOT)\m3-libs\m3core\src\runtime\walker\m3unwind.h \
    $(ROOT)\m3-sys\m3tests\src\p3\p429\UnwindTest.c

BUILD=-MD -Z7 -DUNWINDTEST_MAIN $(ROOT)\m3-sys\m3tests\src\p3\p429\UnwindTest.c -I $(ROOT)\m3-libs\m3core\src -I$(ROOT)\m3-libs\m3core\src\runtime\walker -link -incremental:no -out:$@ onecore.lib

UnwindTest.exe : $(DEP)
  cl $(BUILD)

UnwindTestOpt.exe : $(DEP)
  cl -Ox -Oy- $(BUILD)

UnwindTestFullOpt.exe : $(DEP)
  cl -DUNWIND_TEST_FULLOPT -Ox $(BUILD)

clean:
  -del $(OUT) 2>nul:
  -del *.obj *.pdb *.exe 2>nul:

test: $(OUT)
 !$**

!else
else

ROOT=../../../../../..

DEP=$(ROOT)/m3-libs/m3core/src/runtime/walker/m3unwind.c \
    $(ROOT)/m3-libs/m3core/src/runtime/walker/m3unwind.h \
    $(ROOT)/m3-libs/m3core/src/runtime/walker/m3unwind.h \
    $(ROOT)/m3-sys/m3tests/src/p3/p429/UnwindTest.c

BUILD=-g -mconsole -DUNWINDTEST_MAIN $(ROOT)/m3-sys/m3tests/src/p3/p429/UnwindTest.c -I $(ROOT)/m3-libs/m3core/src -I$(ROOT)/m3-libs/m3core/src/runtime/walker -o $@

UnwindTest.exe : $(DEP)
	gcc $(BUILD)

UnwindTestOpt.exe : $(DEP)
	gcc -O2 $(BUILD)

UnwindTestFullOpt.exe : $(DEP)
	gcc -DUNWIND_TEST_FULLOPT -O2 $(BUILD)

clean:
	-rm $(OUT) 2>/dev/null
	-rm *.o *.obj *.pdb *.exe 2>/dev/null

test: $(OUT)
	./UnwindTest.exe
	./UnwindTestOpt.exe
	./UnwindTestFullOpt.exe

endif
!endif :
