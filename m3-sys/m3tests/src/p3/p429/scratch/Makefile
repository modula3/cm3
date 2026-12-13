ROOT=..\..\..\..\..\..
OUT=UnwindTest.exe UnwindTestOpt.exe UnwindTestFullOpt.exe

all: $(OUT)

DEP=$(ROOT)\m3-libs\m3core\src\runtime\walker\m3unwind.c \
    $(ROOT)\m3-libs\m3core\src\runtime\walker\m3unwind.h \
    $(ROOT)\m3-libs\m3core\src\runtime\walker\m3unwind.h \
    $(ROOT)\m3-sys\m3tests\src\p3\p429\UnwindTest.c

BUILD=-Z7 -DUNWINDTEST_MAIN $(ROOT)\m3-sys\m3tests\src\p3\p429\UnwindTest.c -I $(ROOT)\m3-libs\m3core\src -I$(ROOT)\m3-libs\m3core\src\runtime\walker -link -incremental:no -out:$@

UnwindTest.exe : $(DEP)
  cl $(BUILD)

UnwindTestOpt.exe : $(DEP)
  cl -Ox -Oy- $(BUILD)

UnwindTestFullOpt.exe : $(DEP)
  cl -DUNWIND_TEST_FULLOPT -Ox $(BUILD)

clean:
  -del $(OUT) 2>nul:
  -del  *.obj *.pdb *.exe 2>nul:

test: $(OUT)
 !$**
