Test m3core Unwind a very thin wrapper over libgcc _Unwind_Backtrace.
Based on p429 test of RTStack (which cannot be easily efficiently
implemented over libgcc _Unwind_Backtrace, requires either quadratic
behavior or a cache, so let's try to replace with Unwind/RTUnwind).
