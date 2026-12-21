Critical Mass Modula-3 for 64-bit Windows
========================================

This installer contains the CM3 AMD64_NT compiler and its libraries.
Run "cm3 -version" to see the exact release and source revision.

The Start Menu shortcut "CM3 x64 Developer Command Prompt" loads the Visual
Studio x64 C++ environment and adds this CM3 installation to PATH. You can
also open cm3-dev.bat from the installation directory. The prompt stays open
when the batch file is opened directly.

Setup can download Microsoft C++ Build Tools and a Windows SDK if either is
missing. This option needs an internet connection and administrator rights.
The C++ tools and SDK are needed to compile Modula-3 programs. Setup also
checks the x64 Visual C++ runtime and installs the bundled Microsoft
redistributable if needed. The runtime is needed to run the compiler.

An all-users installation lets standard accounts read and run CM3, but
shipping packages with "cm3 -ship" needs an elevated prompt. Choose a
per-user installation if you ship your own packages. An upgrade removes
the files installed by the previous version, including any local changes
to bin\cm3.cfg or bin\config. Back up those changes before upgrading.
Setup refuses an all-users location under a directory that standard accounts
can replace. Setup creates the default C:\cm3 directory with protected
permissions and refuses an existing directory without them.

CM3 source and installation instructions:
https://github.com/modula3/cm3
https://github.com/modula3/cm3/blob/master/docs/INSTALL.md

Copyright and license notices are in the license directory.
