# Microsoft Developer Studio Generated NMAKE File, Based on ANESTWAVE.dsp
!IF "$(CFG)" == ""
CFG=ANESTWAVE - Win32 Debug
!MESSAGE No configuration specified. Defaulting to ANESTWAVE - Win32 Debug.
!ENDIF 

!IF "$(CFG)" != "ANESTWAVE - Win32 Release" && "$(CFG)" != "ANESTWAVE - Win32 Debug"
!MESSAGE Invalid configuration "$(CFG)" specified.
!MESSAGE You can specify a configuration when running NMAKE
!MESSAGE by defining the macro CFG on the command line. For example:
!MESSAGE 
!MESSAGE NMAKE /f "ANESTWAVE.mak" CFG="ANESTWAVE - Win32 Debug"
!MESSAGE 
!MESSAGE Possible choices for configuration are:
!MESSAGE 
!MESSAGE "ANESTWAVE - Win32 Release" (based on "Win32 (x86) QuickWin Application")
!MESSAGE "ANESTWAVE - Win32 Debug" (based on "Win32 (x86) QuickWin Application")
!MESSAGE 
!ERROR An invalid configuration is specified.
!ENDIF 

!IF "$(OS)" == "Windows_NT"
NULL=
!ELSE 
NULL=nul
!ENDIF 

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"

OUTDIR=.\Release
INTDIR=.\Release
# Begin Custom Macros
OutDir=.\Release
# End Custom Macros

ALL : "$(OUTDIR)\ANESTWAVE.exe"


CLEAN :
	-@erase "$(INTDIR)\1GL.OBJ"
	-@erase "$(INTDIR)\ANEST.OBJ"
	-@erase "$(INTDIR)\ASSEMBLMN.OBJ"
	-@erase "$(INTDIR)\ASSEMBLMNV.OBJ"
	-@erase "$(INTDIR)\Atualiza.obj"
	-@erase "$(INTDIR)\BETAEQUI.obj"
	-@erase "$(INTDIR)\BLRMRK.OBJ"
	-@erase "$(INTDIR)\COMP_HER.OBJ"
	-@erase "$(INTDIR)\DEFBETA.obj"
	-@erase "$(INTDIR)\Desviop.obj"
	-@erase "$(INTDIR)\DNORM.obj"
	-@erase "$(INTDIR)\Elementos.obj"
	-@erase "$(INTDIR)\ERRF.obj"
	-@erase "$(INTDIR)\Esforcos.obj"
	-@erase "$(INTDIR)\FORCA.OBJ"
	-@erase "$(INTDIR)\Gauss.obj"
	-@erase "$(INTDIR)\GERACMPLX.OBJ"
	-@erase "$(INTDIR)\GERACMPLX2.OBJ"
	-@erase "$(INTDIR)\GERACMPLX2V.OBJ"
	-@erase "$(INTDIR)\GERACMPLXV.OBJ"
	-@erase "$(INTDIR)\GERAFA.OBJ"
	-@erase "$(INTDIR)\gerasinal.obj"
	-@erase "$(INTDIR)\HARRIS.OBJ"
	-@erase "$(INTDIR)\HERMITE.OBJ"
	-@erase "$(INTDIR)\Jacob.obj"
	-@erase "$(INTDIR)\JONSWAP.OBJ"
	-@erase "$(INTDIR)\KURTOSIS.OBJ"
	-@erase "$(INTDIR)\LMOMENTS.OBJ"
	-@erase "$(INTDIR)\media.obj"
	-@erase "$(INTDIR)\Mkmodal.obj"
	-@erase "$(INTDIR)\Modal.obj"
	-@erase "$(INTDIR)\Mola.obj"
	-@erase "$(INTDIR)\nataf.obj"
	-@erase "$(INTDIR)\NEWMARK.obj"
	-@erase "$(INTDIR)\Norigh.obj"
	-@erase "$(INTDIR)\Nos.obj"
	-@erase "$(INTDIR)\OPTIMIZE.obj"
	-@erase "$(INTDIR)\PERFIL.OBJ"
	-@erase "$(INTDIR)\PIERSON.OBJ"
	-@erase "$(INTDIR)\Plotar.obj"
	-@erase "$(INTDIR)\PNORM.obj"
	-@erase "$(INTDIR)\Port2d.obj"
	-@erase "$(INTDIR)\PrepArq.obj"
	-@erase "$(INTDIR)\RETORNA.obj"
	-@erase "$(INTDIR)\rice.obj"
	-@erase "$(INTDIR)\Runge.obj"
	-@erase "$(INTDIR)\Sistema.obj"
	-@erase "$(INTDIR)\SKEWNESS.OBJ"
	-@erase "$(INTDIR)\SOLVE.obj"
	-@erase "$(INTDIR)\SORT.obj"
	-@erase "$(INTDIR)\SPECTWIND.obj"
	-@erase "$(INTDIR)\TermosTF.obj"
	-@erase "$(INTDIR)\Trel2d.obj"
	-@erase "$(INTDIR)\WFIT1.OBJ"
	-@erase "$(INTDIR)\WFIT2.OBJ"
	-@erase "$(INTDIR)\Wfit3.obj"
	-@erase "$(INTDIR)\WFIT4.OBJ"
	-@erase "$(INTDIR)\Wfit5.obj"
	-@erase "$(INTDIR)\Wfit6.obj"
	-@erase "$(OUTDIR)\ANESTWAVE.exe"

"$(OUTDIR)" :
    if not exist "$(OUTDIR)/$(NULL)" mkdir "$(OUTDIR)"

F90=df.exe
F90_PROJ=/compile_only /include:"Release/" /libs:qwin /nologo /warn:nofileopt /module:"Release/" /object:"Release/" 
F90_OBJS=.\Release/

.SUFFIXES: .fpp

.for{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

.f{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

.f90{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

.fpp{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

CPP=cl.exe
CPP_PROJ=/nologo /ML /W3 /GX /O2 /D "WIN32" /D "NDEBUG" /D "_WINDOWS" /D "_MBCS" /Fp"$(INTDIR)\ANESTWAVE.pch" /YX /Fo"$(INTDIR)\\" /Fd"$(INTDIR)\\" /FD /c 

.c{$(INTDIR)}.obj::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.cpp{$(INTDIR)}.obj::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.cxx{$(INTDIR)}.obj::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.c{$(INTDIR)}.sbr::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.cpp{$(INTDIR)}.sbr::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.cxx{$(INTDIR)}.sbr::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

MTL=midl.exe
MTL_PROJ=/nologo /D "NDEBUG" /mktyplib203 /win32 
RSC=rc.exe
BSC32=bscmake.exe
BSC32_FLAGS=/nologo /o"$(OUTDIR)\ANESTWAVE.bsc" 
BSC32_SBRS= \
	
LINK32=link.exe
LINK32_FLAGS=kernel32.lib /nologo /entry:"WinMainCRTStartup" /subsystem:windows /incremental:no /pdb:"$(OUTDIR)\ANESTWAVE.pdb" /machine:I386 /nodefaultlib:"dfconsol.lib" /out:"$(OUTDIR)\ANESTWAVE.exe" 
LINK32_OBJS= \
	"$(INTDIR)\1GL.OBJ" \
	"$(INTDIR)\ANEST.OBJ" \
	"$(INTDIR)\ASSEMBLMN.OBJ" \
	"$(INTDIR)\ASSEMBLMNV.OBJ" \
	"$(INTDIR)\Atualiza.obj" \
	"$(INTDIR)\BETAEQUI.obj" \
	"$(INTDIR)\BLRMRK.OBJ" \
	"$(INTDIR)\COMP_HER.OBJ" \
	"$(INTDIR)\DEFBETA.obj" \
	"$(INTDIR)\Desviop.obj" \
	"$(INTDIR)\DNORM.obj" \
	"$(INTDIR)\Elementos.obj" \
	"$(INTDIR)\ERRF.obj" \
	"$(INTDIR)\Esforcos.obj" \
	"$(INTDIR)\FORCA.OBJ" \
	"$(INTDIR)\Gauss.obj" \
	"$(INTDIR)\GERACMPLX.OBJ" \
	"$(INTDIR)\GERACMPLX2.OBJ" \
	"$(INTDIR)\GERACMPLX2V.OBJ" \
	"$(INTDIR)\GERACMPLXV.OBJ" \
	"$(INTDIR)\GERAFA.OBJ" \
	"$(INTDIR)\gerasinal.obj" \
	"$(INTDIR)\HARRIS.OBJ" \
	"$(INTDIR)\HERMITE.OBJ" \
	"$(INTDIR)\Jacob.obj" \
	"$(INTDIR)\JONSWAP.OBJ" \
	"$(INTDIR)\KURTOSIS.OBJ" \
	"$(INTDIR)\LMOMENTS.OBJ" \
	"$(INTDIR)\media.obj" \
	"$(INTDIR)\Mkmodal.obj" \
	"$(INTDIR)\Modal.obj" \
	"$(INTDIR)\Mola.obj" \
	"$(INTDIR)\nataf.obj" \
	"$(INTDIR)\NEWMARK.obj" \
	"$(INTDIR)\Norigh.obj" \
	"$(INTDIR)\Nos.obj" \
	"$(INTDIR)\OPTIMIZE.obj" \
	"$(INTDIR)\PERFIL.OBJ" \
	"$(INTDIR)\PIERSON.OBJ" \
	"$(INTDIR)\Plotar.obj" \
	"$(INTDIR)\PNORM.obj" \
	"$(INTDIR)\Port2d.obj" \
	"$(INTDIR)\PrepArq.obj" \
	"$(INTDIR)\RETORNA.obj" \
	"$(INTDIR)\rice.obj" \
	"$(INTDIR)\Runge.obj" \
	"$(INTDIR)\Sistema.obj" \
	"$(INTDIR)\SKEWNESS.OBJ" \
	"$(INTDIR)\SOLVE.obj" \
	"$(INTDIR)\SORT.obj" \
	"$(INTDIR)\SPECTWIND.obj" \
	"$(INTDIR)\TermosTF.obj" \
	"$(INTDIR)\Trel2d.obj" \
	"$(INTDIR)\WFIT1.OBJ" \
	"$(INTDIR)\WFIT2.OBJ" \
	"$(INTDIR)\Wfit3.obj" \
	"$(INTDIR)\WFIT4.OBJ" \
	"$(INTDIR)\Wfit5.obj" \
	"$(INTDIR)\Wfit6.obj"

"$(OUTDIR)\ANESTWAVE.exe" : "$(OUTDIR)" $(DEF_FILE) $(LINK32_OBJS)
    $(LINK32) @<<
  $(LINK32_FLAGS) $(LINK32_OBJS)
<<

!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"

OUTDIR=.\Debug
INTDIR=.\Debug
# Begin Custom Macros
OutDir=.\Debug
# End Custom Macros

ALL : "$(OUTDIR)\ANESTWAVE.exe" "$(OUTDIR)\ANESTWAVE.bsc"


CLEAN :
	-@erase "$(INTDIR)\1GL.OBJ"
	-@erase "$(INTDIR)\1GL.SBR"
	-@erase "$(INTDIR)\ANEST.OBJ"
	-@erase "$(INTDIR)\ANEST.SBR"
	-@erase "$(INTDIR)\ASSEMBLMN.OBJ"
	-@erase "$(INTDIR)\ASSEMBLMN.SBR"
	-@erase "$(INTDIR)\ASSEMBLMNV.OBJ"
	-@erase "$(INTDIR)\ASSEMBLMNV.SBR"
	-@erase "$(INTDIR)\Atualiza.obj"
	-@erase "$(INTDIR)\Atualiza.sbr"
	-@erase "$(INTDIR)\BETAEQUI.obj"
	-@erase "$(INTDIR)\BETAEQUI.sbr"
	-@erase "$(INTDIR)\BLRMRK.OBJ"
	-@erase "$(INTDIR)\BLRMRK.SBR"
	-@erase "$(INTDIR)\COMP_HER.OBJ"
	-@erase "$(INTDIR)\COMP_HER.SBR"
	-@erase "$(INTDIR)\DEFBETA.obj"
	-@erase "$(INTDIR)\DEFBETA.sbr"
	-@erase "$(INTDIR)\Desviop.obj"
	-@erase "$(INTDIR)\Desviop.sbr"
	-@erase "$(INTDIR)\DF60.PDB"
	-@erase "$(INTDIR)\DNORM.obj"
	-@erase "$(INTDIR)\DNORM.sbr"
	-@erase "$(INTDIR)\Elementos.obj"
	-@erase "$(INTDIR)\Elementos.sbr"
	-@erase "$(INTDIR)\ERRF.obj"
	-@erase "$(INTDIR)\ERRF.sbr"
	-@erase "$(INTDIR)\Esforcos.obj"
	-@erase "$(INTDIR)\Esforcos.sbr"
	-@erase "$(INTDIR)\FORCA.OBJ"
	-@erase "$(INTDIR)\FORCA.SBR"
	-@erase "$(INTDIR)\Gauss.obj"
	-@erase "$(INTDIR)\Gauss.sbr"
	-@erase "$(INTDIR)\GERACMPLX.OBJ"
	-@erase "$(INTDIR)\GERACMPLX.SBR"
	-@erase "$(INTDIR)\GERACMPLX2.OBJ"
	-@erase "$(INTDIR)\GERACMPLX2.SBR"
	-@erase "$(INTDIR)\GERACMPLX2V.OBJ"
	-@erase "$(INTDIR)\GERACMPLX2V.SBR"
	-@erase "$(INTDIR)\GERACMPLXV.OBJ"
	-@erase "$(INTDIR)\GERACMPLXV.SBR"
	-@erase "$(INTDIR)\GERAFA.OBJ"
	-@erase "$(INTDIR)\GERAFA.SBR"
	-@erase "$(INTDIR)\gerasinal.obj"
	-@erase "$(INTDIR)\gerasinal.sbr"
	-@erase "$(INTDIR)\HARRIS.OBJ"
	-@erase "$(INTDIR)\HARRIS.SBR"
	-@erase "$(INTDIR)\HERMITE.OBJ"
	-@erase "$(INTDIR)\HERMITE.SBR"
	-@erase "$(INTDIR)\Jacob.obj"
	-@erase "$(INTDIR)\Jacob.sbr"
	-@erase "$(INTDIR)\JONSWAP.OBJ"
	-@erase "$(INTDIR)\JONSWAP.SBR"
	-@erase "$(INTDIR)\KURTOSIS.OBJ"
	-@erase "$(INTDIR)\KURTOSIS.SBR"
	-@erase "$(INTDIR)\LMOMENTS.OBJ"
	-@erase "$(INTDIR)\LMOMENTS.SBR"
	-@erase "$(INTDIR)\media.obj"
	-@erase "$(INTDIR)\media.sbr"
	-@erase "$(INTDIR)\Mkmodal.obj"
	-@erase "$(INTDIR)\Mkmodal.sbr"
	-@erase "$(INTDIR)\Modal.obj"
	-@erase "$(INTDIR)\Modal.sbr"
	-@erase "$(INTDIR)\Mola.obj"
	-@erase "$(INTDIR)\Mola.sbr"
	-@erase "$(INTDIR)\nataf.obj"
	-@erase "$(INTDIR)\nataf.sbr"
	-@erase "$(INTDIR)\NEWMARK.obj"
	-@erase "$(INTDIR)\NEWMARK.sbr"
	-@erase "$(INTDIR)\Norigh.obj"
	-@erase "$(INTDIR)\Norigh.sbr"
	-@erase "$(INTDIR)\Nos.obj"
	-@erase "$(INTDIR)\Nos.sbr"
	-@erase "$(INTDIR)\OPTIMIZE.obj"
	-@erase "$(INTDIR)\OPTIMIZE.sbr"
	-@erase "$(INTDIR)\PERFIL.OBJ"
	-@erase "$(INTDIR)\PERFIL.SBR"
	-@erase "$(INTDIR)\PIERSON.OBJ"
	-@erase "$(INTDIR)\PIERSON.SBR"
	-@erase "$(INTDIR)\Plotar.obj"
	-@erase "$(INTDIR)\Plotar.sbr"
	-@erase "$(INTDIR)\PNORM.obj"
	-@erase "$(INTDIR)\PNORM.sbr"
	-@erase "$(INTDIR)\Port2d.obj"
	-@erase "$(INTDIR)\Port2d.sbr"
	-@erase "$(INTDIR)\PrepArq.obj"
	-@erase "$(INTDIR)\PrepArq.sbr"
	-@erase "$(INTDIR)\RETORNA.obj"
	-@erase "$(INTDIR)\RETORNA.sbr"
	-@erase "$(INTDIR)\rice.obj"
	-@erase "$(INTDIR)\rice.sbr"
	-@erase "$(INTDIR)\Runge.obj"
	-@erase "$(INTDIR)\Runge.sbr"
	-@erase "$(INTDIR)\Sistema.obj"
	-@erase "$(INTDIR)\Sistema.sbr"
	-@erase "$(INTDIR)\SKEWNESS.OBJ"
	-@erase "$(INTDIR)\SKEWNESS.SBR"
	-@erase "$(INTDIR)\SOLVE.obj"
	-@erase "$(INTDIR)\SOLVE.sbr"
	-@erase "$(INTDIR)\SORT.obj"
	-@erase "$(INTDIR)\SORT.sbr"
	-@erase "$(INTDIR)\SPECTWIND.obj"
	-@erase "$(INTDIR)\SPECTWIND.sbr"
	-@erase "$(INTDIR)\TermosTF.obj"
	-@erase "$(INTDIR)\TermosTF.sbr"
	-@erase "$(INTDIR)\Trel2d.obj"
	-@erase "$(INTDIR)\Trel2d.sbr"
	-@erase "$(INTDIR)\WFIT1.OBJ"
	-@erase "$(INTDIR)\WFIT1.SBR"
	-@erase "$(INTDIR)\WFIT2.OBJ"
	-@erase "$(INTDIR)\WFIT2.SBR"
	-@erase "$(INTDIR)\Wfit3.obj"
	-@erase "$(INTDIR)\Wfit3.sbr"
	-@erase "$(INTDIR)\WFIT4.OBJ"
	-@erase "$(INTDIR)\WFIT4.SBR"
	-@erase "$(INTDIR)\Wfit5.obj"
	-@erase "$(INTDIR)\Wfit5.sbr"
	-@erase "$(INTDIR)\Wfit6.obj"
	-@erase "$(INTDIR)\Wfit6.sbr"
	-@erase "$(OUTDIR)\ANESTWAVE.bsc"
	-@erase "$(OUTDIR)\ANESTWAVE.exe"
	-@erase "$(OUTDIR)\ANESTWAVE.ilk"
	-@erase "$(OUTDIR)\ANESTWAVE.map"
	-@erase "$(OUTDIR)\ANESTWAVE.pdb"

"$(OUTDIR)" :
    if not exist "$(OUTDIR)/$(NULL)" mkdir "$(OUTDIR)"

F90=df.exe
F90_PROJ=/browser:"Debug/" /check:bounds /compile_only /debug:full /include:"Debug/" /libs:qwin /nologo /traceback /warn:argument_checking /warn:nofileopt /module:"Debug/" /object:"Debug/" /pdbfile:"Debug/DF60.PDB" 
F90_OBJS=.\Debug/

.SUFFIXES: .fpp

.for{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

.f{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

.f90{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

.fpp{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

CPP=cl.exe
CPP_PROJ=/nologo /MLd /W3 /Gm /GX /ZI /Od /D "WIN32" /D "_DEBUG" /D "_WINDOWS" /D "_MBCS" /Fp"$(INTDIR)\ANESTWAVE.pch" /YX /Fo"$(INTDIR)\\" /Fd"$(INTDIR)\\" /FD /GZ /c 

.c{$(INTDIR)}.obj::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.cpp{$(INTDIR)}.obj::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.cxx{$(INTDIR)}.obj::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.c{$(INTDIR)}.sbr::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.cpp{$(INTDIR)}.sbr::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

.cxx{$(INTDIR)}.sbr::
   $(CPP) @<<
   $(CPP_PROJ) $< 
<<

MTL=midl.exe
MTL_PROJ=/nologo /D "_DEBUG" /mktyplib203 /win32 
RSC=rc.exe
BSC32=bscmake.exe
BSC32_FLAGS=/nologo /o"$(OUTDIR)\ANESTWAVE.bsc" 
BSC32_SBRS= \
	"$(INTDIR)\1GL.SBR" \
	"$(INTDIR)\ANEST.SBR" \
	"$(INTDIR)\ASSEMBLMN.SBR" \
	"$(INTDIR)\ASSEMBLMNV.SBR" \
	"$(INTDIR)\Atualiza.sbr" \
	"$(INTDIR)\BETAEQUI.sbr" \
	"$(INTDIR)\BLRMRK.SBR" \
	"$(INTDIR)\COMP_HER.SBR" \
	"$(INTDIR)\DEFBETA.sbr" \
	"$(INTDIR)\Desviop.sbr" \
	"$(INTDIR)\DNORM.sbr" \
	"$(INTDIR)\Elementos.sbr" \
	"$(INTDIR)\ERRF.sbr" \
	"$(INTDIR)\Esforcos.sbr" \
	"$(INTDIR)\FORCA.SBR" \
	"$(INTDIR)\Gauss.sbr" \
	"$(INTDIR)\GERACMPLX.SBR" \
	"$(INTDIR)\GERACMPLX2.SBR" \
	"$(INTDIR)\GERACMPLX2V.SBR" \
	"$(INTDIR)\GERACMPLXV.SBR" \
	"$(INTDIR)\GERAFA.SBR" \
	"$(INTDIR)\gerasinal.sbr" \
	"$(INTDIR)\HARRIS.SBR" \
	"$(INTDIR)\HERMITE.SBR" \
	"$(INTDIR)\Jacob.sbr" \
	"$(INTDIR)\JONSWAP.SBR" \
	"$(INTDIR)\KURTOSIS.SBR" \
	"$(INTDIR)\LMOMENTS.SBR" \
	"$(INTDIR)\media.sbr" \
	"$(INTDIR)\Mkmodal.sbr" \
	"$(INTDIR)\Modal.sbr" \
	"$(INTDIR)\Mola.sbr" \
	"$(INTDIR)\nataf.sbr" \
	"$(INTDIR)\NEWMARK.sbr" \
	"$(INTDIR)\Norigh.sbr" \
	"$(INTDIR)\Nos.sbr" \
	"$(INTDIR)\OPTIMIZE.sbr" \
	"$(INTDIR)\PERFIL.SBR" \
	"$(INTDIR)\PIERSON.SBR" \
	"$(INTDIR)\Plotar.sbr" \
	"$(INTDIR)\PNORM.sbr" \
	"$(INTDIR)\Port2d.sbr" \
	"$(INTDIR)\PrepArq.sbr" \
	"$(INTDIR)\RETORNA.sbr" \
	"$(INTDIR)\rice.sbr" \
	"$(INTDIR)\Runge.sbr" \
	"$(INTDIR)\Sistema.sbr" \
	"$(INTDIR)\SKEWNESS.SBR" \
	"$(INTDIR)\SOLVE.sbr" \
	"$(INTDIR)\SORT.sbr" \
	"$(INTDIR)\SPECTWIND.sbr" \
	"$(INTDIR)\TermosTF.sbr" \
	"$(INTDIR)\Trel2d.sbr" \
	"$(INTDIR)\WFIT1.SBR" \
	"$(INTDIR)\WFIT2.SBR" \
	"$(INTDIR)\Wfit3.sbr" \
	"$(INTDIR)\WFIT4.SBR" \
	"$(INTDIR)\Wfit5.sbr" \
	"$(INTDIR)\Wfit6.sbr"

"$(OUTDIR)\ANESTWAVE.bsc" : "$(OUTDIR)" $(BSC32_SBRS)
    $(BSC32) @<<
  $(BSC32_FLAGS) $(BSC32_SBRS)
<<

LINK32=link.exe
LINK32_FLAGS=kernel32.lib /nologo /entry:"WinMainCRTStartup" /subsystem:windows /incremental:yes /pdb:"$(OUTDIR)\ANESTWAVE.pdb" /map:"$(INTDIR)\ANESTWAVE.map" /debug /machine:I386 /nodefaultlib:"dfconsol.lib" /out:"$(OUTDIR)\ANESTWAVE.exe" /pdbtype:sept 
LINK32_OBJS= \
	"$(INTDIR)\1GL.OBJ" \
	"$(INTDIR)\ANEST.OBJ" \
	"$(INTDIR)\ASSEMBLMN.OBJ" \
	"$(INTDIR)\ASSEMBLMNV.OBJ" \
	"$(INTDIR)\Atualiza.obj" \
	"$(INTDIR)\BETAEQUI.obj" \
	"$(INTDIR)\BLRMRK.OBJ" \
	"$(INTDIR)\COMP_HER.OBJ" \
	"$(INTDIR)\DEFBETA.obj" \
	"$(INTDIR)\Desviop.obj" \
	"$(INTDIR)\DNORM.obj" \
	"$(INTDIR)\Elementos.obj" \
	"$(INTDIR)\ERRF.obj" \
	"$(INTDIR)\Esforcos.obj" \
	"$(INTDIR)\FORCA.OBJ" \
	"$(INTDIR)\Gauss.obj" \
	"$(INTDIR)\GERACMPLX.OBJ" \
	"$(INTDIR)\GERACMPLX2.OBJ" \
	"$(INTDIR)\GERACMPLX2V.OBJ" \
	"$(INTDIR)\GERACMPLXV.OBJ" \
	"$(INTDIR)\GERAFA.OBJ" \
	"$(INTDIR)\gerasinal.obj" \
	"$(INTDIR)\HARRIS.OBJ" \
	"$(INTDIR)\HERMITE.OBJ" \
	"$(INTDIR)\Jacob.obj" \
	"$(INTDIR)\JONSWAP.OBJ" \
	"$(INTDIR)\KURTOSIS.OBJ" \
	"$(INTDIR)\LMOMENTS.OBJ" \
	"$(INTDIR)\media.obj" \
	"$(INTDIR)\Mkmodal.obj" \
	"$(INTDIR)\Modal.obj" \
	"$(INTDIR)\Mola.obj" \
	"$(INTDIR)\nataf.obj" \
	"$(INTDIR)\NEWMARK.obj" \
	"$(INTDIR)\Norigh.obj" \
	"$(INTDIR)\Nos.obj" \
	"$(INTDIR)\OPTIMIZE.obj" \
	"$(INTDIR)\PERFIL.OBJ" \
	"$(INTDIR)\PIERSON.OBJ" \
	"$(INTDIR)\Plotar.obj" \
	"$(INTDIR)\PNORM.obj" \
	"$(INTDIR)\Port2d.obj" \
	"$(INTDIR)\PrepArq.obj" \
	"$(INTDIR)\RETORNA.obj" \
	"$(INTDIR)\rice.obj" \
	"$(INTDIR)\Runge.obj" \
	"$(INTDIR)\Sistema.obj" \
	"$(INTDIR)\SKEWNESS.OBJ" \
	"$(INTDIR)\SOLVE.obj" \
	"$(INTDIR)\SORT.obj" \
	"$(INTDIR)\SPECTWIND.obj" \
	"$(INTDIR)\TermosTF.obj" \
	"$(INTDIR)\Trel2d.obj" \
	"$(INTDIR)\WFIT1.OBJ" \
	"$(INTDIR)\WFIT2.OBJ" \
	"$(INTDIR)\Wfit3.obj" \
	"$(INTDIR)\WFIT4.OBJ" \
	"$(INTDIR)\Wfit5.obj" \
	"$(INTDIR)\Wfit6.obj"

"$(OUTDIR)\ANESTWAVE.exe" : "$(OUTDIR)" $(DEF_FILE) $(LINK32_OBJS)
    $(LINK32) @<<
  $(LINK32_FLAGS) $(LINK32_OBJS)
<<

!ENDIF 


!IF "$(NO_EXTERNAL_DEPS)" != "1"
!IF EXISTS("ANESTWAVE.dep")
!INCLUDE "ANESTWAVE.dep"
!ELSE 
!MESSAGE Warning: cannot find "ANESTWAVE.dep"
!ENDIF 
!ENDIF 


!IF "$(CFG)" == "ANESTWAVE - Win32 Release" || "$(CFG)" == "ANESTWAVE - Win32 Debug"
SOURCE=.\1GL.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\1GL.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\1GL.OBJ"	"$(INTDIR)\1GL.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\ANEST.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\ANEST.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\ANEST.OBJ"	"$(INTDIR)\ANEST.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\ASSEMBLMN.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\ASSEMBLMN.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\ASSEMBLMN.OBJ"	"$(INTDIR)\ASSEMBLMN.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\ASSEMBLMNV.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\ASSEMBLMNV.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\ASSEMBLMNV.OBJ"	"$(INTDIR)\ASSEMBLMNV.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Atualiza.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Atualiza.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Atualiza.obj"	"$(INTDIR)\Atualiza.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\BETAEQUI.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\BETAEQUI.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\BETAEQUI.obj"	"$(INTDIR)\BETAEQUI.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\BLRMRK.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\BLRMRK.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\BLRMRK.OBJ"	"$(INTDIR)\BLRMRK.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\COMP_HER.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\COMP_HER.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\COMP_HER.OBJ"	"$(INTDIR)\COMP_HER.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\DEFBETA.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\DEFBETA.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\DEFBETA.obj"	"$(INTDIR)\DEFBETA.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Desviop.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Desviop.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Desviop.obj"	"$(INTDIR)\Desviop.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\DNORM.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\DNORM.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\DNORM.obj"	"$(INTDIR)\DNORM.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Elementos.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Elementos.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Elementos.obj"	"$(INTDIR)\Elementos.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\ERRF.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\ERRF.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\ERRF.obj"	"$(INTDIR)\ERRF.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Esforcos.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Esforcos.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Esforcos.obj"	"$(INTDIR)\Esforcos.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\FORCA.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\FORCA.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\FORCA.OBJ"	"$(INTDIR)\FORCA.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Gauss.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Gauss.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Gauss.obj"	"$(INTDIR)\Gauss.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\GERACMPLX.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\GERACMPLX.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\GERACMPLX.OBJ"	"$(INTDIR)\GERACMPLX.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\GERACMPLX2.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\GERACMPLX2.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\GERACMPLX2.OBJ"	"$(INTDIR)\GERACMPLX2.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\GERACMPLX2V.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\GERACMPLX2V.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\GERACMPLX2V.OBJ"	"$(INTDIR)\GERACMPLX2V.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\GERACMPLXV.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\GERACMPLXV.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\GERACMPLXV.OBJ"	"$(INTDIR)\GERACMPLXV.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\GERAFA.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\GERAFA.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\GERAFA.OBJ"	"$(INTDIR)\GERAFA.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\gerasinal.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\gerasinal.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\gerasinal.obj"	"$(INTDIR)\gerasinal.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\HARRIS.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\HARRIS.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\HARRIS.OBJ"	"$(INTDIR)\HARRIS.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\HERMITE.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\HERMITE.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\HERMITE.OBJ"	"$(INTDIR)\HERMITE.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Jacob.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Jacob.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Jacob.obj"	"$(INTDIR)\Jacob.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\JONSWAP.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\JONSWAP.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\JONSWAP.OBJ"	"$(INTDIR)\JONSWAP.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\KURTOSIS.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\KURTOSIS.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\KURTOSIS.OBJ"	"$(INTDIR)\KURTOSIS.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\LMOMENTS.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\LMOMENTS.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\LMOMENTS.OBJ"	"$(INTDIR)\LMOMENTS.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\media.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\media.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\media.obj"	"$(INTDIR)\media.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Mkmodal.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Mkmodal.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Mkmodal.obj"	"$(INTDIR)\Mkmodal.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Modal.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Modal.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Modal.obj"	"$(INTDIR)\Modal.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Mola.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Mola.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Mola.obj"	"$(INTDIR)\Mola.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\nataf.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\nataf.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\nataf.obj"	"$(INTDIR)\nataf.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\NEWMARK.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\NEWMARK.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\NEWMARK.obj"	"$(INTDIR)\NEWMARK.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Norigh.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Norigh.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Norigh.obj"	"$(INTDIR)\Norigh.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Nos.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Nos.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Nos.obj"	"$(INTDIR)\Nos.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\OPTIMIZE.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\OPTIMIZE.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\OPTIMIZE.obj"	"$(INTDIR)\OPTIMIZE.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\PERFIL.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\PERFIL.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\PERFIL.OBJ"	"$(INTDIR)\PERFIL.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\PIERSON.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\PIERSON.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\PIERSON.OBJ"	"$(INTDIR)\PIERSON.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Plotar.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Plotar.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Plotar.obj"	"$(INTDIR)\Plotar.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\PNORM.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\PNORM.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\PNORM.obj"	"$(INTDIR)\PNORM.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Port2d.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Port2d.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Port2d.obj"	"$(INTDIR)\Port2d.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\PrepArq.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\PrepArq.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\PrepArq.obj"	"$(INTDIR)\PrepArq.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\RETORNA.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\RETORNA.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\RETORNA.obj"	"$(INTDIR)\RETORNA.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\rice.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\rice.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\rice.obj"	"$(INTDIR)\rice.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Runge.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Runge.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Runge.obj"	"$(INTDIR)\Runge.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Sistema.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Sistema.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Sistema.obj"	"$(INTDIR)\Sistema.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\SKEWNESS.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\SKEWNESS.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\SKEWNESS.OBJ"	"$(INTDIR)\SKEWNESS.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\SOLVE.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\SOLVE.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\SOLVE.obj"	"$(INTDIR)\SOLVE.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\SORT.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\SORT.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\SORT.obj"	"$(INTDIR)\SORT.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\SPECTWIND.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\SPECTWIND.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\SPECTWIND.obj"	"$(INTDIR)\SPECTWIND.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\TermosTF.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\TermosTF.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\TermosTF.obj"	"$(INTDIR)\TermosTF.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Trel2d.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Trel2d.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Trel2d.obj"	"$(INTDIR)\Trel2d.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\WFIT1.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\WFIT1.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\WFIT1.OBJ"	"$(INTDIR)\WFIT1.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\WFIT2.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\WFIT2.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\WFIT2.OBJ"	"$(INTDIR)\WFIT2.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Wfit3.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Wfit3.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Wfit3.obj"	"$(INTDIR)\Wfit3.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\WFIT4.FOR

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\WFIT4.OBJ" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\WFIT4.OBJ"	"$(INTDIR)\WFIT4.SBR" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Wfit5.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Wfit5.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Wfit5.obj"	"$(INTDIR)\Wfit5.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 

SOURCE=.\Wfit6.for

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"


"$(INTDIR)\Wfit6.obj" : $(SOURCE) "$(INTDIR)"


!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"


"$(INTDIR)\Wfit6.obj"	"$(INTDIR)\Wfit6.sbr" : $(SOURCE) "$(INTDIR)"


!ENDIF 


!ENDIF 

