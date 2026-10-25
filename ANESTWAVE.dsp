# Microsoft Developer Studio Project File - Name="ANESTWAVE" - Package Owner=<4>
# Microsoft Developer Studio Generated Build File, Format Version 6.00
# ** DO NOT EDIT **

# TARGTYPE "Win32 (x86) QuickWin Application" 0x0107

CFG=ANESTWAVE - Win32 Debug
!MESSAGE This is not a valid makefile. To build this project using NMAKE,
!MESSAGE use the Export Makefile command and run
!MESSAGE 
!MESSAGE NMAKE /f "ANESTWAVE.mak".
!MESSAGE 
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

# Begin Project
# PROP AllowPerConfigDependencies 0
# PROP Scc_ProjName ""
# PROP Scc_LocalPath ""
CPP=cl.exe
F90=df.exe
MTL=midl.exe
RSC=rc.exe

!IF  "$(CFG)" == "ANESTWAVE - Win32 Release"

# PROP BASE Use_MFC 0
# PROP BASE Use_Debug_Libraries 0
# PROP BASE Output_Dir "Release"
# PROP BASE Intermediate_Dir "Release"
# PROP BASE Target_Dir ""
# PROP Use_MFC 0
# PROP Use_Debug_Libraries 0
# PROP Output_Dir "Release"
# PROP Intermediate_Dir "Release"
# PROP Target_Dir ""
# ADD BASE F90 /compile_only /include:"Release/" /libs:qwin /nologo /warn:nofileopt
# ADD F90 /compile_only /include:"Release/" /libs:qwin /nologo /warn:nofileopt
# ADD BASE CPP /nologo /W3 /GX /O2 /D "WIN32" /D "NDEBUG" /D "_WINDOWS" /D "_MBCS" /YX /FD /c
# ADD CPP /nologo /W3 /GX /O2 /D "WIN32" /D "NDEBUG" /D "_WINDOWS" /D "_MBCS" /YX /FD /c
# ADD BASE MTL /nologo /D "NDEBUG" /mktyplib203 /win32
# ADD MTL /nologo /D "NDEBUG" /mktyplib203 /win32
# ADD BASE RSC /l 0x416 /d "NDEBUG"
# ADD RSC /l 0x416 /d "NDEBUG"
BSC32=bscmake.exe
# ADD BASE BSC32 /nologo
# ADD BSC32 /nologo
LINK32=link.exe
# ADD BASE LINK32 kernel32.lib /nologo /entry:"WinMainCRTStartup" /subsystem:windows /machine:I386 /nodefaultlib:"dfconsol.lib"
# ADD LINK32 kernel32.lib /nologo /entry:"WinMainCRTStartup" /subsystem:windows /machine:I386 /nodefaultlib:"dfconsol.lib"

!ELSEIF  "$(CFG)" == "ANESTWAVE - Win32 Debug"

# PROP BASE Use_MFC 0
# PROP BASE Use_Debug_Libraries 1
# PROP BASE Output_Dir "Debug"
# PROP BASE Intermediate_Dir "Debug"
# PROP BASE Target_Dir ""
# PROP Use_MFC 0
# PROP Use_Debug_Libraries 1
# PROP Output_Dir "Debug"
# PROP Intermediate_Dir "Debug"
# PROP Ignore_Export_Lib 0
# PROP Target_Dir ""
# ADD BASE F90 /check:bounds /compile_only /debug:full /include:"Debug/" /libs:qwin /nologo /traceback /warn:argument_checking /warn:nofileopt
# ADD F90 /check:bounds /compile_only /debug:full /include:"Debug/" /libs:qwin /nologo /traceback /warn:argument_checking /warn:nofileopt
# ADD BASE CPP /nologo /W3 /Gm /GX /ZI /Od /D "WIN32" /D "_DEBUG" /D "_WINDOWS" /D "_MBCS" /YX /FD /GZ /c
# ADD CPP /nologo /W3 /Gm /GX /ZI /Od /D "WIN32" /D "_DEBUG" /D "_WINDOWS" /D "_MBCS" /YX /FD /GZ /c
# ADD BASE MTL /nologo /D "_DEBUG" /mktyplib203 /win32
# ADD MTL /nologo /D "_DEBUG" /mktyplib203 /win32
# ADD BASE RSC /l 0x416 /d "_DEBUG"
# ADD RSC /l 0x416 /d "_DEBUG"
BSC32=bscmake.exe
# ADD BASE BSC32 /nologo
# ADD BSC32 /nologo
LINK32=link.exe
# ADD BASE LINK32 kernel32.lib /nologo /entry:"WinMainCRTStartup" /subsystem:windows /debug /machine:I386 /nodefaultlib:"dfconsol.lib" /pdbtype:sept
# ADD LINK32 kernel32.lib /nologo /entry:"WinMainCRTStartup" /subsystem:windows /debug /debugtype:cv /machine:I386 /nodefaultlib:"dfconsol.lib" /pdbtype:sept
# SUBTRACT LINK32 /incremental:no /map

!ENDIF 

# Begin Target

# Name "ANESTWAVE - Win32 Release"
# Name "ANESTWAVE - Win32 Debug"
# Begin Group "Source Files"

# PROP Default_Filter "cpp;c;cxx;rc;def;r;odl;idl;hpj;bat;f90;for;f;fpp"
# Begin Source File

SOURCE=.\1GL.FOR
# End Source File
# Begin Source File

SOURCE=.\ANEST.FOR
# End Source File
# Begin Source File

SOURCE=.\ASSEMBLMN.FOR
# End Source File
# Begin Source File

SOURCE=.\ASSEMBLMNV.FOR
# End Source File
# Begin Source File

SOURCE=.\Atualiza.FOR
# End Source File
# Begin Source File

SOURCE=.\BETAEQUI.for
# End Source File
# Begin Source File

SOURCE=.\BLRMRK.FOR
# End Source File
# Begin Source File

SOURCE=.\COMP_HER.FOR
# End Source File
# Begin Source File

SOURCE=.\DEFBETA.for
# End Source File
# Begin Source File

SOURCE=.\Desviop.for
# End Source File
# Begin Source File

SOURCE=.\DNORM.for
# End Source File
# Begin Source File

SOURCE=.\Elementos.for
# End Source File
# Begin Source File

SOURCE=.\ERRF.for
# End Source File
# Begin Source File

SOURCE=.\Esforcos.FOR
# End Source File
# Begin Source File

SOURCE=.\FORCA.FOR
# End Source File
# Begin Source File

SOURCE=.\Gauss.for
# End Source File
# Begin Source File

SOURCE=.\GERACMPLX.FOR
DEP_F90_GERAC=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\GERACMPLX2.FOR
DEP_F90_GERACM=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\GERACMPLX2V.FOR
DEP_F90_GERACM=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\GERACMPLXV.FOR
DEP_F90_GERAC=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\GERAFA.FOR
DEP_F90_GERAF=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\gerasinal.for
# End Source File
# Begin Source File

SOURCE=.\HARRIS.FOR
# End Source File
# Begin Source File

SOURCE=.\HERMITE.FOR
# End Source File
# Begin Source File

SOURCE=.\Jacob.FOR
# End Source File
# Begin Source File

SOURCE=.\JONSWAP.FOR
# End Source File
# Begin Source File

SOURCE=.\KURTOSIS.FOR
# End Source File
# Begin Source File

SOURCE=.\LMOMENTS.FOR
# End Source File
# Begin Source File

SOURCE=.\media.for
# End Source File
# Begin Source File

SOURCE=.\Mkmodal.for
# End Source File
# Begin Source File

SOURCE=.\Modal.FOR
# End Source File
# Begin Source File

SOURCE=.\Mola.for
# End Source File
# Begin Source File

SOURCE=.\nataf.for
# End Source File
# Begin Source File

SOURCE=.\NEWMARK.for
# End Source File
# Begin Source File

SOURCE=.\Norigh.for
# End Source File
# Begin Source File

SOURCE=.\Nos.FOR
# End Source File
# Begin Source File

SOURCE=.\OPTIMIZE.for
# End Source File
# Begin Source File

SOURCE=.\PERFIL.FOR
# End Source File
# Begin Source File

SOURCE=.\PIERSON.FOR
# End Source File
# Begin Source File

SOURCE=.\Plotar.for
# End Source File
# Begin Source File

SOURCE=.\PNORM.for
DEP_F90_PNORM=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\Port2d.FOR
# End Source File
# Begin Source File

SOURCE=.\PrepArq.for
# End Source File
# Begin Source File

SOURCE=.\RETORNA.for
# End Source File
# Begin Source File

SOURCE=.\rice.for
# End Source File
# Begin Source File

SOURCE=.\Runge.FOR
# End Source File
# Begin Source File

SOURCE=.\Sistema.for
# End Source File
# Begin Source File

SOURCE=.\SKEWNESS.FOR
# End Source File
# Begin Source File

SOURCE=.\SOLVE.for
# End Source File
# Begin Source File

SOURCE=.\SORT.for
# End Source File
# Begin Source File

SOURCE=.\SPECTWIND.for
# End Source File
# Begin Source File

SOURCE=.\TermosTF.for
# End Source File
# Begin Source File

SOURCE=.\Trel2d.FOR
# End Source File
# Begin Source File

SOURCE=.\WFIT1.FOR
DEP_F90_WFIT1=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\WFIT2.FOR
DEP_F90_WFIT2=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\Wfit3.for
# End Source File
# Begin Source File

SOURCE=.\WFIT4.FOR
DEP_F90_WFIT4=\
	{$(INCLUDE)}"MSIMSL.mod"\
	
# End Source File
# Begin Source File

SOURCE=.\Wfit5.for
# End Source File
# Begin Source File

SOURCE=.\Wfit6.for
# End Source File
# End Group
# Begin Group "Header Files"

# PROP Default_Filter "h;hpp;hxx;hm;inl;fi;fd"
# End Group
# Begin Group "Resource Files"

# PROP Default_Filter "ico;cur;bmp;dlg;rc2;rct;bin;rgs;gif;jpg;jpeg;jpe"
# End Group
# End Target
# End Project
