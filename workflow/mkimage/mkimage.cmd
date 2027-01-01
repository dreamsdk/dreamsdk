@echo off
set APP_TITLE=DreamSDK Setup Image Builder
title %APP_TITLE%
cls

rem Initialization
set BASE_NAME=mkimage
set BASE_DIR=%~dp0
set BASE_DIR=%BASE_DIR:~0,-1%

set LOG_FILE=%BASE_DIR%\%BASE_NAME%.log
if exist %LOG_FILE% del %LOG_FILE%

call :log %APP_TITLE%
call :log

:init
rem Some temp directory and files
set TEMP_RESULT_FILE=%TEMP%\~%BASE_NAME%.tmp

rem Read Configuration
set "CONFIG_FILE=%BASE_DIR%\%BASE_NAME%.ini"
if not exist "%CONFIG_FILE%" set "CONFIG_FILE=%BASE_DIR%\%BASE_NAME%.default.ini"
if not exist "%CONFIG_FILE%" goto err_config
for /f "tokens=*" %%i in (%CONFIG_FILE%) do (
  set %%i 2> nul
  rem Sanitize configuration entry
  for /f "tokens=1 delims==" %%j in ("%%i") do (
    call :trim %%j
  )
)

rem Setup source directory
set SETUP_SOURCE_DIR=%SETUP_INPUT_DIR%\bin

rem Utilities
set MKISOFS="%DREAMSDK_HOME%\msys\1.0\bin\mkisofs.exe"
if not exist %MKISOFS% set MKISOFS="%DREAMSDK_HOME%\usr\bin\mkisofs.exe"
set CDI4DC="%DREAMSDK_HOME%\msys\1.0\bin\cdi4dc.exe"
if not exist %CDI4DC% set CDI4DC="%DREAMSDK_HOME%\usr\bin\cdi4dc.exe"
set RUNNER="%DREAMSDK_HOME%\msys\1.0\opt\dreamsdk\dreamsdk-runner.exe"
if not exist %RUNNER% set RUNNER="%DREAMSDK_HOME%\opt\dreamsdk\dreamsdk-runner.exe"

:check_input
rem Input Directory
if not exist %SETUP_INPUT_DIR% goto err_input_dir

rem Generated DreamSDK Setup
if not exist %SETUP_SOURCE_DIR% goto err_setup_not_generated

:check_output
rem Output Directory
set SETUP_OUTPUT_DIR=%BASE_DIR%\dist
if not exist %SETUP_OUTPUT_DIR% mkdir %SETUP_OUTPUT_DIR%

set DCLOAD_INPUT_DIR=%BASE_DIR%\.dcload
if not exist %DCLOAD_INPUT_DIR% mkdir %DCLOAD_INPUT_DIR%

set IMAGE_OUTPUT_DIR=%BASE_DIR%\.cd_root
if not exist %IMAGE_OUTPUT_DIR% mkdir %IMAGE_OUTPUT_DIR%

set ZIP_OUTPUT_DIR=%BASE_DIR%\.zip_root

:check_generation
set GENERATE_CDI_IMAGES=0
if "%GENERATE_DREAMCAST_TOOL_SERIAL_IMAGE%+"=="1+" set GENERATE_CDI_IMAGES=1
if "%GENERATE_DREAMCAST_TOOL_INTERNET_PROTOCOL_IMAGE%+"=="1+" set GENERATE_CDI_IMAGES=1
if not "%GENERATE_ISO_IMAGE%+"=="1+" if not "%GENERATE_ZIP_PACKAGE%+"=="1+" if not "%GENERATE_CDI_IMAGES%+"=="1+" goto err_nothing_to_generate

:check_mkisofs
rem Make ISO Image File System is needed for generating the ISO and CDI images
if not "%GENERATE_ISO_IMAGE%+"=="1+" if not "%GENERATE_CDI_IMAGES%+"=="1+" goto check_sevenzip
if not exist %MKISOFS% goto err_binary_mkisofs

:check_sevenzip
rem 7-Zip is only needed for generating the ZIP package and the CDI images
if not "%GENERATE_ZIP_PACKAGE%+"=="1+" if not "%GENERATE_CDI_IMAGES%+"=="1+" goto check_python
call :resolvebinary FUNC_RESULT SEVENZIP
if "+%FUNC_RESULT%"=="+0" goto err_binary_sevenzip

:check_cdi_tools
rem CDI4DC, Git and UPX are only needed for generating the CDI images
if not "%GENERATE_CDI_IMAGES%+"=="1+" goto check_python
if not exist %CDI4DC% goto err_binary_cdi4dc
call :resolvebinary FUNC_RESULT GIT
if "+%FUNC_RESULT%"=="+0" goto err_binary_git
call :resolvebinary FUNC_RESULT UPX32
if "+%FUNC_RESULT%"=="+0" goto err_binary_upx

:check_python
call :resolvebinary FUNC_RESULT PYTHON
if "+%FUNC_RESULT%"=="+0" goto err_binary_python
set PYTHON_VERSION_MAJOR=
set PYTHON_VERSION=
call :get_version_python PYTHON_VERSION_MAJOR PYTHON_VERSION
if not "$%PYTHON_VERSION_MAJOR%"=="$3" goto err_binary_python
set GETVER=%PYTHON% "%BASE_DIR%\data\getver.py" "%SETUP_SOURCE_DIR%\setup.exe"
set UPPER=%PYTHON% "%BASE_DIR%\data\upper.py"
set GENSORT=%PYTHON% "%BASE_DIR%\data\gensort.py"

rem Do the magic!

:start
pushd .

:prepare_disc_root
rem The disc root is used by the ISO image, the ZIP package and the CDI images
call :copy %SETUP_SOURCE_DIR% %IMAGE_OUTPUT_DIR%

:extract_versioninfo
rem Extract product information from the Setup file...
%GETVER% ProductVersion > %TEMP_RESULT_FILE%
set /p PACKAGE_RELEASE_VERSION=< %TEMP_RESULT_FILE%
 
rem Extract product name from the Setup file...
%GETVER% ProductName > %TEMP_RESULT_FILE%
set /p PACKAGE_NAME=< %TEMP_RESULT_FILE%

rem Extract company from the Setup file...
%GETVER% CompanyName > %TEMP_RESULT_FILE%
set /p PUBLISHER=< %TEMP_RESULT_FILE%

rem Extract file version from the Setup file...
%GETVER% FileVersion > %TEMP_RESULT_FILE%
set /p PACKAGE_BUILD_VERSION=< %TEMP_RESULT_FILE%

rem Getting the current timestamp
call :get_timestamp TIMESTAMP

:setting_up_parameters
rem Settings for the final images...
set SYSID=Win32
set PREPARER=%PACKAGE_NAME% Setup Generator
set APPID=%PACKAGE_NAME% %PACKAGE_RELEASE_VERSION%
call :log Building: %APPID% (%PACKAGE_BUILD_VERSION%)

rem Generate valid Volume ID
set VOLUMEID=%PACKAGE_NAME%_%PACKAGE_RELEASE_VERSION%
%RUNNER% "./data/genvolid.sh %VOLUMEID%" > %TEMP_RESULT_FILE%
set /p VOLUMEID=< %TEMP_RESULT_FILE%

rem Output files
set SETUP_OUTPUT_BASE_FILE=%PACKAGE_NAME%-%PACKAGE_RELEASE_VERSION%-Setup
set SETUP_OUTPUT_ISO_FILE=%SETUP_OUTPUT_BASE_FILE%.iso
set SETUP_OUTPUT_ISO_PATH=%SETUP_OUTPUT_DIR%\%SETUP_OUTPUT_ISO_FILE%
set SETUP_OUTPUT_ZIP_FILE=%SETUP_OUTPUT_BASE_FILE%.zip
set SETUP_OUTPUT_ZIP_PATH=%SETUP_OUTPUT_DIR%\%SETUP_OUTPUT_ZIP_FILE%
set DISC_ID_DIZ=%IMAGE_OUTPUT_DIR%\disc_id.diz

:check_iso
if not "%GENERATE_ISO_IMAGE%+"=="1+" goto check_zip
if exist %SETUP_OUTPUT_ISO_PATH% goto err_generated_iso

:check_zip
if not "%GENERATE_ZIP_PACKAGE%+"=="1+" goto make_autorun_inf
if exist %SETUP_OUTPUT_ZIP_PATH% goto err_generated_zip

:make_autorun_inf
call :generate_autorun_inf "%APPID%"

:adding_extra_files
set DREAMSDK_DOCS_INPUT_DIR=%SYSTEM_OBJECTS_INPUT_DIR%\files\common\opt\dreamsdk\docs
call :copy %DREAMSDK_DOCS_INPUT_DIR%\getstart %IMAGE_OUTPUT_DIR%\getstart
copy /B %DREAMSDK_DOCS_INPUT_DIR%\LICENSE %IMAGE_OUTPUT_DIR%\license.txt >> %LOG_FILE% 2>&1
copy /B %DOCUMENTATION_INPUT_DIR%\bin\dreamsdk.chm %IMAGE_OUTPUT_DIR%\dreamsdk.chm >> %LOG_FILE% 2>&1
echo %SETUP_OUTPUT_BASE_FILE% > %DISC_ID_DIZ%
echo Build %PACKAGE_BUILD_VERSION% (%TIMESTAMP%) >> %DISC_ID_DIZ%

:generate_zip
if not "%GENERATE_ZIP_PACKAGE%+"=="1+" goto generate_iso
call :log Generating: ZIP Package
call :generate_zip_package
if "%errorlevel%+"=="0+" goto generate_iso
goto err_generation_zip

:generate_iso
if not "%GENERATE_ISO_IMAGE%+"=="1+" goto generate_cdi_dcload_ip
call :log Generating: ISO Image
%MKISOFS% -V "%VOLUMEID%" -sysid "%SYSID%" -publisher "%PUBLISHER%" -preparer "%PREPARER%" -appid "%APPID%" -duplicates-once -joliet -rational-rock -full-iso9660-filenames -o "%SETUP_OUTPUT_ISO_PATH%" "%IMAGE_OUTPUT_DIR%" >> %LOG_FILE% 2>&1
if "%errorlevel%+"=="0+" goto generate_cdi_dcload_ip
goto err_generation_iso

:generate_cdi_dcload_ip
if "%GENERATE_DREAMCAST_TOOL_INTERNET_PROTOCOL_IMAGE%+"=="1+" (
  call :generate_cdi "Internet Protocol" dcload-ip %DREAMCAST_TOOL_INTERNET_PROTOCOL_URL%
)

:generate_cdi_dcload_serial
if "%GENERATE_DREAMCAST_TOOL_SERIAL_IMAGE%+"=="1+" (
  call :generate_cdi "Serial" dcload-serial %DREAMCAST_TOOL_SERIAL_URL%
)

:finish
call :log
call :log Done!
call :log
goto end

:end
popd
if exist "%TEMP_RESULT_FILE%" del "%TEMP_RESULT_FILE%"
pause
goto :EOF

rem ## Errors ##################################################################

:err_config
call :err The configuration file was not found.
call :log File: "%CONFIG_FILE%"
goto end

:err_input_dir
call :err The specified input directory (SETUP_INPUT_DIR) was not found.
call :log Directory: "%SETUP_INPUT_DIR%"
goto end

:err_setup_not_generated
call :err The DreamSDK Setup has not been generated. You need to generate it.
call :log Directory: "%SETUP_SOURCE_DIR%"
goto end

:err_binary_mkisofs
call :err Make ISO Image File System (mkisofs) was not found.
call :log Do you have DreamSDK installed?
call :log File: "%MKISOFS%"
goto end

:err_binary_cdi4dc
call :err CDI4DC was not found.
call :log Do you have DreamSDK installed?
call :log File: "%CDI4DC%"
goto end

:err_binary_python
call :err Python 3 was not found.
call :log File: "%PYTHON%"
goto end

:err_binary_git
call :err Git was not found.
call :log File: "%GIT%"
goto end

:err_binary_sevenzip
call :err 7-Zip was not found.
call :log File: "%SEVENZIP%"
goto end

:err_binary_upx
call :err UPX was not found.
call :log File: "%UPX32%"
goto end

:err_nothing_to_generate
call :err Nothing to generate, all the packages are disabled.
call :log File: "%CONFIG_FILE%"
goto end

:err_generation_iso
call :err Unable to generate the ISO file.
call :log File: "%SETUP_OUTPUT_ISO_FILE%"
goto end

:err_generated_iso
call :err ISO file was already generated.
call :log File: "%SETUP_OUTPUT_ISO_FILE%"
goto end

:err_generation_zip
call :err Unable to generate the ZIP file.
call :log File: "%SETUP_OUTPUT_ZIP_FILE%"
goto end

:err_generated_zip
call :err ZIP file was already generated.
call :log File: "%SETUP_OUTPUT_ZIP_FILE%"
goto end

rem ## Utilities ###############################################################

:normalizepath
rem Thanks to: https://stackoverflow.com/a/33404867
setlocal EnableDelayedExpansion
call :normalizepathsub %%%1%%
endlocal & (
	set "%1=%_normalizepathsub_absolutepath%"
)
goto :EOF
:normalizepathsub
set _normalizepathsub_absolutepath=%~f1
goto :EOF

:trim
rem Thanks to: https://stackoverflow.com/a/19686956/3726096
setlocal EnableDelayedExpansion
call :trimsub %%%1%%
endlocal & set %1=%tempvar%
goto :EOF
:trimsub
set tempvar=%*
goto :EOF

:warn
call :log WARNING: %*
goto :EOF

:err
call :log ERROR: %*
goto :EOF

:log
set tmplog=%*
if "%tmplog%"=="" goto logempty
echo %tmplog%
echo %tmplog%>> %LOG_FILE% 2>&1
goto :EOF
:logempty
echo.
echo.>> %LOG_FILE% 2>&1
goto :EOF

:get_version_python
rem Check if Python is installed and retrieve the version (incl. Major Version)
rem Usage: call :get_version_python PYTHON_VERSION_MAJOR PYTHON_VERSION
setlocal EnableDelayedExpansion
set _python_exec=%PYTHON%
set _python_installed=0
set _python_version_major=
set _python_version=
set _python_buffer_temp=pythonver.tmp
if exist %_python_exec% goto get_version_python_check
call :check_command %_python_exec% _python_installed
if "%_python_installed%"=="0" goto get_version_python_exit
:get_version_python_check
%_python_exec% --version > %_python_buffer_temp% 2>&1
set /p _cmd_raw_output=<%_python_buffer_temp%
if "%_cmd_raw_output:~0,6%"=="Python" goto get_version_python_install
:get_version_python_install
for /f "tokens=2 delims= " %%V in ('type %_python_buffer_temp%') do (
  set _python_version=%%V
)
set "_python_version_major=%_python_version:~0,1%"
:get_version_python_exit
if exist %_python_buffer_temp% del %_python_buffer_temp%
endlocal & (
	set "%~1=%_python_version_major%"
	set "%~2=%_python_version%"
)
goto :EOF

:resolvebinary
rem Resolve an external program to its absolute path, so it can be used
rem everywhere (including by the Python scripts). The variable may contain an
rem absolute/relative path (quoted or not) or a command available in the PATH.
rem Environment variables (e.g. %DREAMSDK_HOME%) are expanded.
rem On success, the variable is replaced by the quoted absolute path.
rem Usage: call :resolvebinary FUNC_RESULT <VARNAME>
setlocal EnableDelayedExpansion
set "_varname=%~2"
set "_exec=!%_varname%!"
set "_orig=!_exec!"
set "_resolved="
set _result=0
if not defined _exec goto resolvebinary_exit
set "_exec=!_exec:"=!"
call set "_exec=%_exec%"
for %%x in ("!_exec!") do (
  if exist "%%~fx" if not exist "%%~fx\" set "_resolved=%%~fx"
)
if defined _resolved goto resolvebinary_found
for %%x in ("!_exec!" "!_exec!.exe") do (
  if not defined _resolved if not "%%~$PATH:x"=="" if not exist "%%~$PATH:x\" set "_resolved=%%~$PATH:x"
)
if not defined _resolved (
  set "_exec=!_orig!"
  goto resolvebinary_exit
)
:resolvebinary_found
set _result=1
set "_exec="!_resolved!""
:resolvebinary_exit
endlocal & set "%~1=%_result%" & set "%~2=%_exec%"
goto :EOF

:check_command
rem Thanks Joey: https://superuser.com/a/175831
rem Warning: _exec should be the name of the executable to check WITH its extension (e.g., ".exe")
setlocal EnableDelayedExpansion
set _exec=%1
set _cmdfound=0
for %%x in (%_exec%) do if not [%%~$PATH:x]==[] set _cmdfound=1
if "%_cmdfound%"=="1" goto check_command_exit
rem Try with the ".exe" extension
set _exec=%_exec%.exe
for %%x in (%_exec%) do if not [%%~$PATH:x]==[] set _cmdfound=1
:check_command_exit
endlocal & set "%~2=%_cmdfound%"
goto :EOF

:git
rem Usage: call :git <target_path> <repo_dir> <repo_url>
setlocal EnableDelayedExpansion
set _git_target_path=%1
set _git_repo_dir=%2
set _git_repo_url=%3
if not exist "%_git_target_path%\%_git_repo_dir%" goto git_clone
goto git_pull
:git_clone
%GIT% -C "%_git_target_path%" clone %_git_repo_url% %_git_repo_dir% --verbose >> %LOG_FILE% 2>&1
goto git_exit
:git_pull
%GIT% -C "%_git_target_path%\%_git_repo_dir%" pull --verbose >> %LOG_FILE% 2>&1
:git_exit
endlocal
goto :EOF

:getver
set tmpgetver=(UNKNOWN)
set tmpverfile=%1.tmp
%GIT% -C "%2" describe --always > %tmpverfile%
if not exist %tmpverfile% goto getverend
setlocal EnableDelayedExpansion
set /p tmpgetver=<%tmpverfile%
set tmpgetver=%tmpgetver%
del %tmpverfile%
:getverend
endlocal & set %1=%tmpgetver%
goto :EOF

:win2unix
setlocal EnableDelayedExpansion
call :win2unixsub %%%1%%
set tmpwin2unix=%tmpwin2unix:\=/%
set tmpwin2unix=/%tmpwin2unix::=%
endlocal & set %1=%tmpwin2unix%
goto :EOF
:win2unixsub
set tmpwin2unix=%*
goto :EOF

:generate_cdi
setlocal EnableDelayedExpansion
set _name=%~1
set _codename=%2
set _giturl=%3
set _outdir=%DCLOAD_INPUT_DIR%\%_codename%
set _makefile_conf=Makefile.cfg

call :log Generating: CDI Image: Dreamcast-Tool %_name%

:generate_cdi_dcload_get_source
call :git %DCLOAD_INPUT_DIR% %_codename% %_giturl%
call :get_makefile_version _dcload_version %_outdir%\%_makefile_conf%
call :getver _version %_outdir%
set _version=%_dcload_version%-%_version%
set _radicalfn=%SETUP_OUTPUT_BASE_FILE%-%_codename%-%_version%
set _friendly_volume_label=%APPID% (%_codename%)
set _volume_label=%VOLUMEID%

:generate_cdi_check_output
set _target_file=%_radicalfn%.cdi
set _target_file_path=%SETUP_OUTPUT_DIR%\%_target_file%
if exist %_target_file_path% (
  call :err CDI file was already generated.
  call :log File: "%_target_file%"
  goto end
)

:generate_cdi_make_package
if exist "%IMAGE_OUTPUT_DIR%\dcload.zip" del "%IMAGE_OUTPUT_DIR%\dcload.zip"
%SEVENZIP% a -xr^^!.git\ -xr^^!*~ -mx9 "%IMAGE_OUTPUT_DIR%\dcload.zip" %_outdir%\* >> %LOG_FILE% 2>&1

:generate_cdi_dcload_make
set _makefile_backup=Makefile.bak
set _makefile_temp=Makefile.tmp
cd %_outdir%
if not exist %_makefile_backup% (
  %RUNNER% "sed -e ""s/#STANDALONE_BINARY/STANDALONE_BINARY/g"" %_makefile_conf%" > %_makefile_temp%
  ren %_makefile_conf% %_makefile_backup%
  move %_makefile_temp% %_makefile_conf% >> %LOG_FILE% 2>&1
)
%RUNNER% "make" >> %LOG_FILE% 2>&1

:generate_cdi_make_bootstrap
rem Some dcload flavours (e.g., dcload-ip) don't ship a pre-built IP.BIN, it
rem needs to be generated from the "make-cd" directory (this uses makeip)
if not exist %_outdir%\make-cd\IP.BIN (
  %RUNNER% "make -C make-cd IP.BIN" >> %LOG_FILE% 2>&1
)
if not exist %_outdir%\make-cd\IP.BIN (
  call :err Unable to generate the IP.BIN bootstrap file.
  call :log File: "%_outdir%\make-cd\IP.BIN"
  goto generate_cdi_exit
)

:generate_cdi_prepare_disc
call :generate_autorun_inf "%_friendly_volume_label%"
set _dctool_binary_client_file=%IMAGE_OUTPUT_DIR%\dc-tool.exe
set _dctool_binary_client_unix_file=%_dctool_binary_client_file%
copy /B %_outdir%\target-src\1st_read\1st_read.bin %IMAGE_OUTPUT_DIR% >> %LOG_FILE% 2>&1
copy /B %_outdir%\make-cd\IP.BIN %IMAGE_OUTPUT_DIR% >> %LOG_FILE% 2>&1
copy /B %_outdir%\host-src\tool\dc-tool*.exe %_dctool_binary_client_file% >> %LOG_FILE% 2>&1
call :win2unix _dctool_binary_client_unix_file
%RUNNER% "strip ""%_dctool_binary_client_unix_file%"""
%UPX32% -9 "%_dctool_binary_client_file%" >> %LOG_FILE% 2>&1
echo %_radicalfn% > %DISC_ID_DIZ%
echo Build %PACKAGE_BUILD_VERSION% >> %DISC_ID_DIZ%
%UPPER% %IMAGE_OUTPUT_DIR%

:generate_cdi_make_disc
set SORT_FILE=%BASE_DIR%\sortfile.str
%GENSORT% %IMAGE_OUTPUT_DIR% > %SORT_FILE%
call :win2unix _target_file_path
set SOURCE_DIR=%IMAGE_OUTPUT_DIR%
call :win2unix SOURCE_DIR
set BOOTSTRAP_FILE=%IMAGE_OUTPUT_DIR%\IP.BIN
call :win2unix BOOTSTRAP_FILE
call :win2unix SORT_FILE
%RUNNER% "makedisc %_target_file_path% %SOURCE_DIR% %BOOTSTRAP_FILE% %_volume_label% --data --joliet-rock %SORT_FILE%" >> %LOG_FILE% 2>&1

:generate_cdi_exit
endlocal
goto :EOF

:generate_zip_package
rem The Setup is renamed, so the slices (setup-x.bin) need to be renamed as well
setlocal EnableDelayedExpansion
set _zip_result=0
if exist "%ZIP_OUTPUT_DIR%" rmdir /s /q "%ZIP_OUTPUT_DIR%"
mkdir "%ZIP_OUTPUT_DIR%"
copy /B "%SETUP_SOURCE_DIR%\setup.exe" "%ZIP_OUTPUT_DIR%\%SETUP_OUTPUT_BASE_FILE%.exe" >> %LOG_FILE% 2>&1
for %%f in ("%SETUP_SOURCE_DIR%\setup-*.bin") do (
  set "_slice=%%~nxf"
  copy /B "%%~f" "%ZIP_OUTPUT_DIR%\%SETUP_OUTPUT_BASE_FILE%!_slice:~5!" >> %LOG_FILE% 2>&1
)
copy /B "%DOCUMENTATION_INPUT_DIR%\bin\dreamsdk.chm" "%ZIP_OUTPUT_DIR%\%PACKAGE_NAME%.chm" >> %LOG_FILE% 2>&1
copy /B "%DISC_ID_DIZ%" "%ZIP_OUTPUT_DIR%\disc_id.diz" >> %LOG_FILE% 2>&1
%SEVENZIP% a -tzip "%SETUP_OUTPUT_ZIP_PATH%" "%ZIP_OUTPUT_DIR%\*" >> %LOG_FILE% 2>&1
if not "%errorlevel%+"=="0+" set _zip_result=1
rmdir /s /q "%ZIP_OUTPUT_DIR%"
endlocal & exit /b %_zip_result%

:copy
set EXCLUDE_FILE=%BASE_DIR%\exclude.txt
echo .git\ > %EXCLUDE_FILE%
echo .svn\ >> %EXCLUDE_FILE%
xcopy %1\* %2 /exclude:%EXCLUDE_FILE% /s /i /y >> %LOG_FILE% 2>&1
if exist %EXCLUDE_FILE% del %EXCLUDE_FILE%
goto :EOF

:get_makefile_version
setlocal EnableDelayedExpansion
set _makefile=%2
set _version=
call :win2unix _makefile
%RUNNER% "./data/getmkvar.sh %_makefile% VERSION" > %TEMP_RESULT_FILE%
set /p _version=< %TEMP_RESULT_FILE%
endlocal & (
	set "%~1=%_version%"
)
goto :EOF

:generate_autorun_inf
setlocal EnableDelayedExpansion
set _label=%~1
set _autorun_inf=%IMAGE_OUTPUT_DIR%\autorun.inf
echo [autorun] > %_autorun_inf%
echo icon=setup.exe >> %_autorun_inf%
echo open=setup.exe >> %_autorun_inf%
echo label=%_label% >> %_autorun_inf%
endlocal
goto :EOF

rem Thanks to: https://stackoverflow.com/a/36410527/3726096
:get_timestamp
setlocal EnableDelayedExpansion
:: put your desired field _delimiter here.
:: for example, setting _delimiter to a hyphen will separate fields like so:
:: yyyy-MM-dd_hh-mm-ss
::
:: setting _delimiter to nothing will output like so:
:: yyyyMMdd_hhmmss
::
set _part_delimiter=%2
set _delimiter=%3

set _datestring=%date:~-4,4%%_delimiter%%date:~-7,2%%_delimiter%%date:~-10,2%
set _timestring=%TIME%
::TRIM OFF the LAST 3 characters of _timestring, which is the decimal point and hundredths of a second
set _timestring=%_timestring:~0,-3%

:: Replace colons from _timestring with _delimiter
set _timestring=%_timestring::=!_delimiter!%

:: if there is a preceeding space substitute with a zero
set _result=%_datestring%%_part_delimiter%%_timestring: =0%
endlocal & set %1=%_result%
goto :EOF
