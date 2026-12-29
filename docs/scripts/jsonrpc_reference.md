---
title: Script reference
parent: Scripts 
nav_order: 4
---

# Script reference

This page contain reference for the Python interface.

## Python scripts

The JSON-RPC method are the basis for the Python scripts, both internal
(launched from CCDciel) or external (launched from a terminal or another
application).  
A Python function **ccdciel** is provided to simplify the use. The
host,port parameters can be use to send the command to another instance
of CCDciel.  
The syntax is:

    jsonresult = ccdciel(method)
    jsonresult = ccdciel(method,parameter)
    jsonresult = ccdciel(method,parameter,host,port)

For example:

    from ccdciel import ccdciel
    ra = ccdciel('TelescopeRA')['result']

A failed method return \[‘error’\] instead of \[‘result’\], other
command can return \[‘status’\] with a value of ‘OK!’ or ‘Failed!’.  
To simplify the testing of this condition you can use the function
**ccdcielex** that raise an exception if anything fail. This way you are
sure to get the result you want if the except: block is not executed.

    from ccdciel import ccdcielex
    try:
       jsonresult = ccdcielex(method)
    except Exception as e:
      print('error '+e.message)         

This is the preferred method that is used in newly created script.

To make Python to find this function in external script you must specify
the environment variable PYTHONPATH, this is not necessary when running
the script from CCDciel:

    set PYTHONPATH=C:\\Program Files\\CCDciel\\scripts
    export PYTHONPATH=/usr/share/ccdciel/scripts

Use the standard Python functions ( argv, getopt, argparse) to retrieve
the script parameters. For example:

    print ('Argument List:', str(sys.argv))

## JSON-RPC method

The program accept JSON-RPC 2.0 request on the port 3277 using both
direct socket or HTTP POST.  
This can be used directly from script or program written in any language
to interface with CCDciel.  
But only Python is supported for internal script.

For HTTP POST set your JSON-RPC procedure to use the following URL:

    http://localhost:3277/jsonrpc

## Methods that return a value

From Python: result_value = ccdcielex(‘method_name’)\[‘result’\]  
For JSON-RPC: {“jsonrpc”: “2.0”, “method”: “method_name”, “id”:1},
response: {“jsonrpc”: “2.0”, “result”: result_value, “id”: 1}  
Method name is not case sensitive.

| Method name | Result type | Result value |
|----|----|----|
| CCDciel_Version | array | \[main version, short revision, full revision\] |
| Devices | array | The driver and connection type for each defined device |
| Devices_connected | bool | True if all the devices are connected |
| Camera_connected | bool | True if the camera is connected |
| Camera_getframe | integer | Camera frame \[x,y,width,heigth\] |
| Camera_GetGain | integer | Get the camera Gain |
| Camera_GetOffset | integer | Get the camera Offset |
| CcdTemp | double | The current CCD temperature |
| Preview_getexposure | double | Get the preview exposure time |
| Preview_getbinning | string | Get the preview binning |
| Preview_running | bool | True if the preview is running |
| Preview_loop_running | bool | True if the preview is in loop |
| Capture_getexposure | double | Get the capture exposure |
| Capture_getbinning | string | Get the capture binning |
| Capture_getobjectname | string | Get the capture object name |
| Capture_getcount | integer | Get the capture image count |
| Capture_getframetype | string | Get the capture frame type |
| Capture_getdither | integer | Get the capture Dither count |
| Capture_running | bool | True if a capture is running |
| Capture_getLastfilename | string | The full path name of the last saved file |
| Sequence_getCurrentDirectory | string | The directory where files from a sequence will be saved, but only for fields that not depend on individual image setting |
| Sequence_TargetInformation | list | A list object,plan,ra,dec,magnitude for the currently running target |
| CurrentHeader | key,value list | The FITS header of the currently displayed file |
| Telescope_connected | bool | True if the telescope is connected |
| Telescope_eqmod | bool | True if the telescope use the EqMod driver |
| Telescope_parked | bool | True if the telescope is parked |
| Telescope_tracking | bool | True if the telescope is tracking |
| Telescope_trackingrate | string | SIDEREAL, LUNAR, SOLAR, CUSTOM |
| Telescope_PierSide | string | pierEast, pierWest, pierUnknown, pierNotImplemented |
| Telescope_slewing | bool | True if the telescope is slewing |
| Dome_Connected | bool | True if the dome is connected |
| Dome_Parked | bool | True if the dome is parked |
| Dome_Opened | bool | True if the dome shutter is opened |
| Dome_Slaved | bool | True if the dome is slaved with the telescope |
| Astrometry_Goto_Running | bool | True if the telescope is slewing using astrometry |
| Astrometry_Goto_Result | bool | True if the last astrometry goto is successful |
| Slewing_GetAvoidBrightstar | bool | True if set to slew with an offset for spectroscopy |
| Slewing_GetBrightstarMagnitude | integer | The star magnitude that trigger the slew with offset |
| Slewing_GetBrightstarOffset | integer | The initial slew offset in arc-minutes |
| TelescopeRA | double | The telescope position right ascension |
| TelescopeDE | double | The telescope position declination |
| Wheel_connected | bool | True if the filter wheel is connected |
| Wheel_GetfiltersName | array | The name of the filters in the wheel |
| Focuser_connected | bool | True if the focuser is connected |
| FocuserPosition | int | The focuser absolute position |
| Rotator_connected | bool | True if the rotator is connected |
| Rotator_Angle | float | The rotator current angle |
| CoverStatus | string | The status of the telescope cover |
| CalibratorStatus | string | The status of the flat calibrator |
| CalibratorBrightness | int | The brightness of the calibrator |
| Autoguider_connected | bool | True if the auto-guider is connected |
| Autoguider_running | bool | True if the auto-guider is running |
| Autoguider_guiding | bool | True if the auto-guider is guiding |
| Autoguider_Getlockposition | x,y | The current guide lock position |
| Internalguider_Busy | boolean | True when the guider camera is active (looping, calibrating, guiding, in pause |
| Internalguider_GetGuideExposure | double | The guider exposure time |
| Internalguider_GetExposuredelay | integer | The delay in seconds between guider exposure |
| Internalguider_GetAgressivityRA | integer | \[gain,hysteresis\] in RA |
| Internalguider_GetAgressivityDEC | integer | \[gain,hysteresis\] in DEC |
| Internalguider_GetSpectrofunction | bool | The value of “Activate spectroscopy function” |
| Internalguider_GetSpectroStrategy | string | The current spectro guiding strategy: ‘SingleStar’, ‘SingleOffset’, ‘SingleAstrometry’, ‘SingleMulti’, ‘MultiStar’ |
| Internalguider_GetSpectroAstrometryExposure | double | The exposure time for the astrometry |
| Internalguider_GetSpectroSlitname | string | The selected slit name in the list of slit offset |
| Internalguider_GetSpectroGuidestaroffset | double, double | The X,Y guide star offset relative to the target |
| Internalguider_GetSpectroMultistaroffset | double, double | The current multi-star guide offset |
| Internalguider_GetSpectroRotateParallactic | bool | True if automated rotation of the slit to the parallactic angle is activated |
| Planetarium_connected | bool | True if the planetarium is connected |
| TimeNow | string | The current local time on the computer running CCDciel |
| SiderealTime | double | The current local sidereal time in hour |
| Obs_latitude | double | The observer latitude |
| Obs_longitude | double | The observer longitude |
| Obs_elevation | double | The observer elevation |
| HostOS | string | The operating system on the computer running CCDciel |
| DirectorySeparator | string | The directory separator symbol on the computer running CCDciel |
| AppDir | string | The directory where the program is installed |
| TmpDir | string | The directory for temporary files |
| CaptureDir | string | The directory to save the images from capture sequence |

------------------------------------------------------------------------

## Methods that invoke a command without parameter

From Python: ccdcielex(‘method_name’)  
For JSON-RPC: {“jsonrpc”: “2.0”, “method”: “method_name”, “id”:1},
response: {“jsonrpc”: “2.0”, “result”:{“status”: “OK!”}, “id”: 1}  
Status can be “OK!” if the command is successful, or “Failed!” if not.
In this later case it can contain information about why it fail.  
Method name is not case sensitive.

| Method name | Function |
|----|----|
| Camera_Resetframe | Reset the camera full frame ROI |
| Preview_single | Start a single preview |
| Preview_loop | Start a preview loop |
| Preview_waitloop | Wait until the user stop the preview loop |
| Preview_stop | Stop any in progress preview or preview loop |
| Capture_start | Start a capture |
| Capture_stop | Stop a capture |
| Sequence_stop | Stop the sequence |
| Finder_Stoploop | Stop the finder loop |
| Telescope_track | Start telescope tracking |
| Telescope_abortmotion | Stop any telescope movement |
| Eqmod_clearpoints | Clear EqMod alignment data |
| Eqmod_clearsyncdelta | Clear Eqmod sync delta |
| Eqmod_stdsync | Set Eqmod in Standard sync mode |
| Eqmod_appendsync | Set Eqmod in Add point on sync mode |
| Wheel_getfilter | Get the current filter number in the wheel |
| Spectro_Rotate_Parallactic | Rotate the slit for the parallactic angle at the current mount position |
| Cover_open | Open the telescope cover |
| Cover_close | Close the telescope cover |
| Calibrator_light_off | Turn flat calibrator light off |
| Autofocus | Run auto-focus at the current position, same as the Autofocus button |
| AutomaticAutofocus | Run auto-focus, same as invoked from a sequence, will eventually move to a bright star |
| Astrometry_solve | Plate solve the current image |
| Astrometry_sync | Plate solve the current image and sync the telescope |
| Astrometry_slew_image_center | Plate solve the current image and slew the telescope |
| Astrometry_plot_dso | Plate solve the current image and annotate DSO |
| Astrometry_plot_hyperleda | Plate solve the current image and annotate DSO using the hyperleda catalog |
| Autoguider_connect | Connect to the autoguider software |
| Autoguider_calibrate | Force a new calibration of the autoguider and start guiding |
| Autoguider_startguiding | Start to guide |
| Autoguider_stopguiding | Stop guiding |
| Autoguider_pause | Pause guiding |
| Autoguider_unpause | Restart after pause |
| Autoguider_dither | Dither now |
| Autoguider_shutdown | Close the autoguider program |
| Internalguider_ClearSpectroTargetRaDec | Clear the target ra,dec, for spectro guiding |
| Internalguider_ClearSpectroGuideStarRaDec | Clear the guide star ra,dec, for spectro guiding |
| Planetarium_connect | Connect the planetarium software |
| Planetarium_showimage | Plate solve the current image and show in planetarium |
| Planetarium_shutdown | Close the planetarium software |
| Program_shutdown | Close CCDciel |
| Clear_reference_image | Remove the reference image |
| CustomHeader_clear | Delete all the custom header keywords |

  

## Methods that invoke a command with parameter

From Python: ccdcielex(‘method_name’,param1) or
ccdcielex(‘method_name’,\[param1,param2\])  
For JSON-RPC: {“jsonrpc”: “2.0”, “method”: “method_name”, “params”:
\[params\], “id”:1}, response: {“jsonrpc”: “2.0”, “result”:{“status”:
“OK!”}, “id”: 1}  
Status can be “OK!” if the command is successful, or “Failed!” if not.
In this later case it can contain information about why it fail.  
Method name is not case sensitive.

| Method name | Parameter | Function |
|----|----|----|
| Devices_connection | True / False | Connect or disconnect the devices, if a second parameter is present it affect only this device, this can be: camera, guidecamera, findercamera, filterwheel, focuser, rotator, mount, dome, switch, covercalibrator, watchdog, weatherstation, safetymonitor |
| Ccd_settemperature | temp | Set the CCD temperature |
| Camera_Setframe | \[x,y,width,height\] | Set the camera frame size (ROI) |
| Camera_SetGain | gain | Set the camera Gain |
| Camera_SetOffset | offset | Set the camera Offset |
| Preview_setexposure | exp | Set the preview exposure time |
| Preview_setbinning | bin | Set the preview binning |
| Capture_setexposure | exp | Set the capture exposure |
| Capture_setbinning | bin | Set the capture binning |
| Capture_setobjectname | name | Set the capture object name |
| Capture_setcount | count | Set the capture image count |
| Capture_setframetype | Light/Bias/Dark/Flat | Set the capture frame type |
| Capture_setdither | count | Set the capture Dither count |
| Set_FinderTargetXY | x,y | Set the position of the target in the finder image |
| Finder_Capture_Path | string | Set the path to save the finder images, use a null to reset the default |
| Finder_Saveimage | ON/OFF | Activate the saving of finder image when looping |
| Finder_Startloop | exposure time | Start the finder loop with the given exposure time |
| Finder_Snapshot | exposure time, filename, count | Take a series of finder camera snapshot |
| Sequence_start | sequence | Load and start the sequence |
| Telescope_settrackingrate | rate | rate = SIDEREAL,LUNAR,SOLAR |
| Astrometry_Goto_Async | \[RA, DEC\] | Slew to specified coordinates, use astrometry correction, return immediately |
| Slewing_SetAvoidBrightstar | bool | True to slew with an offset for spectroscopy |
| Slewing_SetBrightstarMagnitude | integer | The star magnitude that trigger the slew with offset |
| Slewing_SetBrightstarOffset | integer | The initial slew offset in arc-minutes |
| Telescope_slew | \[RA, DEC\] | Slew to specified coordinates, do not return until the slew is complete |
| Telescope_slewasync | \[RA, DEC\] | Slew to specified coordinates, return immediately |
| Telescope_sync | \[RA, DEC\] | Sync to specified coordinates |
| Telescope_park | True / False | Park or unpark the telescope |
| Dome_Park | True / False | Park or unpark the dome |
| Dome_Shutter | True / False | Open or close the dome shutter |
| Dome_Slave | True / False | Slave the dome with the telescope |
| Autoguider_SetSettleTolerance | px,min,timeout | Set the settle tolerance in PHD2 or Internal guider |
| Autoguider_Setlockposition | x,y | Set immediately the new guide lock position in PHD2 or Internal guider |
| Autoguider_Storelockposition | x,y | Store the guide lock position for the next time guiding is started |
| Internalguider_Save_FITS_File | filename | Save the current guider image to file |
| Internalguider_Snapshot | exposure time, filename, count | Take a series of guide camera snapshot, guiding must be stopped before to use this command |
| Internalguider_SetGuideExposure | double | Set the guider exposure time |
| Internalguider_SetExposuredelay | integer | Set the delay in seconds between guider exposure |
| Internalguider_SetAgressivityRA | integer | Set the \[gain,hysteresis\] in RA |
| Internalguider_SetAgressivityDEC | integer | Set the \[gain,hysteresis\] in DEC |
| Internalguider_SetSpectrofunction | bool | Set the value of “Activate spectroscopy function” |
| Internalguider_SetSpectroStrategy | string | Set the spectro guiding strategy, one of: ‘SingleStar’, ‘SingleOffset’, ‘SingleAstrometry’, ‘SingleMulti’, ‘MultiStar’ |
| Internalguider_SetSpectroAstrometryExposure | double | Set the exposure time for the astrometry |
| Internalguider_SetSpectroSlitname | string | Select this slit name in list to set the slit offset |
| Internalguider_SetSpectroGuidestarRaDec | double, double | Set the guide star RA,DEC, offset is computed from target RA,DEC |
| Internalguider_SetSpectroGuidestaroffset | double, double | Set the X,Y guide star offset relative to the target |
| Internalguider_SetSpectroMultistaroffset | double, double | Set the X,Y multi-star guide offset |
| Internalguider_SetSpectroRotateParallactic | bool | Set the automated rotation of the slit to the parallactic angle |
| Wheel_setfilter | number | Set the filter number in the wheel |
| Focuser_setposition | number | Set the focuser absolute position |
| SetFocusXY | X,Y | Select the star at position X,Y for focus operation |
| SetFocusXYhfd | X,Y | Select the star at position X,Y for focus operation, return the HFD of the selected star |
| Rotator_Sync | angle | Sync the rotator with the angle in degree |
| Rotator_Goto | angle | Rotator Goto at the angle in degree |
| Get_Switch | nickname, switchname | Return the current value for the switch |
| Set_Switch | nickname, switchname, value | Set the value of the switch |
| Calibrator_light_on | brightness | Light the flat calibrator at the specified brightness |
| Planetarium_showimage_fov | FOV \[degree\] | Plate solve the current image and show in planetarium using the specified field of view |
| J2000_to_Apparent | \[RA, DEC\] | Convert J2000 ra,dec to apparent. RA in hours, DEC in degree |
| Apparent_to_J2000 | \[RA, DEC\] | Convert apparent ra,dec to J2000. RA in hours, DEC in degree |
| Eq2hz | \[RA, DEC\] | From apparent ra,dec, return alt,az coordinates. RA in hours, all other angle in degree |
| Hz2eq | \[AZ, ALT\] | From az,alt, return apparent ra,dec coordinates. RA in hours, all other angle in degree |
| Save_fits_file | filename | Save the FITS file |
| Open_fits_file | filename | Open the FITS file |
| Open_reference_image | filename | Load a reference image |
| LogMsg | text | Print text in CCDciel log |
| CustomHeader_add | \[key,value\] | Add a new custom header keyword with value. Replace the value if the key already exist |
| CustomHeader_del | key | Delete all the occurrence of this custom header keyword |
| CustomHeader | key | Return the value for this keyword |
| Script_Run | \[scriptname, params, params, …\] | Run another script and return immediately with the process number |
| Script_Running | process_number | Return True if the script identified by process_number is running |
| Script_Stop | process_number | Stop the execution of the script identified by process_number |
| Pause | duration | Pause the script for the specified duration in seconds, show the dialog to continue immediately or cancel |
| Wait_Time | time HH:MM:SS | Wait the specified time, show the dialog to continue immediately or cancel |

------------------------------------------------------------------------

## Specific status method

This method return a global program status with the same information as
the [Status web page](ccdciel_status).

| method | status |
|----|----|
| params | devices planetarium autoguider safety weather dome mount camera wheel rotator focuser sequence capture log |

The params field allow to filter the information send by the program.  
When the params field is not specified the response include all the
information.

Example:

    $ telnet localhost 3277
    Connected to localhost.
    {"jsonrpc": "2.0", "method": "status", "params": ["camera","focuser"], "id": 2}

    {"jsonrpc": "2.0", "result":{"camera": {"connected": true, "binning": "1x1", 
    "frame": "0/0/1280/1024", "cooler": false, "temperature": 0.0}, 
    "focuser": {"connected": true, "position": 37200, "temperature": 0.0, 
    "focusermessage": "AutoFocus successful; 15:03:52 HFD=4.2"}}, "id": 2}

There is three way to get the status information:

    *The [[ccdciel_status|status web page]].
    *The [[server#simple_socket_command|Simple socket command]].
    *This [[jsonrpc_reference|JSON-RPC status method]].
