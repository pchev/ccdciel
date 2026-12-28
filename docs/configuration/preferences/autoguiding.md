---
title: Auto-guiding
parent: Preferences
nav_order: 13
---

## Auto-guiding

**Software selection** Select your autoguiding software, this can be the
[Internal guider](../../toolbox/internal_guider), [PHD2](https://openphdguiding.org/){:target="_blank"},
or only dithering using mount command.

**Internal guiders**  
![pref7.png](../../media/pref7.png)

Setup the guide camera to use in the [devices
setup](../devices_setup#guide-camera).

**Dithering**  
Set the options for dithering between the exposure, the number of pixels
(in the guide camera) and if you want to dither only in RA (if you have
a lot of DEC backlash).

**Settle tolerance**  
The settle tolerance define how we consider the autoguiding as good
after a dither operation or after it start.  
It must stay within the number of pixel for Min.time. But we wait for
the maximum of Timeout if this is not possible.

All the other internal guider specific settings are in the
[Internal Guider](../../toolbox/internal_guider) tab.

------------------------------------------------------------------------


**PHD2 options**  

![pref7-phd.png](../../media/pref7-phd.png)

For **PHD2** you need to set the network name of the computer running
PHD2 and the port number.  
Check if you want to **start PHD2** if it is not running when
connecting. Indicate the command to start PHD2, the default value
correspond to the default PHD2 installation on the current platform.

Define the **Dithering** and **Settle tolerance** options that have the
same meaning as above.  
Set also the maximum time to wait if a new calibration is required.

If the option **Dither while downloading from the camera** is checked
the dithering will start as soon the previous main camera exposure is
complete, making profit of the image download time to advance on the
dither.

**Spectroscopy**  
This set the guide lock position for use with a reflective slit
spectrograph.

**Star lost recovery**  
In the case the guide star is lost we can **cancel and restart the
current exposure** after a number of guide step without star. This is
for the case we know the current exposure will be lost anyway so there
is no need to loss more time by completing this exposure.

Then if the star is not recovered after a given time we can try to
**restart the guiding**. This is useful if the star as moved just out of
the search area. But this can also make the sequence to continue with an
unacceptable offset, this can be avoided by checking for [target
drift](sequence). A value of zero disable this function.  
Finally we can **abort the current sequence** after some time. Useful if
the target is behind tree or cloud, maybe the next target is at a better
position.

**Guiding drift control**  
If the current guide position drift by more than the configured value a
message is show in the log and eventually **the current exposure is
canceled and restarted**. We can wait for the delay to let the guiding
to recover before to restart the exposure.  
The current sequence target can be aborted if it still drift after a
number of consecutive restart.

------------------------------------------------------------------------

**Dither only options**  
With this option no auto-guiding is done but the program can initiate
dithering between the exposure.

![pref_dither.png](../../media/pref_dither.png)

Here you set the mean duration of the dithering guide pulse send to the
mount. This duration depend on the imaging scale and the mount guide
rate. An additional wait time can be configured to let the mount
stabilize after the dithering.
