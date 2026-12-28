---
title: Capture Tool
parent: Toolbox
nav_order: 15
---

# Capture Tool

This tool is to take a series of exposures.

![tool_capture.png](../media/tool_capture.png)

At the top is a reminder of the current camera gain settings, click on
this text to directly open the [camera preference](../configuration/preferences/camera)
to modify them.

Set the **Exposure time** and the **Binning** to use. Also the camera
lens **F-Stop** when using a supported INDI DSLR.

If you activate the “stacking option” in the
[preferences](../configuration/preferences/camera) you also see a **Stacking count**
value. This is the number of exposure it accumulate to save in a single
file.

Enter an **Object name**. The object name will be used for the file name
and stored in the FITS header at keyword OBJECT.

Set the **Count** number of consecutive exposures to be taken. If the
filename use a sequence number the **Overwrite** option is visible, when
checked it restart the sequence at 1, overwriting any file with the same
name.

Select the **Type of frame**: Light for sky exposure. Bias, Dark, Flat
for the calibration. This selection will be used for the folder name and
stored in the FITS header at keyword IMAGETYP. If your camera has a
shutter, it will be closed for Bias and Dark.  
When BIAS is selected the exposure time selection is disabled and
exposure time is set to zero.

If **Dithering** is required, put a checkmark and enter the image
interval. Dithering requires the autoguider to be connected,
[configured](../configuration/preferences/autoguiding) and guiding from the
[Autoguider](autoguider) tool before you start capturing.

if **Autofocus** is required, put a checkmark to the option you want. It
is possible to refocus after a given number of image, after a
temperature change, or after a HFD change.  
Autofocus must have been configured in
[auto-focus](../configuration/preferences/autofocus) and [V curve
learning](focuser#v-curve-learning) should have been run and result
saved. For autofocus the telescope will automatically slew to a database
star of configured magnitude. The slew to and return will only work
accurately if you have configured the [plate
solver](../configuration/preferences/astrometry) and [slewing](../configuration/preferences/slewing) options.

The **Script** to use with this capture. When selected this show the
additional options for when to execute it.

- **at start of the series** will be executed when the Start button is
  clicked, parameter is -1
- **before each exposure** will be executed just before to start the
  exposure, parameter is 0,exptime,stackcount,current frame,total
  frames.
- **after an image is saved** will be executed after each image,
  parameter is 1.
- **at end of the series** will be executed after all the images are
  taken, parameter is 2 for normal end or 3 for abnormal.

An [example
script](https://github.com/pchev/ccdciel/blob/master/scripts/examples/test_capture.script){:target="_blank"}
that show how to read the parameters is available.

Click the **Start** button to begin the exposure series. The same button
can be used to interrupt the series when it is running. If supported by
the camera driver you can press the Shift key and click the stop button
to save the partially exposed image.  
The remaining time is displayed next to the button.
