---
title: Finder camera
parent: Toolbox
nav_order: 16
---

# Finder camera

This tool is to manage the finder camera, it is visible only when a
[device is defined](../configuration/devices_setup#finder-camera) and selected in the
[Slewing preferences](../configuration/preferences/slewing).


![tool_finder.png](../media/tool_finder.png)

You can adjust the exposure parameters, gain, offset, cooling and
binning.  
To improve the star detection in the image it is possible to load a
**Dark** or to apply a **Noise filter**.  
The histogram display is to adjust the preview image. It work the same
as the [visualisation](visualisation) tool.  
The target position is automatically adjusted when the binning change.

It is possible to start a preview loop to adjust the focus and exposure
for the camera. Be careful to not let this loop active when using the
same camera for autoguiding.  
When the option is checked it is possible to save every images from this
camera.

To help to identify targets in the field the right click menu allow to
plate solve and annotate the image,

To work more precisely to center a target in the main instrument it need
to be calibrated for the offset between the finder and main
instrument.  
You can enter manually the X,Y position of the main instrument in pixels
or use the **Click on image to set** button.

------------------------------------------------------------------------

But for the maximal precision it is recommended to use the Finder
Calibration tool.  
Start by pointing the main instrument at an easy to find target, for
example a bright star. Be sure it centered at the exact location you
want, for example on the spectrograph slit. Note the J2000 coordinates
of this star.  
Click the button **Calibration measurement**.  
![finder_calibration.png](../media/finder_calibration.png)

Enter the J2000 coordinates you note before, really the coordinate of
the star, never use telescope coordinates here. You can past them from
the clipboard, or plate solve the main camera image if this is possible.

Click the button **OK**, it take an image, plate solve, and compute the
offset automatically.

The result is a green cross indicating the center position of the main
instrument.

![finder_image.png](../media/finder_image.png)

It is possible the cross do not show if the offset is larger than the
finder image size. This not affect the precision if not too wrong but
you may want to adjust the finder mechanical pointing to reduce the
offset.

You are now ready to point any target in the main instrument from a
sequence or using the [mount Goto tool](telescope_mount).
