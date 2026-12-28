---
title: Preview
parent: Preferences
nav_order: 5
---

## Preview

![pref9.png](../../media/pref9.png)

This settings affect only the preview, the FITS files are
always recorded in RAW format.

**Color preview**  
If you use a color camera you can **debayer** the preview image by
checking the corresponding box and selecting the color pattern for your
sensor. The **Automatic** option use the value set by the camera driver
of the DSLR raw file. If this not work try the other option in the list.
You can also do some color balance with the cursors on the right. For
DSLR raw files you can select to use the color balance set in the file.
By default the background color is neutralized, this can be disabled if
the image do not contain a classic sky background.  
When using a slit spectrograph it is possible to **colorize the spectra
image** using the wavelength FITS keyword. This also colorize the
[spectra profile](../../toolbox/star_profile#spectrum-profile).

**Filter strength** The noise filter strength in a 1 to 6 range. The
higher remove more noise but also some fine details. The filter is
applied to the autofocus images and manually using the right click menu.

**Image clipping**  
The image **clipping indicator** level. You can set the low and high
threshold in ADU for this indicator.

**Bad pixel map**  
The **bad pixel map** prevent the auto-focus function to lock on a hot
pixel.  
Select the threshold for detection of hot pixels for the
[bad pixel map](../../tools/bad_pixel_map).

**Image cursor**  
Select the type and size of mouse cursor you want over the image
display.

**Additional crosshair circle**  
Draw additional circle of specified diameter in orange color with the
crosshair display.

**Video**  
Check the box to show the Video tab if available for your camera.  
Select the preview rate for the **video**. [Video](../../toolbox/video) require a
suitable camera and is available only with INDI devices.
