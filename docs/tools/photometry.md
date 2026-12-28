---
title: Photometry
parent: Tools
nav_order: 17
---

# Photometry

You can open the photometry window by a right click on a star and select
Photometry in the [popup menu](../menu/display).

This tool is intended as a quick way to get a magnitude estimate for a
star in an image you just take with your camera.  
**It must not be used for any precision measurement**.

![photometry.png](../media/photometry.png)

The first time you open this window it need to be calibrated for your
setup. Select a star in the image with a know magnitude, type this
magnitude in the box at the bottom right, and click the button **Set
magnitude**.  
You need to repeat this operation every time the image is modified,
changing gain, using another telescope, camera or filter. Only exposure
time change is acceptable.

The magnitude computation take account for change in the exposure time
and airmass. Both of this information must be present in the image FITS
header, otherwise only the calibration magnitude is used. The first rows
at the top of the window show this status.

The measurement include:

- The star X/Y pixel position in the image
- The maximum pixel intensity, in ADU, found in the measurement box
- The sky background level around the star and it’s standard deviation
- The total flux of the star, in ADU, background subtracted
- The signal to noise ratio of the measurement and how this affect the
  magnitude measurement
- The computed star magnitude
