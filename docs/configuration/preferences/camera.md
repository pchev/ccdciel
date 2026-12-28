---
title: Camera
parent: Preferences
nav_order: 4 
---

## Camera

![pref12.png](../../media/pref12.png)

**Sensor temperature**  
Configure how you prefer to cool down and warm up you CCD sensor.  
Consult your camera documentation to know if you need to limit the
temperature change.  
In this case check “Limit temperature change” and indicate the maximum
rate in degree per minute.  
Check the corresponding box if you want your camera to start cooling as
soon it is connect to the program and indicate the target temperature
you want.

**Sensor properties**  
Enter the camera pixel size and maximum ADU, or if applicable for your
driver, check the box to get it automatically.  
The maximum ADU is used to avoid saturated stars during autofocus and
photometry.  
The pixel size is required to speedup the astrometry solving by
estimating the image scale.

The camera **Gain** and **Offset** to use for the image capture and
other operations.

**Predefined ROI**  
Manage a list of subframe size and position that can be quickly selected
from the [frame tool](../../toolbox/frame)


**Short exposure stacking**  
Check **Show stacking option for Preview/Capture/Sequence** if you want
to use this options. You can let it disabled to not risk an unwanted use
during the imaging session.

- **Star alignment** align the frames on a reference star. Use it for
  EAA along with the dark, BPM and debayer option. No further
  pre-preprocessing is possible when any of this option is used.
- **Rotation** correct the alignment for field rotation. This require
  the [astrometry](astrometry) to be configured.
- **Apply Dark and BPM** apply the setting from File -\>
  [Dark frame](../../tools/dark_frame) and file -\> [bad pixel map](../../tools/bad_pixel_map).
- **Apply Flat** apply the setting from File -\>
  [Flat frame](../../tools/flat_frame).
- **Debayer** the image using the
  [preview](preview) setting.
- **Floating point file** using 32bit FITS file. This ensure the maximum
  of precision and prevent data overflow. Be careful how to use this
  kind of image with your processing software.
- **Add images** or **Mean of images** is the operation used to stack
  the images.
- **Save individual images before stacking** in a specific folder named
  with the object name and the time the stacking start.

**Spectroscopy options**  
When using a color camera to acquire spectra images it can be good to
check this option **Monochrome 2x2 binning** to record a B/W image
instead. This make the further processing more easy.  
Each B/W pixel is the sum of the blue and red with the mean of the two
green pixels.

**Readout modes**  
If your camera support different readout modes you can activate the
**use of specific readout mode for different actions**.  
Then select which one to use for the different operations. Normally you
want the select the best quality mode for Capture and a fast mode for
the other.  
With INDI DSLR this is a combination of the CAPTURE_FORMAT and
TRANSFER_FORMAT property to select from RAW, FITS, or different JPEG
quality.
