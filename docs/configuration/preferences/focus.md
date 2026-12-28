---
title: Focus
parent: Preferences
nav_order: 8
---

## Focus

![pref3.png](../../media/pref3.png)

**Star profile**  
<u>Focus window size</u>: Sets the camera ROI size (regio of interest)
of the zoomed window for the single star and manual focus mode.  
<u>System is undersampled, accept one pixel star</u>: Normally a single
pixel star is rejected as a hot pixel. If your optical configuration
produce undersampled image with single pixel star you can check this
box. But be careful to make a [bad pixel map](../../tools/bad_pixel_map) to reject
the hot pixel.

**Focuser correction**  
If this is not already done by your focuser driver you can activate a
<u>backlash compensation</u>. But be sure to let it disabled if the
compensation is done elsewhere. Indicate the number of additional steps
to use for the compensation, this must be greater than the actual
backlash, don’t hesitate to use a large value.  
<u>IN/OUT</u> (For manual focus) Indicate the direction the focuser will
always finish to move, the best depend on your configuration. If you
configure the auto-focus this IN/OUT control is disabled and will be set
to the same as the focus move direction.  
<u>Stabilization delay after move</u>: If it take some time for the
focus position to stabilize after a move you can set a delay in seconds
to wait after every focuser movement. This is more likely of use if the
motor directly move the primary mirror of a SCT.

**Filter offset**  
For each filter you can set an offset in focuser steps that will be
applied to the focuser when you change the filter.  
The filter **exposure factor** is used for the auto-focus functions and
the [automatic sky flat](sequence#target-editor). For example if your R
filter require 2x the exposure of the L filter and the Halpha 30x set :
L=1 R=2 Ha=30  
For narrow band filter this exposure factor can be very large. In this
case you can use the option “Allow to select a brighter star for high
filter exposure factor” in the [\#auto-focus](#auto-focus) preference.

**Temperature compensation**  
Temperature compensation and automatic triggering of autofocus after a
temperature drop can be set in tab
[Sequence](#focuser-temperature-compensation)
