---
title: Simple capture
parent: Tutorial
nav_order: 5
---

# Tutorial 5. Simple capture

![capture.png](../media/capture.png)

Open the [Capture](../toolbox/capture) tab and set the required options:

- The exposure time
- The binning
- The name of the object
- The number of exposures to take
- Be sure the type is Light, other setting may let the shutter closed!

You can also choose to dither between exposures and to regularly adjust
the auto-focus.

Dither introduces a small artificial cyclic drift typically required for
CMOS sensors when imaging very faint objects. It helps to smoothen out
unequal sensitivity of the individual pixels. Leave his option off in
the beginning

Binning combines pixels if they are too small to record any details and
reduces noise. Typically you set this on 1x1 or for large sensors on
2x2.

If you have a [filter](../toolbox/filters) wheel you can specifiy the filter to
use.

You can specify the [frame](../toolbox/frame) dimensions if you don’t want to use
the full sensor surface.

If you have a rotator the green/red light indicate if it is
[calibrated](../menu/image#resolve-and-sync-the-rotator) or not. Then
you can set the rotation angle.

And if you can control the [CCD temperature](../toolbox/ccd_temperature) enter the
desired value in Setpoint, and click the Set button.

When all settings are correct click on the START button to start
capturing.

The telescope box will indicate the telescope position, the park and
tracking status and the remaining time to reach the
[meridian](../configuration/preferences/meridian).

------------------------------------------------------------------------


The [status bar](../toolbox/status_bar) shows the image number (count) in progress
and the remaining exposure time

![status_exp.png](../media/status_exp.png)

After each exposure is finished, the image is shown and the file is
saved according the settings. A message in the status bar indicates the
last saved file

![status_save.png](../media/status_save.png)

it will continue for the number of exposures (=count) set.

After finishing you could change the filter and start the next series.
Or automate it fully using a sequence.

------------------------------------------------------------------------

[Next tutorial \>\>](plate_solving)
