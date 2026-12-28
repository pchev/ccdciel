---
title: Automated sequence
parent: Tutorial
nav_order: 7
---

# Tutorial 7. Automated sequence

A [sequence](../toolbox/sequence) allows you to fully automate the imaging. At the
sequence tab you can specify all the steps required for unattended
operation.  
This sequence example will first image the objects M13 and M92, then
wait for dawn to take some sky flat.

![tool_sequence.png](../media/tool_sequence.png)

Attached to the M13 and M92 objects is the same LRGB-4H plan specifying
24 images using a luminance filter (L), 8 images using a red filter (R)
and finally 8 images using a blue filter (B). All images with an
exposure of 300 seconds and the total duration of the plan is around 4
hours.  
After that it wait for the dawn to take a series of sky flat.

When all is finished it can park the telescope and warm the camera or
run other script to close the dome and power off the observatory.

Running this sequence should keep the equipment unattended busy for
around 8 hours.

The current implementation support only sequential processing of the
targets, with options for repeating or skipping some target.

To take full advantage of this automation you need to configure and test
individually:

- all the previous [tutorial pages](the_program_screen)
- the [global sequence](../configuration/preferences/sequence) options
- the [camera](../configuration/preferences/camera) options
- the [astrometry resolver](../configuration/preferences/astrometry) for plate solving
  and the [slewing](../configuration/preferences/slewing) options
- the [focuser](../configuration/preferences/focus) and
  [autofocus](../configuration/preferences/autofocus) options and
  [calibration](../tools/focuser_calibration)
- the [rotator](../toolbox/rotator) connection and calibration.
- the [autoguider](../configuration/preferences/autoguiding) connection and
  preferences
- the [planetarium](../configuration/preferences/planetarium) connection to
  help to set the object coordinates
- the [automated meridian flip](../configuration/preferences/meridian) options
- the [flat automatic exposure](../configuration/preferences/flat) options
- the [weather station](../configuration/preferences/weather_station) options
- the [safety monitor](../configuration/preferences/safety_monitor) options

**And most important you must be sure your telescope mount and all the
equipment include a way to protect themselves against an unwanted
operation. This include hardware slew and tracking limit on the mount.**

You can read more on how to edit a sequence in the specific
[sequence](../toolbox/sequence) page.

[Next tutorial \>\>](video_tutorial)
