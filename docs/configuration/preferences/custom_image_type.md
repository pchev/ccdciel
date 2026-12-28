---
title: Custom image type
parent: Preferences
nav_order: 6
---

## Custom image type

![pref20.png](../../media/pref20.png)

This allow to define additional custom image type in addition to the
standard Light, Flat, Dark, Bias.

Add one row per type, with a name and optionally a script with
parameters to run when this type is selected or unselected.

For the camera driver, all this additional type are of type Light.

A typical use is to light a neon lamp for spectroscope calibration, but
this can be use for any purpose, for example to subclassify the Light
exposure according to your need.

After definition here, the custom type are available in the Capture or
Sequences options.
