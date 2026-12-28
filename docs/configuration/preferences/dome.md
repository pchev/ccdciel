---
title: Dome
parent: Preferences
nav_order: 14
---

## Dome

![pref16.png](../../media/pref16.png)

The Dome preference let you configure if you want to automatically
manage the dome with the mount park/unpark function.  
If you check the box **Allow to open the dome when safety status is bad
or unknown** there will be **NO** check for the safety before to open
the dome. Use this setting only if your safety monitor is not functional
until the dome is open.

If you check the box **Automatically slave “Dome Park” to “Mount
Park”**, every time you unpark the mount from CCDciel the sequence to
open and initialize the dome will be taken. And every time you request
to park the mount the corresponding action to close and park the dome
will be taken.

**Beware** to carefully test this procedure before use and be prepared
if something go wrong. What to expect if for example the telescope do
not respond to the park request but the roof is then closed and hit the
telescope? This case can be secured by using hardware switch on the
mount that prevent the roof motor to start.  
If you are not sure please do not use this function and open/close your
dome with manual action and visual inspection.

For each of the unpark and park function you need to select the action
you want in the order require by your setup. For some configuration you
need to open the dome first or unpark the telescope first.  
If some action is not require by your setup just ignore it, you not need
to fill all the rows. For example if unparking the dome also open the
shutter select only “Unpark the Dome”.  
But be sure to put “Unpark the telescope” and “Park the telescope”
somewhere, otherwise the telescope will never be unparked and any slew
will fail.

You can also wait for an additional delay between each operation to let
time for the mechanical part to stabilize.
