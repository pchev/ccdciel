---
title: Meridian
parent: Preferences
nav_order: 12
---

## Meridian

![pref11.png](../../media/pref11.png)

Configure here what you want to do when the mount reach the meridian.

- **Do nothing:** select this option if your mount is not affected by
  the meridian (fork mount).
- **Automatic flip:** automatically do a reversal of the mount to
  continue to track past meridian.
- **Run a script:** run a script that do the meridian flip.
- **Abort:** abort the current capture and stop the mount.

**Automatic flip options**

The first two parameters allow to loss the minimal time during a capture
sequence. Set the difference between them as long as the capture
exposure time. Otherwise the sequence can be paused until it reach the
time for the flip.  
Also be sure the flip do not start too early because this can be the
cause of mount sync error in case of polar alignment error or telescope
cone error because many mount do not accept to sync across the physical
meridian.  
To avoid error during the flip procedure it is important the
[mount](../devices_setup#mount) and [program](observatory)
observatory coordinates and time are set precisely.

- \*\* Can track past meridian for:\*\* the number of minute your mount
  can safely track past the meridian without flip. This depend on the
  declination, set the smaller value here.
- **No flip until past meridian for:** the minimum number of minute
  after the meridian we wait before to initiate the flip. Set this value
  to at least 10 minutes to avoid mount sync error near the meridian.
  You can set a negative value here to flip before the meridian, be sure
  the mount can accept that and support to set SideOfPier.

Actions to take as part of the meridian flip:

- **Set mount SideOfPier if available:** Set SideOfPier directly to the
  mount, otherwise use Goto command.
- **Suspend dome slaving:** This can prevent a full rotation with some
  dome.
- **Autofocus after meridian flip:** In some case the focus point can
  move after a flip.
- **Calibrate autoguider after meridian flip:** If your mount do not
  report the side of pier to the autoguider you can check this option to
  force a new calibration.
- **Pause before meridian flip:**
- **Pause after meridian flip:** this two checkbox give you a prompt
  before or after the flip to let you the time to do some manual
  operation on the mount (moving the counterweight for example).
- **Timeout**: The maximum time we wait for the pause after the meridian
  flip, if you not close the prompt after this time the sequence
  continue automatically.  
  Before the flip the pause is limited by the maximum time the mount can
  track without a flip.

Precise centering of the target using plate solving after the flip is
done automatically and only require you configure the plate solving
correctly.
