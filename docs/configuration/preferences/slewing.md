---
title: Slewing
parent: Preferences
nav_order: 11
---

## Slewing

![pref6.png](../../media/pref6.png)

You can adjust how to correct the mount position after plate solving a
control picture.

**Correction method**  
\* **Mount sync** will send a Sync command to the mount after plate
solving before to Slew at the requested coordinates.

- **Pointing offset** will compute the RA/Dec offset and send to the
  mount a Slew to coordinates modified by this offset.

If your mount allow to sync anywhere select “Mount sync”, if not select
“Pointing offset” to make the correction in software.  
“Pointing offset” can be useful if your telescope use a pointing model,
this avoid any problem by using Sync with the model, but this can result
in a wrong position to be reported in other software.  
With Eqmod it is best to disable the pointing model and select “Mount
sync” here. With EQAscom, in Alignment/Sync select “Dialog based” and
“Nearest point”. With INDI EQmod select “sync mode=standard sync” and
“alignment mode=nearest point”.

**Pointing options**  
Then set the precision you want/can reach and the maximum number of
pointing/correction retry before to give up. Beware that any backlash in
the mount drive can limit the possible precision.

**Control exposure**  
If you define a [Finder camera](../devices_setup#finder-camera) you can
select which camera to use.  
It is important the program know your telescope focal length to estimate
the image scale to speedup the solving process.  
Enter the **telescope focal length**, or if applicable for your driver,
check the box to get it automatically.

Set the parameters (**exposure time, binning and filter**) for the
control exposure. This must give enough stars with your telescope/camera
combination for the astrometry resolver to work.  
If your mount need some **time to stabilize** after the movement you can
increase the delay to wait before to take the plate solving picture.  
When using the finder camera you can specify an **alternative solver**,
other than the main one.

**Sync the rotator**  
When using the main camera it is possible to sync the rotator angle at
each slew using the astrometry position angle.

**Astrometry with offset** to avoid bright stars.  
![pref6a.png](../../media/pref6a.png)  
This option is visible when using a spectroscope with the finder camera
and it is the same as the guide camera. Set the magnitude limit to
restrict this function to bright star and the pointing offset. In this
case the astrometry is done at this offset from the target before the
telescope move to the final position.
