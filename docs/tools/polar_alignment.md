---
title: Polar alignment near the pole
parent: Tools
nav_order: 13
---

## Polar alignment near the pole

This tool is designed to help to refine the mount polar alignment. It
require the telescope ra axis to be pointed within 2 degrees of the
celestial pole, if this is not possible use the method [without pole
visibility](polar_alignment_2_points).

Before starting this tool the mount must be pole aligned as good as
possible. For the northern hemisphere you could start by aiming at the
star Polaris which is about 40 arcmin from the true celestial pole.

The camera uses the [Slew setting](../configuration/preferences/slewing) exposure, binning
and filter. Be sure this setting give a fast enough image refresh. If
slewing is configured to use a finder camera, this finder is also used
for the polar alignment.

To start the procedure select the menu **Tools -\> Polar alignment, near
the pole**

![polar1.png](../media/polar1.png)

In the first window, select if you want to align on the true or
refracted pole. The default is the refracted pole if the observatory
latitude is higher than 30°. The true pole give better result in the
tropical zone.

If the mount can slew select “Automatic”. This generally requires an
initialized handpad and a star alignment. The mount will later automatic
slew to a position 2 degrees from the celestial pole,

if you prefer to move manually or if the mount is not connected to the
program then select “Manual”. Point the telescope manually to a
declination of about 88 degrees, so 2 degrees ( or more for large
errors) from the pole.

Select if the mount will move West or East direction, and the movement
between two measurement. The mount will move two time this amount, so be
sure there is no obstacle in the path.

If the mount cannot slew automatically, because it is a non-goto mount
or the handpad is not initialized yet, you can select to move the mount
manually.

When ready click the **Start** button.

------------------------------------------------------------------------


The next screen shows the progress of the measurement, take exposure,
plate solve, move to next position.

![polar2.png](../media/polar2.png)

If you select the automatic telescope move you have nothing to do until
this step is complete.

In the case of manual move, it will stop at each “Rotate the telescope”
step.

Move the telescope only along the RA axis by about 15° to 45°  
It is very important to not change the declination and to do the two
rotation in the same direction.  
But it is not important if the amount of rotation is not the same for
the two rotations.  
You can move the telescope using the handpad or manually by losing the
RA axis knob. When the telescope is stable in the new position you can
click the **Continue** button.

After all the steps are complete it change to the final screen. Do not
close this window until you complete the mount adjustment.

------------------------------------------------------------------------


This show the result of the computation with the current mount axis
direction and the total polar alignment error. Be careful at the value
after the +/- sign, if it is not zero this indicate an inconsistency in
the measurement.

![polar3.png](../media/polar3.png)

Then it show the correction to do on the mount in both the horizontal
and vertical axis.  
The direction are to be interpreted this way:

- move East : is moving the mount horizontal knob so the front of the
  telescope tube move to the east.
- move West : is moving the mount horizontal knob so the front of the
  telescope tube move to the west.
- move Down : is moving the mount vertical knob so the front of the
  telescope tube move down.
- move Up : is moving the mount vertical knob so the front of the
  telescope tube move up.

------------------------------------------------------------------------

At the same time the camera start a loop of exposure and an overlay is
show on the image.

![polar4.png](../media/polar4.png)

Adjust the [luminosity slider](../toolbox/visualisation) so the sky background is
dark enough to clearly see the guide lines.  
Move the green circle at an extremity of the line to a star you can
easily recognize later, for example a star that is part of a small
figure, or the brightest star on the image.  
You can zoom on the image with the mouse wheel to help to center the
star. Press the Ctrl key if you need to move the image instead of the
overlay.  
It is also possible to double click to select the star nearest to the
mouse cursor.  
When the overlay is in place, click the button **Lock overlay**, this
way you can zoom and move the image without the risk to move the
overlay.

Now the goal is to move the star to the pink circle at the other
extremity of the line by using only the mount polar axis adjustment
knob. To help with this movement the azimuth movement is represented by
the blue line and the altitude movement by the red line.

During all this procedure you can change the exposure time of the
preview but do not change the geometry of the image, no change of
binning or ROI!

After the star reach the pink circle you can close this screen, the
alignment procedure is complete.

In the case the alignment error is bigger than the camera sensor size
you cannot show the pink circle on the image. In this case move the star
to the point the green line exit the image field. Then redo the full
procedure until the polar error is small enough to show the two circle.

------------------------------------------------------------------------

When using a plate solving application that is fast enough, for example
[ASTAP](../installation/external/astap), you can check the box **Plate solve to update the
correction**

![polar_astrometry.png](../media/polar_astrometry.png)

This continuously update the correction value in arc minutes for both
direction.
