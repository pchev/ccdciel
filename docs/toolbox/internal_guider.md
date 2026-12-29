---
title: Internal Guider
parent: Toolbox
nav_order: 11
---

# Internal Guider

![internal_guider1.png](../media/internal_guider1.png)

### Quick reference guide

The internal guider requires a system calibration once. Click on the
calibration and select option 1 or option 2 depending on your mount and
driver.

![internal_guider_calibration_options.png](../media/internal_guider_calibration_options.png)

Option 1, first slew the telescope manually to a point in the sky at
least 45 degrees away from the celestial pole, click on the
**Calibration** button and wait till the calibration is finished.

Once calibration is finished click on the **Guide** button an check if
guiding is satisfactory. Tune the **Gain** and **Hysteresis** settings
if required. For the best star detection sensitivity make a master dark
for dark subtraction in guider [tab camera](#tab-camera).

The trend scale can be adjusted with the up/down button in the graph.
The trend unit is default in pixels. With the checkmark “in the XY-graph
you can set the unit to arcseconds. Note that the conversion factor from
pixels to arcseconds is measured during calibration. See documentation
below.

Trending is suspended during dithering. Dither events are marked in the
trend with a sinus ∿ character.

The XY-graph numerical values indicates the standard deviation of the
right ascension (α) and declination (δ) trends. At a typical seeing
conditions you can expect having guiding trends around one arcseconds
standard deviation equals about 0.4 pixels standard deviation at a 2.5
“/px scale.

A guide log CCDciel_GuideLog_YY-MM-DD_HHMMSS.txt in “PHD2” format is
written to the log directory (Windows: %LocalAppData%\\ccdciel\\log) and
can be analyzed in existing log viewers. To allow open and view CCDCiel
guide logs you have then enter \*.txt search pattern in the log viewer
file&open menu.

### Introduction

The internal guider is used to correct for small errors in a mount’s
tracking like any guider software. This guider is build-in and doesn’t
require an external program. The guider takes short exposures with the
guide camera. From the star movements in the images if calculates the
drift and send corrections to the mount to compensate. Note that it can
not correct for the fast effects by seeing. So the right ascension and
declination will always fluctuate typically about one arc seconds (or
0.4 pixels at 2.5 “/px) as indicated by the standard deviation values in
the XY-graph.

Note: The tab internal guider will only be visible if you select the
internal guider for guiding in [preferences,
auto-guiding](../configuration/preferences/autoguiding) and a guide camera in [device
setup, guide camera](../configuration/devices_setup#guide-camera).

### System calibration

Prior to use the internal guider requires a system calibration. During
system calibration the guider will take an image, detect stars and then
send guide pulses to the mount in direction East, West, North and South.
Then it takes a second image and measures the movement of the same
stars. By this it knows the effectiveness of the mount guide pulses and
the orientation of the guider camera. This calibration takes a few
minutes maximum. The calibration will be done in two phases. As soon the
calibration phase one is finished without errors you can start guiding.

Note that as soon you slew to the other side of the meridian and start
guiding a quick second calibration phase will be executed only to test
the pulse direction. For more details se section [tab
advance](#tab-advanced).

Once the full calibration is done no more calibration is required unless
you change something in your setup like binning setting, a new camera or
telescope. The calibration is saved with the CCDCiel settings.

Set in [tab camera](#tab-camera) the guider exposure time to a value
between 3 and 5 seconds. Start a simple looping with the **Loop** button
and check if the guider camera is in focus and some stars are visible.
Stop the loop and go to the **Guider** tab and click on button
**Calibrate**. After a few minutes maximum the calibration should be
completed.

<u>Backlash calibration</u>: This measures the backlash when the
direction of the declination movement changes. The measured value is
stored in the Option tab. If required you could activate the backlash
compensation in the option tab.


### Tab Guider

![internal_guider1.png](../media/internal_guider1.png)

By default the guide image is show below the control. Check **Enlarge
guide image** if you prefer the multi-image feature or to show in full
in place of the main image. This is useful for focusing the guide camera
for example.

Guiding is started with the **Guide** button in the first [tab
guider](#tab-guider). Star detection is fully automatic. Even if guiding
is interrupted by a cloud, the guiding software will recover
automatically and continue with guiding unless an other action is
programmed in a sequence.

For control there are two settings available for both right ascension
and declination.

<u>Gain.</u> This sets the proportional corrective action in % on an
offset. For right ascension typically set at 50%. For declination it is
typically set at 50-70 %. If set too high the controller will overreact
resulting in a oscillation. During oscillation the control action bars
will show an East, West,East, West.. pattern or North, South, North,
South… pattern. In this case reduce the gain.

<u>Hysteresis</u>. A percentage value. The controller will rely with the
specified percentage on the last corrective action and reduce the new
corrective action accordingly. Hysteresis is typically set at 30% for
right ascension and 70% for declination.

The declination controller has an output filter to prevent switching
between North and South pulse corrections. There have to be at least
three correction pulses in a different direction before they are passed
unless there is a large correction pulse (\>3 x min pulse duration).

In the XY-graph there is small checkmark to change the unit from pixels
to arcseconds.


### Tab Camera

![internal_guider2.png](../media/internal_guider2.png)

In this tab you can set the exposure time and binning. For guiding use
exposure times around 3 to 4 seconds. Note that guiding can only
compensate for mount fluctuations and not for seeing effect.

**Noise filter.** Apply a median filter with a strength between 1 and 6
to the image to help to detect faint stars with noisy sensors. This is
particularly useful with CMOS sensor subject to RTS noise that cannot be
removed using a dark.

**Exposure.** Set the guide camera exposure time. Typical set between 3
and 4 seconds. It is possible to add a delay in seconds between the
exposures to not make too frequent guide corrections.

**Binning.** Binning of the guide camera pixels. In most cases binning
set at two works best. The calibration is automatically adjusted when
the binning change, no re-calibration is need.

**Monochrome 2×2 binning for color camera** Check to remove the bayer
matrix using the sum of the blue and red with the mean of the two green
pixels.

**Gain.** Camera gain. Set high enough for the short exposure used for
guiding. See you camera manual.

**Offset.** Use a value high enough to prevent low level truncation,
this depend on the Gain.

**Temperature.** If the guide camera has temperature control you can set
the value here.

**Dark button.** This allow to load a dark file, or create it from the
camera. During guiding the dark will be automatically subtracted from
the guide image improving star detection for noisy guide cameras. It is
possible to use a single or multiple exposure.  
![multi-dark.png](../media/multi-dark.png)

Below is the histogram display to adjust the preview image. It work the
same as the [visualisation](visualisation) tool.

\*\*Remove star reflection on a glass slit option \*\* (Only visible
when spectroscopy is activated)

If in tab [\#tab-spectroscopy](#tab-spectroscopy) the option “Activate
spectroscopy functions” is checked then a new option becomes visible to
deal with reflections of a glass slit. These ghost reflections typically
result in a fainter ghost star above and below the real star. Since they
are not real and have a different best focus point, they could disturb
the auto focusing and astrometric solving.

By activating this option “Remove star reflection on a glass slit” two
round areas will be made fully black removing the ghost reflections from
the image. The threshold \[0..65535\] so the pixel level to detect the
original bright star and x, y position and diameter of the areas to
blackout have to be specified.

![internal_guider2_2.png](../media/internal_guider2_2.png)


### Tab Options

![internal_guider3.png](../media/internal_guider3.png)

<u>Options</u>

- **Shortest guide pulse.** This setting will ignore guide pulses
  shorter then the setting. Too short guide pulses have an more
  unpredictable effect and the resulting error can become larger then
  the intended correction. Ignoring too short pulses will improve the
  guiding stability. Default is 40 ms.

<!-- -->

- **Longest guide pulse.** The longest pulse correction used. This is
  also the value used to remove the backlash during calibration. For
  telescopes with a very long focal length you may have to reduce the
  default value of 2500 .

<!-- -->

- **Minimum HFD.** Any star with a half flux diameter below this setting
  will be ignored. This setting can help to ignore hot pixels. If hot
  pixels are seen as stars and are annotated during guiding increase
  this value. To assist with setting this value the mean star HFD is
  reported in the log.

<!-- -->

- **Minimum SNR.** Any star with a signal-to-noise value below this
  setting is ignored. If your guide system detects sufficient stars you
  could increase the setting to filter out the faintest stars.

<!-- -->

- **Frame size.** Normally the full sensor area (=Max) of the guide
  camera is used for guiding. In case the guide camera has a very large
  sensor or the CPU load of the (small) computer used for guiding is too
  high you could set a smaller frame size. For example if you specify
  100 then the software will download a 100x100 pixels frame only for
  guiding. As center of the 100x100 frame the brightest star location is
  used. Any other star found in this frame is also used for guiding.
  This smaller frame will reduce CPU load and download time
  significantly. For small frame sizes the guider will find and
  therefore use only one star (the brightest) for guiding.

<!-- -->

- **Activate solar object tracking**. This will allow the telescope to
  follow a solar object using the two parameters below. If checked the
  object will be sharp in the image but stars will form streaks.
  - **Solar object apparent motion**. The apparent motion of a solar
    object like a comet or minor planet.
  - **Solar object apparent motion PA**. The angle of the apparent solar
    movement CCW from north. Either filled by the connected planetarium
    or manual entered.  
    The solar motion values can be imported from the connected
    planetarium program together with the object position. For this
    select “update position from planetarium program” in a
    [sequence](sequence#target-list). Else the values have to be entered
    manually from
    [MPC](https://minorplanetcenter.net//iau/MPEph/MPEph.html){:target="_blank"}

<!-- -->

- **Use backlash compensation** activate the automatic backlash
  compensation. Use the backlash calibration to set the initial value.
  Note this is only a starting point value and the backlash is
  automatically adjusted based on the result during guiding.

<!-- -->

- **Disable guiding.** This will temporary stop all guide actions but
  the trend will continue. This can be useful to study the mount
  behavior without guiding.

<!-- -->

- **Dither mode.** This will make the dithering to follow an increasing
  spiral or move randomly around the starting position.

<!-- -->

- **Use the rotator angle.** Check it if a rotator is connected and only
  if the rotation affect the guide camera (OAG, spectroscope). In this
  case no re-calibration is necessary when the angle change.

<!-- -->

- **Initial calibration step** is the time in milliseconds of the first
  calibration move. Change only when using very long focal length with
  narrow guide image field.

<!-- -->

- **Set guide speed**, Set the guide speed or correction rate you want
  for the RA and DEC axis. If unchecked the correction rate set in the
  mount driver will be used. The setting is limited to 0.9 siderial
  maximum. The idea behind it to avoid stopping the RA movement for
  correction. So with the maximum setting of 0.9 a pulsed RA axis
  correction will either slow down from 1 x siderial rate (15
  arcsec/sec) to 0.1 \* siderial or increase to 1.9 \* siderial rate.
  Typical setting for both axis is 0.5 \* siderial.

<!-- -->

- **Measure pixel scale \[“/px\] by stop tracking.** The last field of
  the calibration result contains the conversion factor
  arcseconds/pixel. This value is used only for the trend to convert
  pixels to arcseconds and does not influence the guiding in anyway. It
  is measured by setting the pulse guide ratio of your mount software
  (e.g EQASCOM) to a pulse rate 0.5x and 1.5x times the normal guide
  rate. If the option **Measure pixel scale \[”/px\] by stop tracking**
  is check marked then the conversion factor will be measured
  differently during calibration. It will measure the conversion factor
  by stopping the mount tracking a few times for a 0.5 second and
  measure the total drift. It takes more time then the first method.
  Both methods should give about the same conversion factor in
  arcseconds/pixel. A third method is to solve the guide image and enter
  the found arcseconds/pixel manually.


### Tab Advanced

![internal_guider4.png](../media/internal_guider4.png)

<u>Calibration results</u>

Normally you should not change these calibration values. Just check if
**East** and **West** values are about the same and the **North** and
**South** values are the same. The field **Pixel scale estimate
\[“/px\]** contains the measured conversion factor from pixels to
arcseconds. See options.

There are three types of equatorial mount behavior. Type “A” is typical
for equatorial mounts controlled by Ascom. Type “I” for mounts
controlled by Indi. Type “F for fork mounts and some equatorial mounts
where the software adapt the pulse guide direction to the site of pier.

![internal_guider_pulse_guiding_directions.png](../media/internal_guider_pulse_guiding_directions.png)

The calibration goes in two phases. Assume you have an equatorial mount
with EqAscom mount control software and you calibrate your setup with
the telescope pointing west. After the calibration you will see this:

- Measured at\[E/W\]: **W**
- Pulse North direction \[cal/flipped\]: **N, ?**

Guiding will work fine. Calibration of the other side of the meridian
(east) is outstanding which is indicated by the “**?**”

As soon you slew to the other side of the meridian (east) and start
guiding a quick calibration phase will be executed and the following
will be shown:

- Measured at\[E/W\]: **W**:
- Pulse North direction \[cal/flipped\]: **N, S**

If you start calibration at the east side of the meridian, you will get
this result for EqAscom:

- Measured at\[E/W\]: **E**
- Pulse North direction \[cal/flipped\]: **S, N**

The last calibration date is reported and any issue. Note that the
calibration does not age. Re-calibration is only required if your system
setup changes.

These setting are overwritten after each calibration. The reported
“pulse guide directions” are reported in the log during calibration. For
some mount software like GS Server is is required to use the special
calibration. This will simple set the option “pulse guiding is reversed
after meridian flip”.


### Guide image

![internal_guider_popup1.jpg](../media/internal_guider_popup1.jpg)

The guider image is displayed similar as the images from the main
camera. It is possible to zoom, save, swipe and solve the guide image.


### Tab Spectroscopy

This tab activate special auto-guiding function for use with a
reflective slit spectrograph.

Check **Activate spectroscopy functions** on top to enable the other
options.

![internal_guider5.png](../media/internal_guider5.png)

Select the best suited centering and guiding strategy depending on the
telescope, spectroscope and target. Prefer the method with astrometry if
the field of the guide camera is large enough for a reliable plate
solving, the other method are available when this is not the case.

It is possible to change the guide strategy, and other guide parameters,
per target in a sequence using the initialization script
Spectro_SetGuideMethod. See the explanation in the script itself.

In all the case be sure the settle timeout in the [auto-guiding
options](../configuration/preferences/autoguiding) is large enough to allow to move the
target at the slit position.

\* **Single star**  
This method is quick and simple, but limited to relatively bright star
without disturbing neighbor.  
After slewing, it try to find a star near the guide position within the
size of the **guide box**. If none is found it retry with the **maximum
search box**. It move the star at the slit position and the guiding
start.  
You can also manually select the star you want with a double click or
the right click menu, be sure to start the image loop to ensure the
position are current. This can also be done when the guiding is running.

![internal_guider6.png](../media/internal_guider6.png)

By default it will not move the star by more than the guide box size to
prevent the loss of the star if the mount do not react as expected, for
example because of backlash. This can result in long delay to center the
star if it start far of the guide position. When using a good mount it
is possible to move faster, up to the configured **Longest guide
pulse**, by checking **Fast centering on the slit**.

\* **Single star, with offset**  
This method is useful to measure a faint target when a nearby star can
be used for guiding. The guiding is also smoother than the previous
method.  
The offset X,Y is the difference of position in the image between the
target and the guide star.  
For a manual use, click the button **Click on the image to set the
offset and guide**, click first on the target, then on the guide star,
the guiding start immediately using this two position. You can
temporarily increase the exposure time if the target is not clearly
visible.

![internal_guider7.png](../media/internal_guider7.png)

For an automated use from a sequence, use the initialization script
Spectro_SetGuideMethod to give the guide star coordinates and let the
program compute this offset. Be careful to not use any quote in the
coordinate format, use something like : 18h38m38.58s -03d41m24.4s  
In this case it is necessary to plate solve the guide camera once to get
the precise image scale and orientation. The easiest solution is to
point a rich field of star, take a long enough exposure and click
**Resolve**. The calibration remain valid as long the guide camera is
not moved or rotated.

\* **Single star, with guider astrometry**  
The astrometry ensure the right target is selected on the guide camera,
even when a brighter neighbor is present.  
After slewing, the guide image is plate solved the to identify the
target star and move it to the slit for guiding.  
An additional parameter is the exposure time for the astrometry image.

![internal_guider8.png](../media/internal_guider8.png)

\* **Single star, with astrometry, then multistar**  
This work the same as the previous method, but once the target star is
located on the slit the guiding automatically switch to multi-star for
better stability, preventing oscillation around the slit.

\* **Multistar with guider astrometry**  
This method allow to measure a faint target but it not require a
specific guide star to be know, the astrometry identify automatically
the offset to apply to the multiple guide stars to put the target on the
slit.  
The guiding is also more stable with multiple guide stars. The main
difference with the previous method is how the target is moved to the
slit.  
The guide offset x,y are set automatically after the astrometry is done.
But you can also adjust them manually, this is a way to measure a faint
target when astrometry is not possible.  
For a manual use, click the button **Click on the image to set the
offset and guide**, click on the target, the guiding start immediately
using offset from this position.

![internal_guider9.png](../media/internal_guider9.png)


Example of guiding a single bright star directly on the slit:

![spectro1.png](../media/spectro1.png)

The multi-star method is better suited to measure faint stars or nebula.

![spectro2.png](../media/spectro2.png)

\*\* \*\*

\*\*Gost reflections caused by a glass slit \*\*

Bright stars can cause ghost reflections which can confuse either the
auto focusing or astrometric solving. In [\#tab-camera](#tab-camera)
there is an option “Remove star reflections on a glass slit” to blackout
them.

------------------------------------------------------------------------


\*\* Setting the guide position \*\*

Indicate the guide position you want on the slit, this is where the
target star is moved using one of the method above.  
You can enter the pixel position directly or click on the image. The
calibration light can help to locate the slit in the dark.  
This position is indicated by the large green cross. It is automatically
adjusted if the camera binning change.

![internal_guider10.png](../media/internal_guider10.png)

When using a rotator it is possible to automatically rotate the
spectroscope so the slit orientation follow the parallactic angle to
maintain the slit vertically relative to the local horizon.  
The rotator angle must be initialized with the correct orientation of
the slit. The most easy is to take an image of a star rich field, use
the right click menu to plate solve and sync the rotator. Then select if
the slit is horizontal or vertical in the camera field.

------------------------------------------------------------------------

When using a spectroscope with multiple slit widths you can set an
offset to apply for each slit. This can be used with fixed photometric
slit or with motorized slit.  
A script command is available to select an offset. This is done
automatically when using the script UVEX4_Set_Slit, be sure the name in
the list match the name in the [UVEX4](https://spectro-uvex.tech/){:target="_blank"}.

![internal_guider11.png](../media/internal_guider11.png)

------------------------------------------------------------------------

**Draw slit area on the image**  
This draw a red rectangle in the image where you can indicate the
extension and rotation of the slit.  
This is not necessary but this can help in some case.

![internal_guider12.png](../media/internal_guider12.png)

------------------------------------------------------------------------
