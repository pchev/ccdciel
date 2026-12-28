---
title: Autofocus
parent: Preferences
nav_order: 9
---

## Auto-Focus

![pref10-1.png](../../media/pref10-1.png)

This section is initially empty. It can be hard to fill with the right
values for your specific equipment. It is strongly suggested you use the
[focuser calibration](../../tools/focuser_calibration) tool to set the correct
default parameters.

After the tool is run it select the preferred Dynamic method. You can
return at this page if you want to change the method or adjust some
parameters.

![pref10-2.png](../../media/pref10-2.png)

Select the auto-focus method:

- **None:** If you want to use your focuser only manually.
- **Dynamic:** (hyperbole curve fitting) This method can be used with
  either an absolute or relative position focuser. It de-focus the
  star(s) and tries to fit the corresponding HFD values(s) to a
  hyperbole function. From the hyperbole function the minima, so the
  focus can be calculated. This method work well with the option “stay
  in place” for autofocus, it use multiple stars for reliable detection.
- **Planet** This method is similar to Dynamic but it measures the image
  sharpness (gradient) instead of the stars HFD. This make it possible
  to autofocus on the Sun, the Moon or the planets. Note that the
  difference between the minimum value and maximum is about 40%
  maximum.So the focus curve is flatter. Set the number of sample points
  between 20 or 30 to average out noise. At severe de-focus positions
  the curve will turns into a horizontal line which should be avoided.
  Reduce the focuser step size till there is maybe 20% difference
  between minimum and maximum value. Below an example of an autofocus
  curve of the planet Jupiter:
  ![jupiter_focus1.png](../../media/jupiter_focus1.png)

**Common parameters**

- **Exposure time** to use for the auto-focus operation. This time is
  multiplied by the filter exposure factor above.
- **Binning** to use for the auto-focus. Use binning 1x1 unless you are
  way oversampled.
- **Noise filter** to apply a median filter to the image. This can help
  with faint star detection.
- **The move direction** of the focuser. Depending on you setting the
  focuser can work better when moved in or out of focus.
- **Autofocus tolerance** is the maximum HFD that can be considered as a
  successful focus. If the HFD after and auto focus operation is higher
  than this value the focuser position is set back to it’s previous
  value.
- **The minimum SNR** of the star during the measurement. If a
  measurement SNR is lower than this value the auto focus operation is
  canceled and the focuser position is set back to it’s previous value.
- **Number of exposure per point** The number of exposure we take to get
  a mean HFD value for each focuser position. Increase this value if the
  seeing is not good. But set to 1 when using multiple stars detection.

**Dynamic parameters**

- **Number of dynamic points:** The number of points we take on the
  curve. Do not set too high as this is done at every focus operation.
  Recommended default value is 7.
- **Movement between points:** The number of focuser steps we move
  between each measurement of the curve. It must be set high enough to
  make a measurable change in star diameter, but not to high so faint
  stars can still be detected. The HFD value should increase at two
  above the minimum. So if the focused stars have a typical HFD value of
  2.5, the resulting V-curve should reach a HFD value of 4.5 or higher.
  Larger steps will make it less vulnerable for focus drift but due to
  the larger HFD values it requires brighter stars for enough signal to
  noise ratio. The maximum focuser movement in and out of current
  position will be (Number of dynamic points)\*(Movement between
  points)/2

**Planet parameters**

- **Number of points:** The number of points we take on the curve. Set
  high enough to leverage the seeing fluctuation on the planet surface.
  The default is the value measured for the dynamic focus during the
  focuser calibration, but it is recommended to increase at least to 15.
- **Movement between points:** The number of focuser steps we move
  between each measurement of the curve. It must be set high enough to
  make a measurable change in image sharpness, but not too high because
  at a certain point more defocusing do not make less sharpness. If the
  curve show flattening on the top you need to reduce this value. The
  default is the value measured for the dynamic focus during focuser
  calibration. The maximum focuser movement in and out of current
  position will be (Number of points)\*(Movement between points)/2 \*
- The sharpness detection works better if there is a strong signal.
  Expose long enough for a bright image of the the planet.

**Options valid when running from a sequence**

**Default behavior** (focuser): Select if you want to slew to a bright
star or stay on the object you are imaging to do the auto-focus. Stay in
place works faster and select this if you system picks up enough stars
for focussing. This option can be selected object by object in the
[target editor](sequence#target-editor). When the autofocus button is
used in the Star profile tool it will always stay at the current
position and in case of manually focussing select the target.

**Focus star selection**:

**Slew to focus star selected**, options:

- <u>Slew to a near star of magnitude:</u>  
  ![pref10-4.png](../../media/pref10-4.png)  
  Select the magnitude of a star that give a good SNR for the auto-focus
  operation using the above exposure time. The telescope is moved to a
  nearby star of this magnitude to run the auto-focus. You can set here
  the precision require for the slew to put the star in half the image
  height. Use a lower precision than for [target slewing](#slew) to
  speedup the process.
- <u>Allow to select a brighter star for high filter exposure
  factor</u>: the program can use a brighter star to avoid too long
  exposure time with narrow band filter.
- <u>Slew with precision of</u>: Minimum precision of the slew to the
  focus star.

**Stay in Place selected**, options:

- <u>sensor area used for focusing</u>: set here the sensor area used
  for focusing in percent of the sensor area. For small sensors select
  100%. For large sensors you could set it at around 75% or less to
  focus on the stars in the center of the image only. If you set it too
  small then the star detection could fail in star poor areas.  
  ![pref10-3.png](../../media/pref10-3.png)
- <u>Pause guiding during autofocus</u> You must pause when using a OAG,
  but it is recommended to continue guiding when using a separate guide
  scope.

If the auto-focus fails to find stars and the journaling to file is
active, the image is saved in the same folder as the log so you can
review them later to help to adjust the parameters. Counter measures for
auto focus failure are, set exposure time longer, reduce focuser
movements between points (The focus curve should typically reach twice
the HFD value of the perfect focus), increase the used sensor area to
100% or as a last resort use option “slew to focus star”.

**Expert trick**

![autofocus_guider.png](../../media/autofocus_guider.png)

For photometry: At the bottom of the preference list, you can set a
**defocus amount** to apply after the focus point is reached. This can
help to image with a constant defocus value when doing photometry
measurement with a color sensor.

For spectroscopy: The option **Autofocus using the OAG camera** is for
use with a slit spectroscope or other case where it is not possible to
use the main camera for focusing.  
The guide camera is used to measure the stars reflected by the slit
mirror.  
In this case the **defocus amount** can be set to the difference of
focus position between the guide camera and the spectroscope.

It is possible to always **autofocus with a specific filter**. Use this
option if you cannot autofocus with a narrow band filter, but be sure to
set the [focus offset](focus) correctly.

**Temperature compensation**  
Temperature compensation and automatic triggering of autofocus after a
temperature drop can be set in the
[Sequence](#focuser-temperature-compensation) options.
