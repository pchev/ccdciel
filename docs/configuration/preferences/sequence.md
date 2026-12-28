---
title: Sequence
parent: Preferences
nav_order: 18
---

## Sequence

![pref18.png](../../media/pref18.png)

This let you set some global actions taken during the [execution of a
sequence](sequence).

You can select to **Start new exposure as early as possible**, without
waiting for the previous image to be saved and displayed. With this
option checked you can save a few seconds between each exposure, the
gain is more important when using a big camera sensor with short
exposure time.  
This apply to capture sequence and preview loop.

When the previous option is active you can do some measurement on every
image.

The **Automatic HFD measurement** let you monitor the image quality and
record the mean HFD in the log. The [exposure time](sequence#add-a-step)
must be at least of 30 seconds to let the time for this measurement
without perturbation of the sequence.

A trend of the measured HFD values is plotted in the trend tab of the
[focus tool](../../toolbox/star_profile).

The measurement can also be used to trigger a new autofocus when the HFD
change by more than a given percentage.

The HFD Focus Monitoring goes through three states, each of which is
logged when running:

1.  Reset: All previous measurements and reference data is cleared. This
    forces the process into the ‘measurement’ state.
2.  Measurement: During this stage three images are collected and the
    median HFD value is measured for each. After the third image is
    collected and measured, the average of the three median HFD values
    is calculated and this becomes the reference HFD going forward. When
    completed the process enters the Active state.
3.  Active: With each new image a running average of the median HFD is
    calculated and this new average is compared to the reference HFD
    from step 2. If the running average varies from the reference HFD by
    the threshold percentage (specified in the Preference/Sequence/%
    change HFD section), then an autofocus is triggered. If an autofocus
    is triggered it goes back to the Reset state.

An average is used in the initial reference HFD calculation, as well as
for the ongoing active-state measurements, so a single bad image (e.g. a
brief gust of wind or a period of bad seeing) doesn’t trigger an
autofocus. By averaging these frames together it should only trigger an
autofocus if the conditions continue, and should more properly represent
changes in seeing rather than temporary issues with the mount, guiding,
wind, etc. An autofocus can be triggered when HFD improves or degrades.

**Run astrometry on every image**  
This show the astrometry result in the log and unlock the following two
options.  
When the option to quickly start a new exposure is active the astrometry
is skipped if the exposure time is shorter than the astrometry timeout.
To plate solve short exposure images be sure to uncheck the first option
above.

**Save image with astrometry**  
After the astrometry is successful the image is saved again with the
astrometry result.

**Recenter sequence target that drift**  
For various reason you may observe the target to slowly drift in the
image field during the night. The obvious symptom is large black border
around the final image after registration and stacking.  
You can observe this because you are not auto-guiding. But also when
guiding with a separate guide scope because of slow flexion of different
mechanical and optical parts.

With this option the program plate-solve every image taken during a
sequence to compute the drift from the initial target position. If the
drift is larger than the value set, it plan a recenter before the next
exposure.  
To make this possible it is required the image [exposure
time](sequence#add-a-step) in the sequence is larger than the
[astrometry timeout](astrometry).  
The last point to check is the drift value you set here must be larger
than 1.5x the [slew precision](slewing) and also larger than 2x
or 3x the [dithering](../../toolbox/autoguider) if any.

**Sequence Start/Stop at twilight**  
The sequence option to start/stop [at
dusk/dawn](sequence#set-the-begin-and-end-time) use the astronomical
twilight by default. But there is case you can accept to image when the
sky is a bit brighter.  
Set here the (negative) elevation in degree you want for the Sun below
the horizon. This can be adjusted between the Civil twilight (-12) and
the astronomical twilight (-18).

**Moon avoidance**  
Set here the acceptable distance to the Moon when the corresponding
Sequence [option](sequence#set-the-begin-and-end-time) is checked.

#### Periodic autofocus

This options are in addition to the autofocus frequency available in the
[Plan definition](sequence#plan-steps-list).

#### Focuser temperature compensation

If your focuser can measure the temperature you can set here the
temperature coefficient (in steps per Celsius) used to adjust the
focuser position between the exposures, or to shift the auto-focus V
curve accordingly. The coefficient is positive if the focuser needs to
move UP in position when the temperature drop. The routine will adapt
the focuser if the temperature difference is larger then 0.5 degrees.  
Note that for a reflector telescope you have to turn the focuser OUT to
correct for tube shrinkage. For a refractor you have to turn the focuser
IN since the change in refraction coefficient is dominant and much
larger than the tube shrinkage.  
The temperature coefficient will help to reduce the number of autofocus
actions required. It will work best when the temperature drops slowly
and all parts of the telescope have time to adapt to the changing
ambient temperature.  
The compensation factor has to be measured empirically. Start with an
almost zero factor=1 and monitor the autofocus focus position in the log
as function of the reported temperature. When you have enough data
points which show a repeatable temperature coefficient enter the
estimated factor in this menu. Some telescopes like a SCT could have
less predictable coefficient and you most likely have to disable the
coefficient and rely on the autofocus routine only.  
If the factor is set well, the result of each autofocus routine run
should be close to the previous focus position.  
The temperature of the last focus operation in a session is saved to
make a first correction the next time you start the program, so if no
change was done in the mean time you recover a not too bad focuser
position.

You can also request to run an **auto-focus procedure if the temperature
change** is more than the configured value.

The **autofocus can also be run periodically** after a given time
interval.
