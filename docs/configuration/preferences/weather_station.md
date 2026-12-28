---
title: Weather station
parent: Preferences
nav_order: 16
---

## Weather station

![pref14.png](../../media/pref14.png)

**Beware this settings will never close your observatory, even in case
of rain!** See the [Safety monitor](safety_monitor) below if
you need this actions.

You define here the parameters to pause a running sequence when the
weather condition are not optimal.  
When bad condition are detected the program do the following:

1.  wait the end of current exposure
2.  stop telescope tracking and autoguiding
3.  wait for the sky to be clear again

When it is clear again it run the target initialization procedure, the
same as when the target is first selected, checking for time range, slew
with plate solving, start autoguiding, eventually going to the next
target if this one is no more observable.

When you select to use a [ASCOM ObservingCondition
driver](../devices_setup#weather-station), you need to set the limits for
every sensors here.  
For INDI the limits are the Warning level of the weather driver.

You can also set a delay to wait after the weather is good again to
avoid to start/stop continuously if a sensor is just at the limit. See
also if your driver can average the measurement over a period to avoid
this behavior.

A script can be defined to run every time the weather change between
good and bad. The script receive the parameter 1 when the weather is
good, 0 when it is bad.
