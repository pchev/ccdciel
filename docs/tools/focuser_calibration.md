---
title: Focuser calibration
parent: Tools
nav_order: 15
---

## Focuser calibration

This function help you to set the [auto-focus
parameters](../configuration/preferences/autofocus) specific to your focuser, telescope
and camera because it is not immediately evident what to set for all
this numbers.

The principle is you start by centering and manually focusing a star
field that is used by the procedure to find how the stars diameter
change with the position of the focuser.  
At the end it propose new auto-focus parameters you can save to the
configuration.

To start the procedure select the menu **Tools -\> Focuser calibration**

![foccal1.png](../media/foccal1.png)

In the first screen, set the **exposure** parameters and the preferred
**move direction**, this will also be used later when autofocusing.  
Change the value for **Step size**. When the focuser position change by
this value there must be a small change in the star diameter in the
image. But be sure to not set it too large, it can be increased
automatically later in the procedure.  
If you already know a value for the focuser **backlash** you can set it
now.  
When ready click the Start button.

------------------------------------------------------------------------

![foccal2.png](../media/foccal2.png)

It start by estimating the influence of the seeing condition to the star
diameter.  
Then it start moving the focuser, this can result in increasing or
decreasing star diameter.  
Anyway it will continue in the same direction until the diameter is
increased by a significant amount.  
Then it reverse the direction to search for the minimal diameter.  
![focuser_backlash.png](../media/focuser_backlash.png)

During this move back the two curve must ideally be superimposed. If not
this is an indication you must change the Backlash setting.  
In this case you can click the **Cancel** button now, modify the
**backlash** value and restart.  
Increase the backlash value by a bit more than the horizontal distance
between the two lines at a given HFD.

------------------------------------------------------------------------

![foccal3.png](../media/foccal3.png)

The measurement continue after it found the minimum HFD position.

------------------------------------------------------------------------

![foccal4.png](../media/foccal4.png)

It stop after there is enough measurement, the focuser is moved to the
minimum HFD position. After reviewing the curve click the **Next**
button to show the result.

------------------------------------------------------------------------

![foccal5.png](../media/foccal5.png)

Review the parameters and click **Save** to record them in the
configuration and exit the calibration tool.

Later you can view or change this values in the [auto-focus
parameters](../configuration/preferences/autofocus).

It is good to test this new parameters immediately by using the
**Autofocus** button in the [Focus](../toolbox/star_profile) tab.
