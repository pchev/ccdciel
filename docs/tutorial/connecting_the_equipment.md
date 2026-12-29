---
title: Connecting the equipment
parent: Tutorial
nav_order: 2
---

# Tutorial 2. Connecting the equipment

When you are a first time user, you have to select first the correct
equipment drivers and set some settings.  
The first time it is run the program will automatically open the
**Edit-\>[devices setup](../configuration/devices_setup/)** menu.

Create a new profile for your equipment.  
All the devices and all the program options will be stored in this
profile, allowing to have completely different settings for your
different equipment or locations.

![devsetup1.png](../media/devsetup1.png)

The devices can be connected locally to your computer, or remotely via a
INDI or ASCOM Alpaca. You can mix devices using different protocol and
managed by different server.

For [INDI](../installation/external/indi) it is important the INDI server with all the driver is
running before you can click the **Get** button to list the available
devices. You can use
[IndiStarter](https://sourceforge.net/projects/indistarter/) for that.

![devsetup_indi.png](../media/devsetup_indi.png)


For [ASCOM](../installation/external/ascom) it is important you install the ASCOM platform and
every required driver before to start CCDCiel.  
ASCOM can also be connected remotely from CCDciel running on Linux or
macOS.

![devsetup_ascom.png](../media/devsetup_ascom.png)
![devsetup_ascomremote.png](../media/devsetup_ascomremote.png)

Be sure to select the mandatory camera driver and other equipment like
mount or focuser but that can also be done later.

Click okay and program will create a new default profile for your
equipment. You could later create an additional profile with different
settings, equipment or location.

Next menu will show the [default options](../configuration/preferences/). The first thing
to do is to set the capture folder to something like like in Linux to
/home/username/capture which or for windows from the default C:\\ to
something like C:\\CCDciel

When ready click the OK button.

Select the left tab (pointer icon) and locate the Connect button at the
top. The red dot indicates no connection to any device. Below the
connect button you will see the mandatory camera, mount if selected and
any other equipment.

![connect1.png](../media/connect1.png)

Click on Connect and after a few seconds the light should change to
green if all listed equimpment is connected.

![connect2.png](../media/connect2.png)

In the connection phase, the indication light will first turn orange and
finally green if all equipment is successfully connected. In case of a
connection failure or if an error occurs, the indication light will turn
red. All program activities and errors will be logged, so in case of
device connection problem have look to the [log](../toolbox/messages) for an error
indication.

Devices with a connection problem could be disabled temporary in
**Edit-\>[devices setup](../configuration/devices_setup/)** menu. As a bare minimum only
an imaging camera is required to operate.

[Next tutorial \>\>](global_configuration)
