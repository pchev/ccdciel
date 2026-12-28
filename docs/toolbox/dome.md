---
title: Dome Tool
parent: Toolbox
nav_order: 21
---

# Dome Tool

![tool_dome.png](../media/tool_dome.png)

This tool show the status of the dome.

The first light is green when to dome shutter is open, it is red when
closed.

If applicable, the second light is green when the dome is slaved to the
telescope position, it is red when not slaved.

CCDciel do not take any action to initialize the dome, do homing, unpark
or open the shutter. But this is checked before to start a sequence and
the dome can be closed and parked at the [end of a
sequence](sequence#termination-options) or when the [condition are not
safe](safety_monitor).

To initialize and slave your dome at the beginning of the night you can
use the software provided by the dome manufacturer, the ASCOM Dome
Control Panel, or the INDI control panel.

If you have a script to initialize the dome you can run it when you
launch CCDciel, part of the [Startup script](../scripts/ccdscript). Or if you
prefer in a script you run at the [beginning of the
sequence](sequence#add-a-script).

Only two common function have a button to take an action:

- **Park** to park the dome at the end of the night.
- **Slave** to start mount slaving.

But if you want you can also define in the [dome
preference](../configuration/preferences/dome) to park/unpark the dome along with the
telescope mount.
