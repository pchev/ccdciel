---
title: Safety monitor
parent: Preferences
nav_order: 17
---

## Safety monitor

![pref15.png](../../media/pref15.png)

Select the actions you want to run when the Safety monitor detect
dangerous conditions.  
**Beware that by default it only stop the sequence!**

The order to run the different actions depend on your specific equipment
and need to be carefully tested.  
For example if it rain you want to close the dome as soon as possible,
but maybe the mount need to be parked first. In this case you must also
test what it do if the telescope cannot park because of cable
disconnection or other reason.

It is mandatory to stop the current sequence, a sequence cannot run
under dangerous condition. But you can move it’s row below other actions
if need.

Use the function “Run script” or “Call external command” if you need
additional actions not available in the dropdown list.

For two actions you need to set a parameter:

- Show prompt: the time to wait before to continue automatically, in
  seconds.
- Run script: the script name and it’s parameters
- Call external command: the full path of the command or script to be
  executed.

If you configure the [Dome](#dome) operation to be slaved to the mount
park/unpark you only need to use the “Park the telescope” action here to
also park and close the dome as configured.
