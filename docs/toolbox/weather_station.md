---
title: Weather station tool
parent: Toolbox
nav_order: 19
---

# Weather station tool

![tool_weather.png](../media/tool_weather.png)

This tool show the status of the weather monitor, when the light is
green the observing condition are good, for example there is no clouds.

If a sequence is running when the weather go bad, the sequence is paused
until the condition return good.

For this tool to work you need to [setup the
driver](../configuration/devices_setup#weather-station) and eventually [configure the
sensors limits](../configuration/preferences/weather_station)

This is related but independent of the [Safety monitor](safety_monitor).

The Detail button open a window with all the current sensors values:

![tool_weather2.png](../media/tool_weather2.png)
