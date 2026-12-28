---
title: Notifications
parent: Preferences
nav_order: 20
---

## Notifications

![pref17.png](../../media/pref17.png)

#### Email notification

You can configure email notifications that are send by the program on
different conditions.

First you need to configure and test the email configuration so the
program know how to send you an email.  
Look at your email provider documentation for the values you need here,
there is normally information how to configure an email software.

**Important security information**. This email configuration is saved on
a separate file in the program configuration directory. The user name
and password are obfuscated so they cannot be read directly in the file,
but they can be read from CCDciel that otherwise cannot send you an
email. So be careful to not send this file to anyone, and be sure you
**not use an important email account** in this configuration.  
**It is strongly advised** you create a **low privilege** email account
to send this notifications.

Set the **SMTP server address** that accept outgoing request on the
**SMTP server port**. Check the corresponding box if the server use
**SSL/TLS** for the connection.  
Indicate the **User name** and **Password** to connect to this server,
and the sender **From email address** that is generally the same as the
user name.  
Finally indicate the **Destination address** that will receive the
message. If you prefer to receive the messages on your phone, this
destination address can be an email to sms gateway.

You can test this configuration with the button **Send test email**.
This show a message if the email can be send or if there is connection
error to the server. If the email is send successfully look at the
destination mailbox for the message. Do not forget to also look at the
Spam box.

Then select the notifications you want to receive. It is probably best
to start with all the notifications, then remove the “Sequence normal
end” if you want to receive only error notifications.

#### Voice notification

When you stay near the telescope during the capture it can be good to be
alerted by some sound if something require your attention. For this case
CCDciel can spell the message that are normally only show on screen.

You can configure the kind of message you want to ear from the **Voice
configuration** tab.

A **Test** button allow to be sure the voice spelling is working and let
you adjust the sound volume with the computer settings.
