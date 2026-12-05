# Lights

A Clojure program to set your Hue lights to various, randomly generated color
palettes. Palettes shift continuously over time, trying to avoid becoming too
white. Great for cocktail parties, or "I'm not sure what I want right now".

[![A demonstration video of the lights program being triggered by presses of a wireless remote button](https://img.youtube.com/vi/SWW0u2QkY1s/0.jpg)](https://www.youtube.com/watch?v=SWW0u2QkY1s)

You can group bulbs by naming them (e.g.) "Hall light 1", "Hall light 2", ....
These lights will be identified as a cluster, and assigned similar colors.

You'll also find a v small implementation of part of the Hue v2 API in here,
and a surprisingly complete colorspace conversion library. Might be worth
pulling these out into other libraries later---if you'd like to do this, email
aphyr@aphyr.com

## Getting Started

This program stores state---what lighting control systems exist, how to talk to
them, and auxiliary information about the lights. This information lives in
`.config.edn`. It's written automatically by pairing commands, and at the end
of each program run---some clients need to keep track of a sequence number
across runs. This file contains auth tokens and cryptographic keys for your
lighting system, so keep it private.

## Discovery

To see what lighting devices are available, try `lein run discover`. This will
print out some information about available lights, without changing state.

## Pairing

To run this program, you need to pair it to one or more lighting controllers.

### Hue

To set up a connection to a Hue bridge, run `lein run pair-hue`. It'll
automatically discover a Hue bridge on your network, or you can pass a specific
IP:

```
lein run pair-hue --address 10.0.0.20
```

`pair-hue` will ask you to press your bridge's button, and generate credentials
used to interact with the lights. These credentials are saved in `.config.edn`
in the current directory; keep them secret.

### Smart and Green

[Smart and
Green](https://www.spacelighting.com/product-category/brands/smart-and-green/)
is a series of battery-powered color-changing LED lights. They speak Bluetooth
Low-Energy. On a Linux machine with [bluez](https://bluez.github.io/), we can
control these lights too.

**WARNING**: While this project is written by hand, the smartandgreen client is
entirely vibe-coded based on packet captures of the app. It might set your
lights on fire and steal your lunch money.

You'll need to reset each lamp before pairing it, which usually means holding a
button on the bottom for ten seconds, then releasing it. Then you can run:

```
lein run pair-sag
```

This will scan for the closest unpaired lamp, pair it, and make it blink.
You'll be asked to provide a friendly string name, like "Dinosaur Egg 2", so you
can tell them apart. It then repeats the process until no unapired lights
remain. The first paired lamp creates a mesh network, which will be used by the
remaining lights.

## Running

To set the lights once, taking 2 seconds to transition:

```
lein run once -i 2
```

To have a party:

```
lein run party
```

To change the lights every 5 seconds, run:

```
lein run party -i 5
```

To cap the maximum brightness at 60%, use `-b 50`.

If you want to call this from home-assistant or some other automation, it includes the world's tiniest web server. Use:

```
lein run serve -i 1
```

This listens on port 8946 for any request, which triggers the calculation of a
new palette, which is applied in 1 second. Great for making a button that gives
your house a random color scheme. If you need a little systemd file to run it,
use `lein uberjar` to build a fat jar, drop your `.config.edn` somewhere
useful, then make a daemon out with something like this in
`/etc/systemd/system/lights.service`:

```
[Unit]
Description=Daemon to control Hue lights
After=network.target

[Service]
User=lights
Group=lights
WorkingDirectory=/home/lights
ExecStart=/usr/bin/java -jar /home/lights/lights.jar serve -i 1

[Install]
WantedBy=multi-user.target
```

## Clusters

You can group your lights into *clusters* by naming them things like "Kitchen
Left" and "Kitchen Right", or "Hall 1", "Hall 2", or "Downstairs Bath A",
"Downstairs Bath B", etc. These clusters can have their brightness scaled, so
if you have a fixture with six lights together, and a nearby one with just 1,
the six-light cluster can be dimmer.

To list clusters, run `lein run clusters`. To configure a cluster, add a `:clusters` key to `.config.edn`:

```edn
{:user "B9lv1moLAVZ8BcL6GM1Rdo5aEM6JDA3BvppNYWMM",
 :address "10.0.0.165"
 :clusters {"Globular" {:brightness 0.2}}}
```

Ths makes the sum of lights named (e.g.) "Globular 1", "Globular 2", ...
generally one-fifth as bright as other lights.

Clusters with "Left" and "Right" get identical colors applied to both lights.

## Notes

The Hue API, as far as I can tell, only lets you update one light at a time.
This can mean any color scheme takes 5-10 seconds to apply. To work around
this, we create a zone called `global` with every light, and a scene, also
called `global`, which includes the state of every light. We update this scene
and recall it in order to set the lights. This is a little impolite, in that it
leaves global state sitting around on the Hue bridge, but the speedup is huge.

## License

Copyright © Kyle Kingsbury

Distributed under the Eclipse Public License either version 1.0 or (at
your option) any later version.
