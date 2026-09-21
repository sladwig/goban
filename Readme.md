Goban
=====

A Go Board implemented in Elm, with ambitious goals and functional features.

This project arouse from the need to record Go games while playing Go with my brother. There are already great tools out there one of my favorite being Sabaki, but I still miss some features and conveniences in managing games, also I was looking for a side project to work on in Elm.

This is way from done, but it's functional and is being used almost daily, and thus development will continue.

See Todo for planned features and current progress.


Development
===========

Install dependencies with `yarn install`, then start the app with `yarn dev`.
The development server connects to `ws://localhost:3000/cable/` by default.
Set `VITE_CABLE_URL` to use a different ActionCable endpoint.


Thanks
======

Thanks to Jordan Ryan Reuter (@jreut) on whose elm-go project, this project was initially based on.
