# yampa-arcade-brick

This is an implementation of _Yampa Arcade_[^1] (which is an implementation of
_Space Invaders_ using the Yampa FRP library) with the terminal UI library
[brick](https://hackage.haskell.org/package/brick) as the graphics backend. Only
`IdentityList.hs` was borrowed directly from the Yampa Arcade source and only
the paper was used as a reference for everything else.

Click with the left mouse button to shoot and click with the right mouse button
to move.

[^1]: Antony Courtney, Henrik Nilsson, and John Peterson. 2003. The Yampa arcade. In Proceedings of the 2003 ACM SIGPLAN workshop on Haskell (Haskell '03). Association for Computing Machinery, New York, NY, USA, 7–18. https://doi.org/10.1145/871895.871897

## Build

Run `$ cabal build` to build the game and `$ cabal run` to play it.
