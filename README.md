# AOC2026

## Build

Run `$ cabal build` to build the project
## Documentation

Run `$ cabal run`

## Commentary

I had a bit of difficulty with day7 part2 - as did a lot of people.
But eventually I found a simple way to represent linear equations and this 
made made the substitution/elimination reasonably easy.

Day8 was getting complicated until I had a walk round and thought of
using the brute force of the first part to avoid all the complications
when the password might overlap the string extensions and you might
have to split the password in 2.
