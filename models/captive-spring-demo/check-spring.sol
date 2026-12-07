# Check extrusion coverage of the spiral centreline at all six strip layers.
# The checker is models/lib/spring-check.sol. Run from the CoScad root or this
# directory: sol check-spring.sol
C = use "../lib/spring-check".
> C.check {model = "models/captive-spring-demo", marker = "check-spring.sol",
    spiralX = 36.0, spiralR0 = 3.0, spiralGrow = 7.0, anchorX = 11.0,
    anchorBore = 1.55, hubTestX = 39.0, anchorTestX = 23.2}.
