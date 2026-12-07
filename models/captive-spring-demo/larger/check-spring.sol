# Check extrusion coverage of the larger spiral centreline at all six strip layers.
# The checker is models/lib/spring-check.sol. Run from the CoScad root or this
# directory: sol check-spring.sol
C = use "../../lib/spring-check".
> C.check {model = "models/captive-spring-demo/larger", marker = "check-spring.sol",
    spiralX = 54.0, spiralR0 = 4.5, spiralGrow = 10.5, anchorX = 16.5,
    anchorBore = 2.325, hubTestX = 58.5, anchorTestX = 34.8}.
