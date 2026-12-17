union() {
  union() {
    cube([20, 30, 2.4]);
    translate([14, 0, 0]) {
      cube([6, 30, 25]);
    }
  }
  linear_extrude(height = 23) {
    polygon(points = [[19.9, 11], [23, 9], [23, 21], [19.9, 19]]);
  }
}
$fn = 50;