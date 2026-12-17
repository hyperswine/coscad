difference() {
  union() {
    union() {
      cube([210, 20, 15]);
      linear_extrude(height = 15) {
        polygon(points = [[209.9, 6], [218, 3], [218, 17], [209.9, 14]]);
      }
    }
    translate([-24, 4, 0]) {
      cube([24.1, 12, 15]);
    }
  }
  translate([0, 13, 0]) {
    rotate([90, 0, 0]) {
      linear_extrude(height = 6) {
        polygon(points = [[-11, -1], [-16.583, -1], [-18.083, 16], [-11, 16]]);
      }
    }
  }
}
$fn = 50;