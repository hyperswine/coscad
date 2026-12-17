difference() {
  difference() {
    union() {
      cube([216, 20, 15]);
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
  translate([0, 0, -1]) {
    linear_extrude(height = 17) {
      offset(r = 0.25) {
        polygon(points = [[217, 6], [216, 6], [208, 3], [208, 17], [216, 14], [217, 14]]);
      }
    }
  }
}
$fn = 50;