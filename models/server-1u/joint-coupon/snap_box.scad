difference() {
  difference() {
    difference() {
      cube([40, 40, 14]);
      translate([3, 3, 2.4]) {
        cube([34, 34, 14]);
      }
    }
    translate([0, 26, 0]) {
      rotate([90, 0, 0]) {
        linear_extrude(height = 12) {
          polygon(points = [[3.1, 4.5], [2.4, 5.5], [3.1, 6.5]]);
        }
      }
    }
  }
  translate([0, 26, 0]) {
    rotate([90, 0, 0]) {
      linear_extrude(height = 12) {
        polygon(points = [[36.9, 4.5], [37.6, 5.5], [36.9, 6.5]]);
      }
    }
  }
}
$fn = 50;