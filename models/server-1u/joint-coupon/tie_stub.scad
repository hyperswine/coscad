difference() {
  union() {
    translate([-30, 0, 0]) {
      cube([30, 15, 15]);
    }
    translate([-0.1, 1.5, 0]) {
      cube([24.1, 12, 15]);
    }
  }
  translate([0, 10.5, 0]) {
    rotate([90, 0, 0]) {
      linear_extrude(height = 6) {
        polygon(points = [[11, -1], [16.583, -1], [18.083, 16], [11, 16]]);
      }
    }
  }
}
$fn = 50;