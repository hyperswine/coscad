union() {
  union() {
    hull() {
      cylinder(h = 1, r = 7);
      translate([0, 0, 1]) {
        cylinder(h = 16, r = 6);
      }
    }
    translate([0, 0, 17]) {
      cylinder(h = 6.8, r = 4);
    }
  }
  translate([0, 0, 23.8]) {
    cylinder(h = 0.6, r1 = 4, r2 = 3.4);
  }
}
$fn = 50;