difference() {
  union() {
    union() {
      union() {
        cylinder(h = 0.6, r = 9);
        translate([0, 0, 0.6]) {
          cylinder(h = 2.1, r1 = 9, r2 = 6.9);
        }
      }
      translate([0, 0, 2.7]) {
        cylinder(h = 2.1, r1 = 6.9, r2 = 9);
      }
    }
    translate([0, 0, 4.8]) {
      cylinder(h = 0.6, r = 9);
    }
  }
  translate([0, 0, -5]) {
    cylinder(h = 20, r = 4.2);
  }
}
$fn = 50;