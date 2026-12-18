union() {
  union() {
    cylinder(h = 2.5, r = 6.5);
    translate([0, 0, 2.5]) {
      cylinder(h = 11.1, r = 4);
    }
  }
  translate([0, 0, 13.6]) {
    cylinder(h = 0.6, r1 = 4, r2 = 3.4);
  }
}
$fn = 50;