difference() {
  difference() {
    cylinder(h = 2.2, r = 6.2);
    translate([0, 0, -2]) {
      cylinder(h = 10, r = 3.15);
    }
  }
  translate([0, -2.7, -2]) {
    cube([10, 5.4, 10]);
  }
}
$fn = 50;