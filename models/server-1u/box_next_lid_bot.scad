union() {
  cube([220, 200, 2]);
  translate([3.3, 3.3, 2]) {
    difference() {
      cube([213.4, 193.4, 3]);
      translate([2, 2, -1]) {
        cube([209.4, 189.4, 5]);
      }
    }
  }
}
$fn = 50;