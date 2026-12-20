include <BOSL2/std.scad>

difference() {
  difference() {
    union() {
      difference() {
        cylinder(h = 8, r = 20);
        union() {
          translate([20, 0, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([19.318516526, 5.176380902, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([17.320508076, 10, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([14.142135624, 14.142135624, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([10, 17.320508076, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([5.176380902, 19.318516526, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([0, 20, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-5.176380902, 19.318516526, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-10, 17.320508076, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-14.142135624, 14.142135624, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-17.320508076, 10, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-19.318516526, 5.176380902, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-20, 0, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-19.318516526, -5.176380902, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-17.320508076, -10, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-14.142135624, -14.142135624, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-10, -17.320508076, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([-5.176380902, -19.318516526, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([0, -20, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([5.176380902, -19.318516526, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([10, -17.320508076, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([14.142135624, -14.142135624, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([17.320508076, -10, 0]) {
            cylinder(h = 8, r = 1.6);
          }
          translate([19.318516526, -5.176380902, 0]) {
            cylinder(h = 8, r = 1.6);
          }
        }
      }
      translate([0, 0, 8]) {
        cylinder(h = 15.9, r = 7.852, $fn = 6);
      }
    }
    zcyl(r = 5.15, l = 60);
  }
  cylinder(h = 2.5, r = 6.5);
}
$fn = 50;