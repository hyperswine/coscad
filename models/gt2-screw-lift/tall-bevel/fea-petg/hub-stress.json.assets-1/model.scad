difference() {
  union() {
    union() {
      union() {
        union() {
          union() {
            union() {
              cylinder(h = 11, r = 7.909698722, $fn = 6);
              union() {
                cylinder(h = 12.25, r = 6.85);
                translate([0, 0, 12.25]) {
                  cylinder(h = 2.35, r1 = 6.85, r2 = 4.5);
                }
              }
            }
            translate([0, 0, -0.5]) {
              cylinder(h = 0.3, r = 10);
            }
          }
          translate([0, 0, -2.4]) {
            cylinder(h = 1.9, r1 = 8.1, r2 = 10);
          }
        }
        translate([0, 0, -6.6]) {
          cylinder(h = 6.7, r = 7.909698722, $fn = 6);
        }
      }
      translate([0, 0, -9.5]) {
        cylinder(h = 2.9, r1 = 5, r2 = 7.9);
      }
    }
    translate([0, 0, -24.7]) {
      cylinder(h = 15.3, r = 5);
    }
  }
  rotate_extrude(angle = 360) {
    polygon(points = [[3.7, -15.1], [6, -15.1], [6, -10.6], [5, -10.6], [3.7, -11.9]]);
  }
}
$fn = 50;