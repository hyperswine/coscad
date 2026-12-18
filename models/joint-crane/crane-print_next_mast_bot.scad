include <BOSL2/std.scad>

difference() {
  difference() {
    difference() {
      difference() {
        difference() {
          difference() {
            difference() {
              difference() {
                union() {
                  union() {
                    cylinder(h = 35, r = 15);
                    hull() {
                      translate([0, 0, 34]) {
                        cylinder(h = 1, r = 15);
                      }
                      translate([0, 0, 47.5]) {
                        cuboid([30, 26, 1]);
                      }
                    }
                  }
                  translate([0, 13, 0]) {
                    rotate([90, 0, 0]) {
                      linear_extrude(height = 26) {
                        polygon(points = [[-15, 47], [15, 47], [15, 132], [9, 142], [-8, 142], [-41, 136], [-41, 116], [-15, 90]]);
                      }
                    }
                  }
                }
                translate([0, 0, 98]) {
                  cuboid([80, 16, 100]);
                }
              }
              union() {
                cylinder(h = 34.4, r = 10.2);
                translate([0, 0, 34.4]) {
                  cylinder(h = 9, r1 = 10.2, r2 = 1.2);
                }
              }
            }
            translate([0, 0, 68]) {
              ycyl(r = 4.25, l = 40);
            }
          }
          translate([-4, 0, 95]) {
            ycyl(r = 4.3, l = 40);
          }
        }
        translate([0, 0, 132]) {
          ycyl(r = 4.3, l = 40);
        }
      }
      translate([-31.51, 0, 126.44]) {
        ycyl(r = 4.3, l = 40);
      }
    }
    translate([-27.71, 0, 116]) {
      ycyl(r = 4.3, l = 40);
    }
  }
  translate([-20.57, 0, 107.49]) {
    ycyl(r = 4.3, l = 40);
  }
}
$fn = 50;