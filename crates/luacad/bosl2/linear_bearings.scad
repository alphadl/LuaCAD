include <screws.scad>
module linear_bearing_housing(d=15, l=24, tab=8, gap=5, wall=3, tabwall=5, screwsize=3, anchor=BOTTOM, spin=0, orient=UP)
{
od = d+2*wall;
ogap = gap+2*tabwall;
tabh = tab/2+od/2*sqrt(2)-ogap/2-1;
h = od+tab/2;
anchors = [
named_anchor("axis", [0,0,-tab/2/2]),
named_anchor("screw", [0,2-ogap/2,tabh-tab/2/2],FWD),
named_anchor("nut", [0,ogap/2-2,tabh-tab/2/2],FWD)
];
attachable(anchor,spin,orient, size=[l, od, h], anchors=anchors) {
down(tab/2/2)
difference() {
union() {
zrot(90) teardrop(r=od/2,h=l);
cube([l,od,od/2], anchor=TOP);
cube([l,ogap,od/2+tab/2], anchor=BOTTOM);
}
zrot(90) teardrop(r=d/2,h=l+0.05);
cube([l+0.05,gap,od], anchor=BOTTOM);
up(tabh) {
screwsize = is_string(screwsize)? screwsize : str("M",screwsize);
fwd(ogap/2-2+0.01)
screw_hole(str(screwsize,",",ogap), head="socket", counterbore=3, anchor="head_bot", orient=FWD, $fn=12);
back(ogap/2-2+0.01)
nut_trap_inline(tabwall, screwsize, orient=BACK);
}
}
children();
}
}
module linear_bearing(l, od=15, id=8, length, anchor=CTR, spin=0, orient=UP) {
l = first_defined([l, length, 24]);
attachable(anchor,spin,orient, d=od, l=l) {
color("silver") {
tube(id=id, od=od, l=l-1);
tube(id=od-1, od=od, l=l);
tube(id=id, od=id+1, l=l);
tube(id=id+2, od=od-2, l=l);
}
children();
}
}
module lmXuu_housing(size=8, tab=7, gap=5, wall=3, tabwall=5, screwsize=3, anchor=BOTTOM, spin=0, orient=UP)
{
info = lmXuu_info(size);
d = info[0];
l = info[1];
linear_bearing_housing(d=d, l=l, tab=tab, gap=gap, wall=wall, tabwall=tabwall, screwsize=screwsize, orient=orient, spin=spin, anchor=anchor) children();
}
module lmXuu_bearing(size=8, anchor=CTR, spin=0, orient=UP) {
info = lmXuu_info(size);
linear_bearing(l=info[1], id=size, od=info[0], anchor=anchor, spin=spin, orient=orient) children();
}
function lmXuu_info(size) =
let(
data = [
[  4,   8,  12],
[  5,  10,  15],
[  6,  12,  19],
[  8,  15,  24],
[ 10,  19,  29],
[ 12,  21,  30],
[ 13,  23,  32],
[ 16,  28,  37],
[ 20,  32,  42],
[ 25,  40,  59],
[ 30,  45,  64],
[ 35,  52,  70],
[ 40,  60,  80],
[ 50,  80, 100],
[ 60,  90, 110],
[ 80, 120, 140],
[100, 150, 175],
],
found = search([size], data, 1)[0]
)
assert(found!=[], str("Unsupported lmXuu linear bearing size: ", size))
select(data[found], 1, -1);
