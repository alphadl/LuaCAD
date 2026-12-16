_modhose_small_end = [
turtle([
"left", 90-38.5,
"arcsteps", 12,
"arcleft", 6.38493, 62.15,
"arcsteps", 4,
"arcleft", .5, 90+38.5-62.15,
"move", .76,
"left", 67.5,
"move", .47,
"left", 90-67.5,
"move", 4.165,
"right", 30,
"move", 2.1
],
state=[4.864,0]),
turtle([
"left", 90-41,
"arcsteps", 16,
"arcleft", 10.7407, 64.27,
"arcsteps", 4,
"arcleft", .5, 90+41-64.27,
"move", .95-.4,
"left", 45,
"move", .4*sqrt(2),
"left",45,
"move", 7.643-.4,
"right", 30,
"move", 4.06
],
state=[8.1, 0]),
turtle([
"left", 90-30.4,
"arcsteps", 16,
"arcleft", 13.99219,53,
"arcsteps", 4,
"arcleft", .47,90-53+30.4,
"move", .597,
"left",
"move", 9.908-1.905/tan(25) +3.81*cos(30),
"right", 25,
"move",1.905 /sin(25),
],
state=[11.989,0])
];
_modhose_big_end = [
turtle([
"left", 90-22,
"move", 6.5,
"left",.75,
"arcsteps", 8,
"arcleft", 6.5, 37.3,
"setdir",90,
"move", .21,
"right",
"move", 1.24,
"right", 45,
"move", .7835,
"right", 19,
"move", 1.05,
"setdir", -90,
"move", 1,
"right", 22,
"move", 8.76
],
state = [3.268,0]),
turtle([
"left",
"right", 22,
"move", 9,
"arcsteps", 8,
"arcleft", 11, 36.5,
"setdir",90,
"move",2-1.366,
"right",
"move",.91,
"arcsteps", 4,
"arcright", 1.25, 90,
"move", 2.2,
"arcsteps", 8,
"arcright", 13, 22.4,
"move", 8.73
],
state=[6.42154, 0]),
turtle([
"left", 90-22,
"move", 7.633,
"arcsteps", 16,
"arcleft", 13.77, 35.27,
"setdir", 90,
"move", 1.09,
"right",
"move",1.0177,
"right", 45,
"move", 1.009,
"right", 77.8-45,
"move", .3,
"arcright", 15.5, 34.2,
"move", 6.47
],
state=[9.90237,0])
];
_modhose_waist = [1.7698, 1.8251, 3.95998];
function modular_hose(size, type, clearance=0, waist_len, anchor=BOTTOM, spin=0,orient=UP) = no_function("modular_hose");
module modular_hose(size, type, clearance=0, waist_len, anchor=BOTTOM, spin=0,orient=UP)
{
clearance = force_list(clearance,2);
ind = search([size],[1/4, 1/2, 3/4])[0];
sbound =
assert(ind!=[], "Must specify size as 1/4, 1/2 or 3/4")
pointlist_bounds(_modhose_small_end[ind]);
bbound = pointlist_bounds(_modhose_big_end[ind]);
smallend =
assert(is_vector(clearance,2), "Clearance must be a scalar or length 2 vector")
move([-clearance[0],-sbound[0].y],p=_modhose_small_end[ind]);
bigend = move([clearance[1], -bbound[0].y], p=_modhose_big_end[ind]);
midlength = first_defined([waist_len, _modhose_waist[ind]]);
dummy = assert(midlength>=0,"midlength must be nonnegative");
goodtypes = ["small","big","segment","socket","ball"];
shape =
assert(in_list(type,goodtypes), str("type must be one of ",goodtypes))
type=="segment"? concat(back(midlength,p=smallend),yflip(p=bigend))
: type=="small" || type=="ball" ?
concat(back(midlength,p=smallend),
[[last(smallend).x,0],[ smallend[0].x,0]])
: concat( back(midlength,p=bigend),
[[last(bigend).x,0],[ bigend[0].x,0]]);
bounds = pointlist_bounds(shape);
center = mean(bounds);
attachable(anchor,spin,orient,l=bounds[1].y-bounds[0].y, r=bounds[1].x)
{
rotate_extrude(convexity=4)
polygon(fwd(center.y,p=shape));
children();
}
}
function modular_hose_radius(size, outer=false) =
let(
ind = search([size],[1/4, 1/2, 3/4])[0]
)
assert(ind!=[], "Must specify size as 1/4, 1/2 or 3/4")
let(
b = select(_modhose_big_end[ind], [0,-1]),
s = select(_modhose_small_end[ind], [0,-1])
)
outer ? b[1][0] : b[0][0];
