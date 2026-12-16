_NO_ARG = [true,[123232345],false];
module move(v=[0,0,0], p) {
req_children($children);
assert(!is_string(v),"Module form of `move()` does not accept string `v` arguments");
assert(is_undef(p), "Module form `move()` does not accept p= argument.");
assert(is_vector(v) && (len(v)==3 || len(v)==2), "Invalid value for `v`")
translate(point3d(v)) children();
}
function move(v=[0,0,0], p=_NO_ARG) =
is_string(v) ? (
assert(is_vnf(p) || is_path(p),"String movements only work with point lists and VNFs")
let(
center = v=="centroid" ? centroid(p)
: v=="mean" ? mean(p)
: v=="box" ? mean(pointlist_bounds(p))
: assert(false,str("Unknown string movement ",v))
)
move(-center,p=p)
)
:
assert(is_vector(v) && (len(v)==3 || len(v)==2), "Invalid value for `v`")
let(
m = affine3d_translate(point3d(v))
)
p==_NO_ARG ? m : apply(m, p);
function translate(v=[0,0,0], p=_NO_ARG) = move(v=v, p=p);
module left(x=0, p) {
req_children($children);
assert(is_undef(p), "Module form `left()` does not accept p= argument.");
assert(is_finite(x), "Invalid number")
translate([-x,0,0]) children();
}
function left(x=0, p=_NO_ARG) =
assert(is_finite(x), "Invalid number")
move([-x,0,0],p=p);
module right(x=0, p) {
req_children($children);
assert(is_undef(p), "Module form `right()` does not accept p= argument.");
assert(is_finite(x), "Invalid number")
translate([x,0,0]) children();
}
function right(x=0, p=_NO_ARG) =
assert(is_finite(x), "Invalid number")
move([x,0,0],p=p);
module xmove(x=0, p) {
req_children($children);
assert(is_undef(p), "Module form `xmove()` does not accept p= argument.");
assert(is_finite(x), "Invalid number")
translate([x,0,0]) children();
}
function xmove(x=0, p=_NO_ARG) =
assert(is_finite(x), "Invalid number")
move([x,0,0],p=p);
module fwd(y=0, p) {
req_children($children);
assert(is_undef(p), "Module form `fwd()` does not accept p= argument.");
assert(is_finite(y), "Invalid number")
translate([0,-y,0]) children();
}
function fwd(y=0, p=_NO_ARG) =
assert(is_finite(y), "Invalid number")
move([0,-y,0],p=p);
module back(y=0, p) {
req_children($children);
assert(is_undef(p), "Module form `back()` does not accept p= argument.");
assert(is_finite(y), "Invalid number")
translate([0,y,0]) children();
}
function back(y=0,p=_NO_ARG) =
assert(is_finite(y), "Invalid number")
move([0,y,0],p=p);
module ymove(y=0, p) {
req_children($children);
assert(is_undef(p), "Module form `ymove()` does not accept p= argument.");
assert(is_finite(y), "Invalid number")
translate([0,y,0]) children();
}
function ymove(y=0,p=_NO_ARG) =
assert(is_finite(y), "Invalid number")
move([0,y,0],p=p);
module down(z=0, p) {
req_children($children);
assert(is_undef(p), "Module form `down()` does not accept p= argument.");
translate([0,0,-z]) children();
}
function down(z=0, p=_NO_ARG) =
assert(is_finite(z), "Invalid number")
move([0,0,-z],p=p);
module up(z=0, p) {
req_children($children);
assert(is_undef(p), "Module form `up()` does not accept p= argument.");
assert(is_finite(z), "Invalid number");
translate([0,0,z]) children();
}
function up(z=0, p=_NO_ARG) =
assert(is_finite(z), "Invalid number")
move([0,0,z],p=p);
module zmove(z=0, p) {
req_children($children);
assert(is_undef(p), "Module form `zmove()` does not accept p= argument.");
assert(is_finite(z), "Invalid number");
translate([0,0,z]) children();
}
function zmove(z=0, p=_NO_ARG) =
assert(is_finite(z), "Invalid number")
move([0,0,z],p=p);
module rot(a=0, v, cp, from, to, reverse=false)
{
req_children($children);
m = rot(a=a, v=v, cp=cp, from=from, to=to, reverse=reverse);
multmatrix(m) children();
}
function rot(a=0, v, cp, from, to, reverse=false, p=_NO_ARG) =
assert(is_undef(from)==is_undef(to), "from and to must be specified together.")
assert(is_undef(from) || is_vector(from, zero=false), "'from' must be a non-zero vector.")
assert(is_undef(to) || is_vector(to, zero=false), "'to' must be a non-zero vector.")
assert(is_undef(v) || is_vector(v, zero=false), "'v' must be a non-zero vector.")
assert(is_undef(cp) || is_vector(cp), "'cp' must be a vector.")
assert(is_finite(a) || is_vector(a), "'a' must be a finite scalar or a vector.")
assert(is_bool(reverse))
let(
m = let(
from = is_undef(from)? undef : point3d(from),
to = is_undef(to)? undef : point3d(to),
cp = is_undef(cp)? undef : point3d(cp),
m1 = !is_undef(from) ?
assert(is_num(a))
affine3d_rot_from_to(from,to) * affine3d_rot_by_axis(from,a)
: !is_undef(v)?
assert(is_num(a))
affine3d_rot_by_axis(v,a)
: is_num(a) ? affine3d_zrot(a)
: affine3d_zrot(a.z) * affine3d_yrot(a.y) * affine3d_xrot(a.x),
m2 = is_undef(cp)? m1 : (move(cp) * m1 * move(-cp)),
m3 = reverse? rot_inverse(m2) : m2
) m3
)
p==_NO_ARG ? m : apply(m, p);
module xrot(a=0, p, cp)
{
req_children($children);
assert(is_undef(p), "Module form `xrot()` does not accept p= argument.");
if (a==0) {
children();
} else if (!is_undef(cp)) {
translate(cp) rotate([a, 0, 0]) translate(-cp) children();
} else {
rotate([a, 0, 0]) children();
}
}
function xrot(a=0, p=_NO_ARG, cp) = rot([a,0,0], cp=cp, p=p);
module yrot(a=0, p, cp)
{
req_children($children);
assert(is_undef(p), "Module form `yrot()` does not accept p= argument.");
if (a==0) {
children();
} else if (!is_undef(cp)) {
translate(cp) rotate([0, a, 0]) translate(-cp) children();
} else {
rotate([0, a, 0]) children();
}
}
function yrot(a=0, p=_NO_ARG, cp) = rot([0,a,0], cp=cp, p=p);
module zrot(a=0, p, cp)
{
req_children($children);
assert(is_undef(p), "Module form `zrot()` does not accept p= argument.");
if (a==0) {
children();
} else if (!is_undef(cp)) {
translate(cp) rotate(a) translate(-cp) children();
} else {
rotate(a) children();
}
}
function zrot(a=0, p=_NO_ARG, cp) = rot(a, cp=cp, p=p);
module tilt(to, cp, reverse=false)
{
req_children($children);
m = rot(from=UP, to=to, cp=cp, reverse=reverse);
multmatrix(m) children();
}
function tilt(to, cp, reverse=false, p=_NO_ARG) =
assert(is_vector(to, zero=false), "'to' must be a non-zero vector.")
assert(is_undef(cp) || is_vector(cp), "'cp' must be a vector.")
assert(is_bool(reverse))
let( m = rot(from=UP, to=to, cp=cp, reverse=reverse) )
p==_NO_ARG ? m : apply(m, p);
function scale(v=1, p=_NO_ARG, cp=[0,0,0]) =
assert(is_num(v) || is_vector(v),"Invalid scale")
assert(p==_NO_ARG || is_list(p),"Invalid point list")
assert(is_vector(cp))
let(
v = is_num(v)? [v,v,v] : v,
m = cp==[0,0,0]
? affine3d_scale(v)
: affine3d_translate(point3d(cp))
* affine3d_scale(v)
* affine3d_translate(point3d(-cp))
)
p==_NO_ARG? m : apply(m, p) ;
module xscale(x=1, p, cp=0) {
req_children($children);
assert(is_undef(p), "Module form `xscale()` does not accept p= argument.");
cp = is_num(cp)? [cp,0,0] : cp;
if (cp == [0,0,0]) {
scale([x,1,1]) children();
} else {
translate(cp) scale([x,1,1]) translate(-cp) children();
}
}
function xscale(x=1, p=_NO_ARG, cp=0) =
assert(is_finite(x))
assert(p==_NO_ARG || is_list(p))
assert(is_finite(cp) || is_vector(cp))
let( cp = is_num(cp)? [cp,0,0] : cp )
scale([x,1,1], cp=cp, p=p);
module yscale(y=1, p, cp=0) {
req_children($children);
assert(is_undef(p), "Module form `yscale()` does not accept p= argument.");
cp = is_num(cp)? [0,cp,0] : cp;
if (cp == [0,0,0]) {
scale([1,y,1]) children();
} else {
translate(cp) scale([1,y,1]) translate(-cp) children();
}
}
function yscale(y=1, p=_NO_ARG, cp=0) =
assert(is_finite(y))
assert(p==_NO_ARG || is_list(p))
assert(is_finite(cp) || is_vector(cp))
let( cp = is_num(cp)? [0,cp,0] : cp )
scale([1,y,1], cp=cp, p=p);
module zscale(z=1, p, cp=0) {
req_children($children);
assert(is_undef(p), "Module form `zscale()` does not accept p= argument.");
cp = is_num(cp)? [0,0,cp] : cp;
if (cp == [0,0,0]) {
scale([1,1,z]) children();
} else {
translate(cp) scale([1,1,z]) translate(-cp) children();
}
}
function zscale(z=1, p=_NO_ARG, cp=0) =
assert(is_finite(z))
assert(is_undef(p) || is_list(p))
assert(is_finite(cp) || is_vector(cp))
let( cp = is_num(cp)? [0,0,cp] : cp )
scale([1,1,z], cp=cp, p=p);
function mirror(v, p=_NO_ARG) =
assert(is_vector(v))
assert(p==_NO_ARG || is_list(p),"Invalid pointlist")
let(m = len(v)==2? affine2d_mirror(v) : affine3d_mirror(v))
p==_NO_ARG? m : apply(m,p);
module xflip(p, x=0) {
req_children($children);
assert(is_undef(p), "Module form `zflip()` does not accept p= argument.");
translate([x,0,0])
mirror([1,0,0])
translate([-x,0,0]) children();
}
function xflip(p=_NO_ARG, x=0) =
assert(is_finite(x))
assert(p==_NO_ARG || is_list(p),"Invalid point list")
let( v = RIGHT )
x == 0 ? mirror(v,p=p) :
let(
cp = x * v,
m = move(cp) * mirror(v) * move(-cp)
)
p==_NO_ARG? m : apply(m, p);
module yflip(p, y=0) {
req_children($children);
assert(is_undef(p), "Module form `yflip()` does not accept p= argument.");
translate([0,y,0])
mirror([0,1,0])
translate([0,-y,0]) children();
}
function yflip(p=_NO_ARG, y=0) =
assert(is_finite(y))
assert(p==_NO_ARG || is_list(p),"Invalid point list")
let( v = BACK )
y == 0 ? mirror(v,p=p) :
let(
cp = y * v,
m = move(cp) * mirror(v) * move(-cp)
)
p==_NO_ARG? m : apply(m, p);
module zflip(p, z=0) {
req_children($children);
assert(is_undef(p), "Module form `zflip()` does not accept p= argument.");
translate([0,0,z])
mirror([0,0,1])
translate([0,0,-z]) children();
}
function zflip(p=_NO_ARG, z=0) =
assert(is_finite(z))
assert(p==_NO_ARG || is_list(p),"Invalid point list")
z==0? mirror([0,0,1],p=p) :
let(m = up(z) * mirror(UP) * down(z))
p==_NO_ARG? m : apply(m, p);
function frame_map(x,y,z, p=_NO_ARG, reverse=false) =
p != _NO_ARG
? apply(frame_map(x,y,z,reverse=reverse), p)
:
assert(num_defined([x,y,z])>=2, "Must define at least two inputs")
let(
xvalid = is_undef(x) || (is_vector(x) && len(x)==3),
yvalid = is_undef(y) || (is_vector(y) && len(y)==3),
zvalid = is_undef(z) || (is_vector(z) && len(z)==3)
)
assert(xvalid,"Input x must be a length 3 vector")
assert(yvalid,"Input y must be a length 3 vector")
assert(zvalid,"Input z must be a length 3 vector")
let(
x = is_undef(x)? undef : unit(x,RIGHT),
y = is_undef(y)? undef : unit(y,BACK),
z = is_undef(z)? undef : unit(z,UP),
map = is_undef(x)? [cross(y,z), y, z] :
is_undef(y)? [x, cross(z,x), z] :
is_undef(z)? [x, y, cross(x,y)] :
[x, y, z]
)
reverse? (
let(
ocheck = (
approx(map[0]*map[1],0) &&
approx(map[0]*map[2],0) &&
approx(map[1]*map[2],0)
)
)
assert(ocheck, "Inputs must be orthogonal when reverse==true")
[for (r=map) [for (c=r) c, 0], [0,0,0,1]]
) : [for (r=transpose(map)) [for (c=r) c, 0], [0,0,0,1]];
module frame_map(x,y,z,p,reverse=false)
{
req_children($children);
assert(is_undef(p), "Module form `frame_map()` does not accept p= argument.");
multmatrix(frame_map(x,y,z,reverse=reverse))
children();
}
module skew(p, sxy, sxz, syx, syz, szx, szy, axy, axz, ayx, ayz, azx, azy)
{
req_children($children);
assert(is_undef(p), "Module form `skew()` does not accept p= argument.");
mat = skew(
sxy=sxy, sxz=sxz, syx=syx, syz=syz, szx=szx, szy=szy,
axy=axy, axz=axz, ayx=ayx, ayz=ayz, azx=azx, azy=azy
);
multmatrix(mat) children();
}
function skew(p=_NO_ARG, sxy, sxz, syx, syz, szx, szy, axy, axz, ayx, ayz, azx, azy) =
assert(num_defined([sxy,axy]) < 2)
assert(num_defined([sxz,axz]) < 2)
assert(num_defined([syx,ayx]) < 2)
assert(num_defined([syz,ayz]) < 2)
assert(num_defined([szx,azx]) < 2)
assert(num_defined([szy,azy]) < 2)
assert(sxy==undef || is_finite(sxy))
assert(sxz==undef || is_finite(sxz))
assert(syx==undef || is_finite(syx))
assert(syz==undef || is_finite(syz))
assert(szx==undef || is_finite(szx))
assert(szy==undef || is_finite(szy))
assert(axy==undef || is_finite(axy))
assert(axz==undef || is_finite(axz))
assert(ayx==undef || is_finite(ayx))
assert(ayz==undef || is_finite(ayz))
assert(azx==undef || is_finite(azx))
assert(azy==undef || is_finite(azy))
let(
sxy = is_num(sxy)? sxy : is_num(axy)? tan(axy) : 0,
sxz = is_num(sxz)? sxz : is_num(axz)? tan(axz) : 0,
syx = is_num(syx)? syx : is_num(ayx)? tan(ayx) : 0,
syz = is_num(syz)? syz : is_num(ayz)? tan(ayz) : 0,
szx = is_num(szx)? szx : is_num(azx)? tan(azx) : 0,
szy = is_num(szy)? szy : is_num(azy)? tan(azy) : 0,
m = affine3d_skew(sxy=sxy, sxz=sxz, syx=syx, syz=syz, szx=szx, szy=szy)
)
p==_NO_ARG? m : apply(m, p);
function is_2d_transform(t) =
t[2][0]==0 && t[2][1]==0 && t[2][3]==0 && t[0][2] == 0 && t[1][2]==0 &&
(t[2][2]==1 || !(t[0][0]==1 && t[0][1]==0 && t[1][0]==0 && t[1][1]==1));
function apply(transform,points) =
points==[] ? []
: is_vector(points) ? _apply(transform, [points])[0]
: is_vnf(points) ?
let(
newvnf = [_apply(transform, points[0]), points[1]],
reverse = (len(transform)==len(transform[0])) && determinant(transform)<0
)
reverse ? vnf_reverse_faces(newvnf) : newvnf
: is_list(points) && is_list(points[0]) && is_vector(points[0][0])
? [for (x=points) _apply(transform,x)]
: _apply(transform,points);
function _apply(transform,points) =
assert(is_matrix(transform),"Invalid transformation matrix")
assert(is_matrix(points),"Invalid points list")
let(
tdim = len(transform[0])-1,
datadim = len(points[0])
)
assert(len(transform)==tdim || len(transform)-1==tdim, "transform matrix height not compatible with width")
assert(datadim==2 || datadim==3,"Data must be 2D or 3D")
let(
scale = len(transform)==tdim ? 1 : transform[tdim][tdim],
matrix = [for(i=[0:1:tdim]) [for(j=[0:1:datadim-1]) transform[j][i]]] / scale
)
tdim==datadim ? [for(p=points) concat(p,1)] * matrix
: tdim == 3 && datadim == 2 ?
assert(is_2d_transform(transform), str("Transforms is 3D and acts on Z, but points are 2D"))
[for(p=points) concat(p,[0,1])]*matrix
: assert(false, str("Unsupported combination: ",len(transform),"x",len(transform[0])," transform (dimension ",tdim,
"), data of dimension ",datadim));
$transform = IDENT;
module translate(v)
{
$transform = $transform * (is_vector(v) && (len(v)==2 || len(v)==3) ? affine3d_translate(point3d(v)) : IDENT);
_translate(v) children();
}
module rotate(a,v)
{
rot3 = is_finite(a) && is_vector(v) && (len(v)==2 || len(v)==3) ? affine3d_rot_by_axis(v,a)
: is_finite(a) ? affine3d_zrot(a)
: same_shape(a,[0]) ? affine3d_xrot(a.x)
: same_shape(a,[0,0]) ? affine3d_yrot(a.y)*affine3d_xrot(a.x)
: same_shape(a,[0,0,0])? affine3d_zrot(a.z)*affine3d_yrot(a.y)*affine3d_xrot(a.x)
: IDENT;
$transform = $transform * rot3;
_rotate(a=a,v=v) children();
}
module scale(v)
{
s3 = is_finite(v) ? affine3d_scale([v,v,v])
: is_vector(v) ? affine3d_scale(v)
: IDENT;
$transform = $transform * s3;
_scale(v) children();
}
module multmatrix(m)
{
m3 = !is_matrix(m) ? IDENT
: len(m)>0 && len(m)<=4 && len(m[0])>0 && len(m[0])<=4 ? submatrix_set(IDENT, m)
: IDENT;
$transform = $transform * m3;
_multmatrix(m) children();
}
