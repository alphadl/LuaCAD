function affine2d_identity() = ident(3);
function affine2d_translate(v=[0,0]) =
assert(is_vector(v),2)
[
[1, 0, v.x],
[0, 1, v.y],
[0 ,0,   1]
];
function affine2d_scale(v=[1,1]) =
assert(is_vector(v,2))
[
[v.x,   0, 0],
[  0, v.y, 0],
[  0,   0, 1]
];
function affine2d_zrot(ang=0) =
assert(is_finite(ang))
[
[cos(ang), -sin(ang), 0],
[sin(ang),  cos(ang), 0],
[       0,         0, 1]
];
function affine2d_mirror(v) =
assert(is_vector(v,2))
let(v=unit(point2d(v)), a=v.x, b=v.y)
[
[1-2*a*a, 0-2*a*b, 0],
[0-2*a*b, 1-2*b*b, 0],
[      0,       0, 1]
];
function affine2d_skew(xa=0, ya=0) =
assert(is_finite(xa))
assert(is_finite(ya))
[
[1,       tan(xa), 0],
[tan(ya), 1,       0],
[0,       0,       1]
];
function affine3d_identity() = ident(4);
function affine3d_translate(v=[0,0,0]) =
assert(is_list(v))
let( v = [for (i=[0:2]) default(v[i],0)] )
[
[1, 0, 0, v.x],
[0, 1, 0, v.y],
[0, 0, 1, v.z],
[0 ,0, 0,   1]
];
function affine3d_scale(v=[1,1,1]) =
assert(is_list(v))
let( v = [for (i=[0:2]) default(v[i],1)] )
[
[v.x,   0,   0, 0],
[  0, v.y,   0, 0],
[  0,   0, v.z, 0],
[  0,   0,   0, 1]
];
function affine3d_xrot(ang=0) =
assert(is_finite(ang))
[
[1,        0,         0,   0],
[0, cos(ang), -sin(ang),   0],
[0, sin(ang),  cos(ang),   0],
[0,        0,         0,   1]
];
function affine3d_yrot(ang=0) =
assert(is_finite(ang))
[
[ cos(ang), 0, sin(ang),   0],
[        0, 1,        0,   0],
[-sin(ang), 0, cos(ang),   0],
[        0, 0,        0,   1]
];
function affine3d_zrot(ang=0) =
assert(is_finite(ang))
[
[cos(ang), -sin(ang), 0, 0],
[sin(ang),  cos(ang), 0, 0],
[       0,         0, 1, 0],
[       0,         0, 0, 1]
];
function affine3d_rot_by_axis(u=UP, ang=0) =
assert(is_finite(ang))
assert(is_vector(u,3))
approx(ang,0)? affine3d_identity() :
let(
u = unit(u),
c = cos(ang),
c2 = 1-c,
s = sin(ang)
) [
[u.x*u.x*c2+c    , u.x*u.y*c2-u.z*s, u.x*u.z*c2+u.y*s, 0],
[u.y*u.x*c2+u.z*s, u.y*u.y*c2+c    , u.y*u.z*c2-u.x*s, 0],
[u.z*u.x*c2-u.y*s, u.z*u.y*c2+u.x*s, u.z*u.z*c2+c    , 0],
[               0,                0,                0, 1]
];
function affine3d_rot_from_to(from, to) =
assert(is_vector(from))
assert(is_vector(to))
assert(len(from)==len(to))
let(
from = unit(point3d(from)),
to = unit(point3d(to))
) approx(from,to)? affine3d_identity() :
from.z==0 && to.z==0 ?  affine3d_zrot(v_theta(point2d(to)) - v_theta(point2d(from)))
:
let(
u = vector_axis(from,to),
ang = vector_angle(from,to),
c = cos(ang),
c2 = 1-c,
s = sin(ang)
) [
[u.x*u.x*c2+c    , u.x*u.y*c2-u.z*s, u.x*u.z*c2+u.y*s, 0],
[u.y*u.x*c2+u.z*s, u.y*u.y*c2+c    , u.y*u.z*c2-u.x*s, 0],
[u.z*u.x*c2-u.y*s, u.z*u.y*c2+u.x*s, u.z*u.z*c2+c    , 0],
[               0,                0,                0, 1]
];
function affine3d_mirror(v) =
assert(is_vector(v))
let(
v=unit(point3d(v)),
a=v.x, b=v.y, c=v.z
) [
[1-2*a*a,  -2*a*b,  -2*a*c, 0],
[ -2*b*a, 1-2*b*b,  -2*b*c, 0],
[ -2*c*a,  -2*c*b, 1-2*c*c, 0],
[      0,       0,       0, 1]
];
function affine3d_skew(sxy=0, sxz=0, syx=0, syz=0, szx=0, szy=0) = [
[  1, sxy, sxz, 0],
[syx,   1, syz, 0],
[szx, szy,   1, 0],
[  0,   0,   0, 1]
];
function affine3d_skew_xy(xa=0, ya=0) =
assert(is_finite(xa))
assert(is_finite(ya))
[
[      1, tan(xa), 0, 0],
[tan(ya),       1, 0, 0],
[      0,       0, 1, 0],
[      0,       0, 0, 1]
];
function affine3d_skew_xz(xa=0, za=0) =
assert(is_finite(xa))
assert(is_finite(za))
[
[      1, 0, tan(xa), 0],
[      0, 1,       0, 0],
[tan(za), 0,       1, 0],
[      0, 0,       0, 1]
];
function affine3d_skew_yz(ya=0, za=0) =
assert(is_finite(ya))
assert(is_finite(za))
[
[1,       0,       0, 0],
[0,       1, tan(ya), 0],
[0, tan(za),       1, 0],
[0,       0,       0, 1]
];
