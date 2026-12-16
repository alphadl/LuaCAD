function point2d(p, fill=0) = assert(is_list(p)) [for (i=[0:1]) (p[i]==undef)? fill : p[i]];
function path2d(points) =
assert(is_path(points,dim=undef,fast=true),"Input to path2d is not a path")
let (result = points * concat(ident(2), repeat([0,0], len(points[0])-2)))
assert(is_def(result), "Invalid input to path2d")
result;
function point3d(p, fill=0) =
assert(is_list(p))
[for (i=[0:2]) (p[i]==undef)? fill : p[i]];
function path3d(points, fill=0) =
assert(is_num(fill))
assert(is_path(points, dim=undef, fast=true), "Input to path3d is not a path")
let (
change = len(points[0])-3,
M = change < 0? [[1,0,0],[0,1,0]] :
concat(ident(3), repeat([0,0,0],change)),
result = points*M
)
assert(is_def(result), "Input to path3d is invalid")
fill == 0 || change>=0 ? result : result + repeat([0,0,fill], len(result));
function point4d(p, fill=0) = assert(is_list(p))
[for (i=[0:3]) (p[i]==undef)? fill : p[i]];
function path4d(points, fill=0) =
assert(is_num(fill) || is_vector(fill))
assert(is_path(points, dim=undef, fast=true), "Input to path4d is not a path")
let (
change = len(points[0])-4,
M = change < 0 ? select(ident(4), 0, len(points[0])-1) :
concat(ident(4), repeat([0,0,0,0],change)),
result = points*M
)
assert(is_def(result), "Input to path4d is invalid")
fill == 0 || change >= 0 ? result :
let(
addition = is_list(fill) ? concat(0*points[0],fill) :
concat(0*points[0],repeat(fill,-change))
)
assert(len(addition) == 4, "Fill is the wrong length")
result + repeat(addition, len(result));
function polar_to_xy(r,theta) =
theta != undef
? assert(is_num(r) && is_num(theta), "Bad Arguments.")
[r*cos(theta), r*sin(theta)]
: assert(is_list(r), "Bad Arguments")
is_num(r.x)
? polar_to_xy(r.x, r.y)
: [for(p = r) polar_to_xy(p.x, p.y)];
function xy_to_polar(x, y) =
y != undef
? assert(is_num(x) && is_num(y), "Bad Arguments.")
[norm([x, y]), atan2(y, x)]
: assert(is_list(x), "Bad Arguments")
is_num(x.x)
? xy_to_polar(x.x, x.y)
: [for(p = x) xy_to_polar(p.x, p.y)];
function project_plane(plane,p) =
is_matrix(plane,3,3) && is_undef(p) ?
assert(!is_collinear(plane),"Points defining the plane must not be collinear")
let(
v = plane[2]-plane[0],
y = unit(plane[1]-plane[0]),
x = unit(v-(v*y)*y)
)
frame_map(x,y) * move(-plane[0])
: is_vector(plane,4) && is_undef(p) ?
assert(_valid_plane(plane), "Plane is not valid")
let(
n = point3d(plane),
cp = n * plane[3] / (n*n)
)
rot(from=n, to=UP) * move(-cp)
: is_path(plane,3) && is_undef(p) ?
assert(len(plane)>=3, "Need three points to define a plane")
let(plane = plane_from_points(plane))
assert(is_def(plane), "Point list is not coplanar")
project_plane(plane)
: assert(is_def(p), str("Invalid plane specification: ",plane))
is_vnf(p) ? [project_plane(plane,p[0]), p[1]]
: is_list(p) && is_list(p[0]) && is_vector(p[0][0],3) ?
[for(plist=p) project_plane(plane,plist)]
: assert(is_vector(p,3) || is_path(p,3),str("Data must be a 3D point, path, region, vnf or bezier patch",p))
is_matrix(plane,3,3) ?
assert(!is_collinear(plane),"Points defining the plane must not be collinear")
let(
v = plane[2]-plane[0],
y = unit(plane[1]-plane[0]),
x = unit(v-(v*y)*y)
) move(-plane[0],p) * transpose([x,y])
: is_vector(p) ? point2d(apply(project_plane(plane),p))
: path2d(apply(project_plane(plane),p));
function lift_plane(plane, p) =
is_matrix(plane,3,3) && is_undef(p) ?
let(
v = plane[2]-plane[0],
y = unit(plane[1]-plane[0]),
x = unit(v-(v*y)*y)
)
move(plane[0]) * frame_map(x,y,reverse=true)
: is_vector(plane,4) && is_undef(p) ?
assert(_valid_plane(plane), "Plane is not valid")
let(
n = point3d(plane),
cp = n * plane[3] / (n*n)
)
move(cp) * rot(from=UP, to=n)
: is_path(plane,3) && is_undef(p) ?
assert(len(plane)>=3, "Need three p to define a plane")
let(plane = plane_from_points(plane))
assert(is_def(plane), "Point list is not coplanar")
lift_plane(plane)
: is_vnf(p) ? [lift_plane(plane,p[0]), p[1]]
: is_list(p) && is_list(p[0]) && is_vector(p[0][0],3) ?
[for(plist=p) lift_plane(plane,plist)]
: assert(is_vector(p,2) || is_path(p,2),"Data must be a 2D point, path, region, vnf or bezier patch")
is_matrix(plane,3,3) ?
let(
v = plane[2]-plane[0],
y = unit(plane[1]-plane[0]),
x = unit(v-(v*y)*y)
) move(plane[0],p * [x,y])
: apply(lift_plane(plane),is_vector(p) ? point3d(p) : path3d(p));
function cylindrical_to_xyz(r,theta,z) =
theta != undef
? assert(is_num(r) && is_num(theta) && is_num(z), "Bad Arguments.")
[r*cos(theta), r*sin(theta), z]
: assert(is_list(r), "Bad Arguments")
is_num(r.x)
? cylindrical_to_xyz(r.x, r.y, r.z)
: [for(p = r) cylindrical_to_xyz(p.x, p.y, p.z)];
function xyz_to_cylindrical(x,y,z) =
y != undef
? assert(is_num(x) && is_num(y) && is_num(z), "Bad Arguments.")
[norm([x,y]), atan2(y,x), z]
: assert(is_list(x), "Bad Arguments")
is_num(x.x)
? xyz_to_cylindrical(x.x, x.y, x.z)
: [for(p = x) xyz_to_cylindrical(p.x, p.y, p.z)];
function spherical_to_xyz(r,theta,phi) =
theta != undef
? assert(is_num(r) && is_num(theta) && is_num(phi), "Bad Arguments.")
r*[cos(theta)*sin(phi), sin(theta)*sin(phi), cos(phi)]
: assert(is_list(r), "Bad Arguments")
is_num(r.x)
? spherical_to_xyz(r.x, r.y, r.z)
: [for(p = r) spherical_to_xyz(p.x, p.y, p.z)];
function xyz_to_spherical(x,y,z) =
y != undef
? assert(is_num(x) && is_num(y) && is_num(z), "Bad Arguments.")
[norm([x,y,z]), atan2(y,x), atan2(norm([x,y]),z)]
: assert(is_list(x), "Bad Arguments")
is_num(x.x)
? xyz_to_spherical(x.x, x.y, x.z)
: [for(p = x) xyz_to_spherical(p.x, p.y, p.z)];
function altaz_to_xyz(alt,az,r) =
az != undef
? assert(is_num(alt) && is_num(az) && is_num(r), "Bad Arguments.")
r*[cos(90-az)*cos(alt), sin(90-az)*cos(alt), sin(alt)]
: assert(is_list(alt), "Bad Arguments")
is_num(alt.x)
? altaz_to_xyz(alt.x, alt.y, alt.z)
: [for(p = alt) altaz_to_xyz(p.x, p.y, p.z)];
function xyz_to_altaz(x,y,z) =
y != undef
? assert(is_num(x) && is_num(y) && is_num(z), "Bad Arguments.")
[atan2(z,norm([x,y])), atan2(x,y), norm([x,y,z])]
: assert(is_list(x), "Bad Arguments")
is_num(x.x)
? xyz_to_altaz(x.x, x.y, x.z)
: [for(p = x) xyz_to_altaz(p.x, p.y, p.z)];
