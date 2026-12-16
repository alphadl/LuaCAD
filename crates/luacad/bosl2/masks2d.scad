function _inset_corner(corner, mask_angle, inset, excess, flat_top) =
let(
vertex = [inset.x/sin(mask_angle)+inset.y/tan(mask_angle), inset.y],
corner = move(vertex, corner),
outside = [
[corner[2].x,-excess],
[-(excess)/tan(mask_angle/2), -excess],
if (!flat_top) corner[0] + polar_to_xy(inset.x+excess,90+mask_angle),
if (flat_top) corner[0] - [(excess+inset.x)/sin(mask_angle),0]
]
)
[outside, corner];
module mask2d_roundover(r, inset=0, mask_angle=90, excess=0.01, flat_top, d, h, height, cut, quarter_round=false, joint, anchor=CENTER,spin=0) {
path = mask2d_roundover(r=r, d=d, h=h, height=height, cut=cut, joint=joint, inset=inset,
flat_top=flat_top, mask_angle=mask_angle, excess=excess, quarter_round=quarter_round);
attachable(anchor,spin, two_d=true, path=path) {
polygon(path);
children();
}
}
function mask2d_roundover(r, inset=0, mask_angle=90, excess=0.01, flat_top, quarter_round=false, d, h, height, cut, joint, anchor=CENTER, spin=0) =
assert(one_defined([r,height,d,h,cut,joint],"r,height,d,h,cut,joint"))
assert(all_nonnegative([excess]), "excess must be a nonnegative value")
assert(is_finite(mask_angle) && mask_angle>0 && mask_angle<180)
assert(is_finite(inset)||is_vector(inset,2))
assert(is_bool(quarter_round))
let(flat_top=default(flat_top, quarter_round))
assert(is_bool(flat_top))
let(
inset = is_list(inset)? inset : [inset,inset],
r = get_radius(r=r,d=d,dflt=undef),
dummy2=assert(is_def(r) || !quarter_round,"Must give r / d when quarter_round is true"),
h = u_add(one_defined([h,height],"h,hight",dflt=undef),flat_top || mask_angle>=90?0:-inset.x*cos(mask_angle)),
jr = is_def(h) ? assert(all_positive([h]), "height / h must be larger than y inset")
h/sin(mask_angle)*[1,tan(mask_angle/2)]
: is_def(r) ?  assert(all_positive([r]), "r / d must be a positive value")
[r/tan(mask_angle/2), r]
: is_def(joint) ? assert(all_positive([joint]), "joint must be a positive value")
joint*[1, tan(mask_angle/2)]
: assert(all_positive([cut]),"cut must be a positive value")
let(circ_radius=cut/(1/sin(mask_angle/2)-1))
[circ_radius/tan(mask_angle/2), circ_radius],
dist=jr[0],
radius=jr[1],
quarter_round_top = approx(mask_angle,90) ? 0
: radius/tan(mask_angle),
extra = radius/20,
quarter_round_shift = !quarter_round || mask_angle<=90 ? 0
: radius/sin(180-mask_angle)-radius+extra,
outside_corner = _inset_corner(
quarter_round ?
[
[quarter_round_top,radius],
[0,0],
[radius+quarter_round_top+quarter_round_shift,0]
]
:
[
dist*[cos(mask_angle),sin(mask_angle)],
[0,0],
[dist,0]
],
mask_angle, inset, excess, flat_top),
cornerpath = !quarter_round ? outside_corner[1]
: mask_angle<=90 ? outside_corner[1]+[[0,0],[quarter_round_top,0],[0,0]]
: [ outside_corner[1][0]+[quarter_round_shift,0],
[outside_corner[1][0].x+quarter_round_shift,inset.y],
outside_corner[1][2]
],
dummy=assert(last(cornerpath).x>=0,str("inset.y is too large to fit roundover at angle ",mask_angle)),
path = deduplicate([
each outside_corner[0],
outside_corner[1][0],
each arc(corner=cornerpath, r=radius),
outside_corner[1][2]
]
,closed=true)
) reorient(anchor,spin, two_d=true, path=path, extent=false, p=path);
function mask2d_teardrop(r, angle=45, inset=[0,0], mask_angle=90, excess=0.01, flat_top=false, d, h, height, cut, joint, anchor=CENTER, spin=0) =
assert(one_defined([r,height,d,h,cut,joint],"r,height,d,h,cut,joint"))
assert(is_finite(angle) && angle>mask_angle-90 && angle<90)
assert(is_finite(mask_angle) && mask_angle>0 && mask_angle<180)
assert(all_nonnegative([excess]), "excess must be a nonnegative value")
assert(is_finite(inset)||is_vector(inset,2))
assert(is_bool(flat_top))
let(
inset = is_list(inset)? inset : [inset,inset],
r = get_radius(r=r,d=d,dflt=undef),
h = one_defined([h,height],"h,hight",dflt=undef),
jr = is_def(h) ? assert(all_positive([h]), "height / h must be a positive value")
(flat_top ? (h+inset.x*cos(mask_angle))/sin(mask_angle)*[1,tan(mask_angle/2)]
: h/sin(mask_angle)*[1,tan(mask_angle/2)])
: is_def(r) ?  assert(all_positive([r]), "r / d must be a positive value")
[r/tan(mask_angle/2), r]
: is_def(joint) ? assert(all_positive([joint]), "joint must be a positive value")
joint*[1, tan(mask_angle/2)]
: assert(all_positive([cut]),"cut must be a positive value")
let(circ_radius=cut/(1/sin(mask_angle/2)-1))
[circ_radius/tan(mask_angle/2), circ_radius],
dist=jr[0],
radius=jr[1],
outside_corner = _inset_corner(
[
dist*[cos(mask_angle),sin(mask_angle)],
[0,0],
[dist,0]
],
mask_angle, inset, excess, flat_top),
arcpts = arc(r=radius, corner=outside_corner[1]),
arcpts2 = [
for (i = idx(arcpts))
if(i==0 || v_theta(arcpts[i]-arcpts[i-1]) <= angle-90)
arcpts[i]
],
line1 = [last(arcpts2), last(arcpts2) + polar_to_xy(1, angle-90)],
line2 = [[0,inset.y], [100,inset.y]],
ipt = line_intersection(line1,line2),
path = deduplicate([
[ipt.x, -excess],
each select(outside_corner[0],1,-1),
each arcpts2,
ipt
], closed=true)
) reorient(anchor,spin, two_d=true, path=path, extent=false, p=path);
module mask2d_teardrop(r, angle=45, mask_angle=90, excess=0.01, inset=0, flat_top=false, height, d, h, cut, joint, anchor=CENTER, spin=0) {
path = mask2d_teardrop(r=r, d=d, h=h, height=height, flat_top=flat_top, cut=cut, joint=joint, angle=angle,inset=inset, mask_angle=mask_angle, excess=excess);
attachable(anchor,spin, two_d=true, path=path) {
polygon(path);
children();
}
}
module mask2d_cove(r, inset=0, mask_angle=90, excess=0.01, flat_top, bulge, d, h, height, quarter_round=false, anchor=CENTER, spin=0) {
path = mask2d_cove(r=r, d=d, h=h, height=height, bulge=bulge, flat_top=flat_top, quarter_round=quarter_round, inset=inset, mask_angle=mask_angle, excess=excess);
attachable(anchor,spin, two_d=true, path=path) {
polygon(path);
children();
}
}
function mask2d_cove(r, inset=0, mask_angle=90, excess=0.01, flat_top, d, h, height,bulge, quarter_round=false, anchor=CENTER, spin=0) =
assert(one_defined([r,d,h,height],"r,d,h,height"))
assert(is_finite(mask_angle) && mask_angle>0 && mask_angle<180)
assert(is_finite(excess))
assert(is_finite(inset)||(is_vector(inset)&&len(inset)==2))
assert(is_bool(quarter_round))
let(flat_top=default(flat_top,quarter_round))
assert(is_bool(flat_top))
assert(is_undef(bulge) || all_positive([bulge]),"bulge must be a positive value")
let(
inset = force_list(inset,2),
r = get_radius(r=r,d=d,dflt=undef),
h = u_add(one_defined([h,height],"h,hight",dflt=undef),flat_top || mask_angle>=90?0:-inset.x*cos(mask_angle)),
radius = is_def(h) ? assert(all_positive([h]), "height / h must be a larger than y inset")
!bulge && (quarter_round || mask_angle>90) ? h-inset.y
: h/sin(mask_angle)
: assert(all_positive([r]), "r / d must be a positive value") r,
quarter_round_ofs = quarter_round ? radius/tan(mask_angle) : 0,
outside_corner = _inset_corner(
quarter_round ?
[
[quarter_round_ofs,radius],
[0,0],
[quarter_round_ofs+radius,0]
]
: mask_angle>90 && flat_top && is_undef(bulge) ?
[
[radius/tan(mask_angle),radius],
[0,0],
[radius,0]
]
:
[
radius*[cos(mask_angle),sin(mask_angle)],
[0,0],
[radius,0]
],
mask_angle, inset, excess, flat_top),
quarter_round_big_fix = quarter_round && mask_angle>135 ? quarter_round_ofs+radius
: 0,
flatfix = !quarter_round && is_undef(bulge) && flat_top && mask_angle>90 ? radius/tan(mask_angle)
: 0,
corners = select(outside_corner[1], [0,2]) - [[quarter_round_big_fix+flatfix,0],[quarter_round_big_fix,0]],
bulgept = is_undef(bulge) ? undef
: let(
normal = line_normal(corners)
)
mean(corners)+bulge*normal,
dummy=assert(corners[1].x>=0, str("inset.y is too large to fit cove at angle ",mask_angle)),
cp = quarter_round ? [corners[0].x,inset.y] : outside_corner[1][1],
path = deduplicate([
[corners[1].x,-excess],
each select(outside_corner[0],1,-1),
if (bulge) each arc(points=[corners[0], bulgept, corners[1]]),
if (!bulge) each arc(cp=cp, points = corners),
],
closed=true)
) reorient(anchor,spin, two_d=true, path=path, extent=false, p=path);
module mask2d_chamfer(edge, angle, inset=0, excess=0.01, mask_angle=90, flat_top=false, x, y, h, w, height, width, anchor=CENTER,spin=0) {
path = mask2d_chamfer(x=x, y=y, edge=edge, angle=angle, height=height, h=h, excess=excess, w=w,
inset=inset, mask_angle=mask_angle, flat_top=flat_top,width=width);
attachable(anchor,spin, two_d=true, path=path, extent=true) {
polygon(path);
children();
}
}
function mask2d_chamfer(edge, angle, inset=0, excess=0.01, mask_angle=90, flat_top=false, x, y, h, w, width, height, anchor=CENTER,spin=0) =
assert(is_undef(x) || all_positive([x]))
assert(is_undef(y) || all_positive([y]))
assert(is_undef(w) || all_positive([w]))
assert(is_undef(h) || all_positive([h]))
assert(is_undef(height) || all_positive([height]))
assert(is_undef(width) || all_positive([width]))
assert(is_undef(edge) || all_positive([edge]))
assert(all_nonnegative([excess]))
assert(is_finite(mask_angle) && mask_angle>0 && mask_angle<180)
assert(is_finite(inset)||is_vector(inset,2))
assert(is_undef(angle) || angle>mask_angle-90, str("angle must be larger than ",mask_angle-90," for chamfer to fit"))
let(
inset = is_list(inset)? inset : [inset,inset],
h = one_defined([h,height],"h,height",dflt=undef),
w = one_defined([w,width],"w,width",dflt=undef),
dummy = assert(num_defined([y,h])<=1, "Cannot defined both h / height and y")
assert(num_defined([x,w])<=1, "Cannot defined both w / width and x"),
y = is_def(h) ? assert(all_positive([h]), "height / h must be postitive")
h/sin(mask_angle) : y,
xy = is_def(w) ? assert(is_undef(edge), "Cannot combine edge with width")
assert(num_defined([y,angle])<=1, "Conflicting values of width, y and angle given")
let(
angle=default(angle,mask_angle/2),
y = is_def(y) ? y
: w/tan(angle)
)
[w+y*cos(mask_angle),y]
: is_def(x) ? assert(num_defined([y,edge,angle])<=1, "Conflicting values of x, y, height, edge and angle given")
(
is_def(y) ? [x,y]
: is_def(edge) ? let(yopt=quadratic_roots(1,-2*x*cos(mask_angle), x^2-edge^2,real=true),fff=echo(yopt))
assert(yopt!=[] && max(yopt)>0, "edge too short for x value")
[x,max(yopt)]
: let(angle=default(angle,mask_angle/2))
[x,law_of_sines(a=x,A=90-mask_angle+angle,B=90-angle)]
)
: is_def(y) ? assert(num_defined([edge,angle])<=1, "Conflicting or insufficient values of x, y, height, edge and angle given")
(
is_def(edge) ? let(xopt=quadratic_roots(1,-2*y,cos(mask_angle), y^2-edge^2,real=true))
assert(xopt!=[], "edge too short for y value")
[x,max(xopt)]
: let(angle=default(angle,mask_angle/2))
[law_of_sines(a=y,A=90-angle,B=90-mask_angle+angle), y]
)
: assert(is_def(edge), "Must give one of x, y, w/width, h/height, or edge")
let(angle=default(angle,mask_angle/2))
[law_of_sines(a=edge,A=mask_angle, B=90-mask_angle+angle),
law_of_sines(a=edge,A=mask_angle, B=90-angle)],
dummy3=assert(xy.x > xy.y*cos(mask_angle), str("Chamfer does not fit with mask_angle ",mask_angle)),
outside_corner = _inset_corner(
[
polar_to_xy(xy.y,mask_angle),
[0,0],
[xy.x,0]
],
mask_angle, inset, excess, flat_top),
dummy2=assert(outside_corner[1][2].x>0,str("Angle of chamfer is too small to fit on mask angle ",mask_angle,
".  Either increase angle or add x inset to make space.")),
path = deduplicate(concat(outside_corner[0], select(outside_corner[1],[0,2])),closed=true)
) reorient(anchor,spin, two_d=true, path=path, extent=false, p=path);
module mask2d_rabbet(size, mask_angle=90, excess=0.01, anchor=CTR, spin=0) {
path = mask2d_rabbet(size=size, mask_angle=mask_angle, excess=excess);
attachable(anchor,spin, two_d=true, path=path, extent=false) {
polygon(path);
children();
}
}
function mask2d_rabbet(size, mask_angle=90, excess=0.01, anchor=CTR, spin=0) =
assert(is_finite(size)||is_vector(size,2))
assert(is_finite(mask_angle) && mask_angle>0 && mask_angle<180)
assert(all_nonnegative([excess]))
let(
size = force_list(size,2),
top = polar_to_xy(size.y/sin(mask_angle),mask_angle),
bot = [top.x+size.x,0],
dummy=assert(top.x+size.x>=0, str("Rabbet of size ",size, " does not fit on ",mask_angle," corner.")),
outside_corner = _inset_corner([top,[0,0],bot],mask_angle, [0,0], excess, flat_top=true),
path =deduplicate([
each outside_corner[0],
outside_corner[1][0],
[outside_corner[1][2].x, outside_corner[1][0].y],
outside_corner[1][2]
],closed=true)
) reorient(anchor,spin, two_d=true, path=path, extent=false, p=path);
module mask2d_dovetail(edge, angle, shelf=0, inset=0, mask_angle=90, excess=0.01, flat_top=true, w,h,width,height, slope, anchor=CENTER, spin=0,x,y) {
path = mask2d_dovetail(w=w,width=width,h=h,height=height, edge=edge, angle=angle, inset=inset, shelf=shelf, excess=excess, slope=slope, flat_top=flat_top, mask_angle=mask_angle,x=x,y=y);
attachable(anchor,spin, two_d=true, path=path) {
polygon(path);
children();
}
}
function mask2d_dovetail(edge, angle, slope, shelf=0, inset=0, mask_angle=90, excess=0.01, flat_top=true, w,width,h,height, anchor=CENTER, spin=0,x,y) =
assert(num_defined([slope,angle])<=1, "Cannot give both slope and angle")
assert(is_finite(excess))
assert(is_undef(w) || all_positive([w]))
assert(is_undef(h) || all_positive([h]))
assert(is_undef(height) || all_positive([height]))
assert(is_undef(width) || all_positive([width]))
assert(is_finite(inset)||is_vector(inset,2))
let(
y = one_defined([h,height,y],"h,height,y",dflt=undef),
x = one_defined([w,width,x],"w,width,x",dflt=undef),
angle = is_def(slope) ? atan(slope) : angle,
dummy2=
assert(num_defined([x,y])<2 || is_undef(angle), "Cannot give both width and height if you give slope or angle"),
inset = force_list(inset,2),
width = is_def(x)? x
: is_def(y)? adj_ang_to_opp(adj=y,ang=angle)
: assert(all_positive([edge]))
hyp_ang_to_opp(hyp=edge,ang=angle),
height = is_def(y) ? y
: num_defined([width,angle])==2 ? opp_ang_to_adj(opp=width,ang=angle)+shelf
: all_defined([edge,angle]) ? hyp_ang_to_adj(hyp=edge,ang=angle)
: assert(is_def(edge) && edge>width) sqrt(edge^2-width^2),
top = polar_to_xy(height/sin(mask_angle),mask_angle),
outside_corner = _inset_corner([top,[0,0],[0,0]], mask_angle, inset, excess, flat_top),
dummy=assert(outside_corner[1][1].x+width > top.x, "Dovetail doesn't fit on that angled edge.  Try increasing x inset.")
assert(outside_corner[1][1].x>=0, "Dovetails doesn't fit on the edge.  Try decreasing y inset."),
path = deduplicate([
each outside_corner[0],
outside_corner[1][0],
if (shelf>0) outside_corner[1][1]+[width,height],
outside_corner[1][1]+[width,height-shelf],
outside_corner[1][1]
], closed=true)
) reorient(anchor,spin, two_d=true, path=path, p=path);
module mask2d_ogee(pattern, excess=0.01, anchor=CENTER,spin=0) {
path = mask2d_ogee(pattern, excess=excess);
attachable(anchor,spin, two_d=true, path=path) {
polygon(path);
children();
}
}
function mask2d_ogee(pattern, excess=0.01, anchor=CENTER, spin=0) =
assert(is_list(pattern))
assert(len(pattern)>0)
assert(len(pattern)%2==0,"pattern must be a list of TYPE, VAL pairs.")
assert(all([for (i = idx(pattern,step=2)) in_list(pattern[i],["step","xstep","ystep","round","fillet"])]))
let(
x = concat([0], cumsum([
for (i=idx(pattern,step=2)) let(
type = pattern[i],
val = pattern[i+1]
) (
type=="step"?   val.x :
type=="xstep"?  val :
type=="round"?  val :
type=="fillet"? val :
0
)
])),
y = concat([0], cumsum([
for (i=idx(pattern,step=2)) let(
type = pattern[i],
val = pattern[i+1]
) (
type=="step"?   val.y :
type=="ystep"?  val :
type=="round"?  val :
type=="fillet"? val :
0
)
])),
tot_x = last(x),
tot_y = last(y),
data = [
for (i=idx(pattern,step=2)) let(
type = pattern[i],
val = pattern[i+1],
pt = [x[i/2], tot_y-y[i/2]] + (
type=="step"?   [val.x,-val.y] :
type=="xstep"?  [val,0] :
type=="ystep"?  [0,-val] :
type=="round"?  [val,0] :
type=="fillet"? [0,-val] :
[0,0]
)
) [type, val, pt]
],
path = [
[tot_x,-excess],
[-excess,-excess],
[-excess,tot_y],
for (pat = data) each
pat[0]=="step"?  [pat[2]] :
pat[0]=="xstep"? [pat[2]] :
pat[0]=="ystep"? [pat[2]] :
let(
r = pat[1],
steps = segs(abs(r)),
step = 90/steps
) [
for (i=[0:1:steps]) let(
a = pat[0]=="round"? (180+i*step) : (90-i*step)
) pat[2] + abs(r)*[cos(a),sin(a)]
]
],
path2 = deduplicate(path)
) reorient(anchor,spin, two_d=true, path=path2, p=path2);
