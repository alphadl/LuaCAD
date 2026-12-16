include <structs.scad>
include <threading.scad>
include <screw_drive.scad>
function _get_spec(spec, needtype, origin, thread,
head, drive, drive_size,
shape, thickness
) =
assert(needtype=="screw_info" || needtype=="nut_info")
assert(is_undef(thickness) || (is_num(thickness) && thickness>0) ||
in_list(_downcase_if_str(thickness),["thin","normal","thick","undersized","din"]),
"thickness must be a positive number of one of \"thin\", \"thick\", \"normal\", \"undersized\", or \"DIN\"")
assert(!(is_undef(spec) && is_undef($screw_spec)), "No screw spec given and no parent spec available to inherit")
let(
spec=is_undef(spec) ? $screw_spec : spec,
spec_origin = is_struct(spec) ? struct_val(spec,"origin") : undef
)
assert(is_string(spec) || is_struct(spec), "Screw/nut specification must be a string or struct")
let(
specname = is_struct(spec) ? struct_val(spec,"name") : undef,
name = is_string(spec) ? spec
: struct_val(spec,"type") != needtype ?
let(specname=struct_val(spec,"name"))
assert(is_string(specname),
"Parent screw_info or nut_info structure doesn't have a valid name, but a name is needed when child is of a different type")
specname
: undef,
p = is_struct(spec) ? struct_val(spec,"pitch") : undef,
thread = is_def(name) ? thread
: spec_origin=="screw_hole" && origin!="screw_hole" && p==0 && is_string(specname) ?
let(temp_info = screw_info(specname,thread))
struct_val(temp_info,"pitch")
: thread
)
is_def(name) ? (needtype=="screw_info" ? screw_info(name,_origin=origin, thread= origin=="screw_hole" ? default(thread,true) : thread,
head=head, drive=drive, drive_size=drive_size)
: nut_info(name,_origin=origin, thread=thread, shape=shape, thickness=thickness))
:
assert(in_list(struct_val(spec,"type"), ["nut_info","screw_info"]), "Screw/nut spec is invalid struct type")
assert(is_undef(thread) || thread=="none" || thread==false || thread==true || is_num(thread),
str("Thread type applied to struct specification must be numeric, \"none\" or false but got ",thread))
assert(is_undef(thickness) || is_num(thickness), str("thickness applied to struct specification must be numeric but is ",thickness))
assert(is_undef(head) || head=="none", str("The only head type allowed with struct specifications is \"none\" but got ",head))
assert(num_defined([drive,drive_size])==0, "You cannot change drive or drive_size when using a struct specification")
assert(is_undef(shape), "You cannot change nut shape when using a struct specification")
let(
spec = _struct_reset(spec,
[
["origin", origin],
if (origin=="screw") ["counterbore",0],
if (head=="none") ["head","none"],
if (head=="none") ["drive","none"],
if (thread==false || thread=="none") ["pitch",0]
else if (thread!=true) ["pitch",thread],
["thickness", thickness],
], grow=true),
inherit = is_undef(spec_origin) || spec_origin==origin
)
inherit ? spec
: struct_remove(spec, ["shaft_oversize","head_oversize"]);
function _struct_reset(s, keyval, grow=true) =
let(
good = [for(kv=keyval) (grow || is_def(struct_val(s,kv[0]))) && is_def(kv[1])]
)
struct_set(s,flatten(bselect(keyval,good)));
function _nominal_diam(spec) = struct_val(spec,"diameter")+default(struct_val(spec,"shaft_oversize"),0);
function screw(spec, head, drive, thread, drive_size,
length, l, thread_len, tolerance, details=true,
undersize, shaft_undersize, head_undersize,
atype="screw",anchor, spin=0, orient=UP,
_shoulder_diam=0, _shoulder_len=0,
bevel,bevel1,bevel2,bevelsize,
blunt_start,blunt_start1, blunt_start2,
_internal=false, _counterbore, _teardrop=false)
= no_function("screw");
module screw(spec, head, drive, thread, drive_size,
length, l, thread_len, tolerance, details=true,
undersize, shaft_undersize, head_undersize,
atype="screw",anchor, spin=0, orient=UP,
_shoulder_diam=0, _shoulder_len=0,
bevel,bevel1,bevel2,bevelsize,
blunt_start,blunt_start1, blunt_start2,
_internal=false, _counterbore, _teardrop=false)
{
tempspec = _get_spec(spec, "screw_info", _internal ? "screw_hole" : "screw",
thread=thread, head=head, drive=drive, drive_size=drive_size);
undersize = is_num(undersize) ? [undersize,undersize]
: undersize;
dummyA=assert(is_undef(undersize) || is_vector(undersize,2), "Undersize must be a scalar or 2-vector")
assert(is_undef(undersize) || num_defined([shaft_undersize, head_undersize])==0,
"Cannot combine \"undersize\" with other more specific undersize parameters")
assert(is_bool(_teardrop) ||_teardrop=="max" || all_nonnegative([_teardrop]), str("Invalid teardrop parameter",_teardrop));
_teardrop = _teardrop==true ? .05 : _teardrop;
shaft_undersize = first_defined([shaft_undersize, undersize[0]]);
head_undersize = first_defined([head_undersize, undersize[1]]);
dummyB=assert(is_undef(shaft_undersize) || is_finite(shaft_undersize), "shaft_undersize must be a number")
assert(is_undef(head_undersize) || is_finite(head_undersize), "head_undersize must be a number")
assert(is_undef(_counterbore) || is_bool(_counterbore) || (is_finite(_counterbore) && _counterbore>=0),
"Counterbore must be a nonnegative number of boolean");
l = one_defined([l,length],"l,length",dflt=undef);
_counterbore = _counterbore==true ? struct_val(tempspec,"head_height")
: _counterbore==false ? undef
: _counterbore;
head = struct_val(tempspec,"head");
headless = head=="none";
flathead = is_def(head) && starts_with(head,"flat");
reset_headsize = _internal && flathead ? struct_val(tempspec,"head_size_sharp") : undef;
spec=_struct_reset(tempspec,[
["length", l],
["shaft_oversize", u_mul(-1,shaft_undersize)],
["head_oversize", u_mul(-1,head_undersize)],
["counterbore", _counterbore],
["thread_len", thread_len],
["head_size", reset_headsize],
]);
dummy = _validate_screw_spec(spec);
$screw_spec = spec;
pitch =  struct_val(spec, "pitch") ;
threadspec = pitch==0 ? undef : thread_specification(spec, internal=_internal, tolerance=tolerance);
nominal_diam = _nominal_diam(spec);
d_major = pitch==0 ? nominal_diam : mean(struct_val(threadspec, "d_major"));
length = struct_val(spec,"length");
counterbore = default(struct_val(spec,"counterbore"),0);
user_thread_len = struct_val(spec,"thread_len");
dummyC = assert(in_list(atype,["shaft","head","shank","threads","screw","shoulder"]),str("Unknown anchor type: \"",atype,"\""))
assert(is_finite(length) && length>0, "Must specify positive screw length")
assert(is_finite(_shoulder_len) && _shoulder_len>=0, "Must specify a nonegative shoulder length")
assert(is_finite(_shoulder_diam) && _shoulder_diam>=0, "Must specify nonnegative shoulder diameter")
assert(is_undef(user_thread_len) || (is_finite(user_thread_len) && user_thread_len>=0), "Must specify nonnegative thread length");
sides = max(pitch==0 ? 3 : 12, segs(nominal_diam/2));
rad_scale = _internal? (1/cos(180/sides)) : 1;
islop = _internal ? 4*get_slop() : 0;
head_height = headless || flathead ? 0
: counterbore==true || is_undef(counterbore) || counterbore==0 ? struct_val(spec, "head_height")
: counterbore;
head_diam = struct_val(spec, "head_size",0) + struct_val(spec, "head_oversize",0);
flat_height = !flathead ? 0
: let( given_height = struct_val(spec, "head_height"))
all_positive(given_height) ? given_height
: (struct_val(spec,"head_size_sharp")+struct_val(spec,"head_oversize",0)-d_major*rad_scale-islop)/2/tan(struct_val(spec,"head_angle")/2);
flat_cbore_height = flathead && is_num(counterbore) ? counterbore : 0;
blunt_start1 = first_defined([blunt_start1,blunt_start,true]);
blunt_start2 = first_defined([blunt_start2,blunt_start,true]);
shoulder_adj = _shoulder_len>0 ? flat_height:0;
shoulder_full = _shoulder_len==0 ? 0 : _shoulder_len + flat_height;
shank_len = is_def(user_thread_len) ? length - user_thread_len - (_shoulder_len==0?flat_height:0) : 0;
thread_len = is_def(user_thread_len) ? user_thread_len
: length - (_shoulder_len==0?flat_height:0);
dummyD = assert(!(atype=="shank" && shank_len==0), "Specified atype of \"shank\" but screw has no shank (thread_len not given or it equals shaft length)")
assert(!(atype=="shoulder" && _shoulder_len==0), "Specified atype of \"shoulder\" but screw has no shoulder")
assert(!(atype=="threads" && thread_len==0), "Specified atype of \"threads\" but screw has no threaded part (thread_len=0)")
assert(!(atype=="head" && headless), "You cannot anchor headless screws with atype=\"head\"");
eps_gen = 0.01;
eps_shoulder = headless && !_internal ? 0 : eps_gen;
eps_shank = headless && !_internal && _shoulder_len==0 ? 0 : eps_gen;
eps_thread = headless && !_internal && shank_len==0 && _shoulder_len==0 ? 0 : eps_gen;
dummyL = assert(_shoulder_len>0 || is_undef(flat_height) || flat_height < length,
str("Length of screw (",length,") is shorter than the flat head height (",flat_height,")"));
offset = atype=="head" ? (-head_height+flat_height-flat_cbore_height)/2
: atype=="shoulder" ? _shoulder_len/2 + flat_height
: atype=="shaft" ? _shoulder_len + (length+flat_height+shoulder_adj)/2
: atype=="shank" ? _shoulder_len + (length-thread_len+flat_height+shoulder_adj)/2
: atype=="threads" ? _shoulder_len + shoulder_adj + length-thread_len + thread_len/2
: atype=="screw" ? (length-head_height+_shoulder_len+shoulder_adj-flat_cbore_height)/2
: assert(false,"Unknown atype");
dummyM =
assert(shank_len>0 || !in_list(anchor,["shank_top","shank_bot","shank_center"]),
str("Screw has no unthreaded shank so anchor \"",anchor,"\" is not allowed"));
anchor_list = [
named_anchor("top", [0,0,offset+head_height+flat_cbore_height]),
named_anchor("bot", [0,0,-length-shoulder_full+offset]),
named_anchor("center", [0,0, -length/2 - shoulder_full/2 + head_height/2 + offset]),
named_anchor("head_top", [0,0,head_height+offset]),
named_anchor("head_bot", [0,0,-flat_height+offset]),
named_anchor("head_center", [0,0,(head_height-flat_height)/2+offset]),
if (_shoulder_len>0) named_anchor("shoulder_top", [0,0,offset-flat_height]),
if (_shoulder_len>0) named_anchor("shoulder_bot", [0,0,offset-shoulder_full]),
if (_shoulder_len>0) named_anchor("shoulder_center", [0,0,offset-flat_height-_shoulder_len/2]),
named_anchor("shaft_top", [0,0,-_shoulder_len-flat_height+offset]),
named_anchor("shaft_bot", [0,0,-length-shoulder_full+offset]),
named_anchor("shaft_center", [0,0,(-_shoulder_len-flat_height-length-shoulder_full)/2+offset]),
if (shank_len>0) named_anchor("shank_top", [0,0,-_shoulder_len-flat_height+offset]),
if (shank_len>0) named_anchor("shank_bot", [0,0,-shank_len-_shoulder_len-flat_height+offset]),
if (shank_len>0) named_anchor("shank_center", [0,0,-shank_len/2-_shoulder_len-flat_height+offset]),
named_anchor("threads_top", [0,0,-shank_len-_shoulder_len-flat_height+offset]),
named_anchor("threads_bot", [0,0,-length-shoulder_full+offset]),
named_anchor("threads_center", [0,0,(-shank_len-length-_shoulder_len-shoulder_full-flat_height)/2+offset])
];
vnf = head=="hex" && atype=="head" && counterbore==0 ? linear_sweep(hexagon(id=head_diam*rad_scale),height=head_height,center=true) : undef;
head_diam_full = head=="hex" ? 2*head_diam/sqrt(3) : head_diam;
attach_d = in_list(atype,["threads","shank","shaft"]) ? d_major
: atype=="screw" ? max(d_major,_shoulder_diam,default(head_diam_full,0))
: atype=="shoulder" ? _shoulder_diam
: is_def(vnf) ? undef
: head_diam_full;
attach_l = atype=="shaft" ? length-(_shoulder_len>0?0:flat_height)
: atype=="shoulder" ? _shoulder_len
: atype=="shank" ? shank_len
: atype=="threads" ? thread_len
: atype=="screw" ? length+head_height+shoulder_full + flat_cbore_height
: is_def(vnf) ? undef
: head_height+flat_height+flat_cbore_height;
bevelsize = default(bevelsize, d_major/12);
bevel1 = first_defined([bevel1,bevel,true]);
bevel2 = first_defined([bevel2,bevel,headless && _shoulder_len==0 && shank_len==0]);
attachable(
vnf = vnf,
d = u_add(u_mul(attach_d, rad_scale), islop),
l = attach_l,
orient = orient,
anchor = anchor,
spin = spin,
anchors=anchor_list)
{
up(offset)
difference(){
union(){
screw_head(spec,details,counterbore=counterbore,flat_height=flat_height,
slop=islop,teardrop=_teardrop);
if (_shoulder_len>0)
up(eps_shoulder-flat_height){
if (_teardrop!=false)
teardrop(d=_shoulder_diam*rad_scale+islop,cap_h=is_num(_teardrop) ? (_shoulder_diam*rad_scale+islop)/2*(1+_teardrop):undef,
h=_shoulder_len+eps_shoulder, anchor=FRONT, orient=BACK, $fn=sides);
else
cyl(d=_shoulder_diam*rad_scale+islop, h=_shoulder_len+eps_shoulder, anchor=TOP, $fn=sides, chamfer1=details ? _shoulder_diam/30:0);
}
if (shank_len>0 || pitch==0){
L = pitch==0 ? length - (_shoulder_len==0?flat_height:0) : shank_len;
bevsize = (_internal ? -1 : 1)*bevelsize;
bev1 = pitch!=0 ? 0
: bevel1==true ? bevsize
: bevel1==false ? 0
: bevel1=="reverse" ? -bevsize
: bevel1;
bev2 = pitch!=0 ? 0
: bevel2==true ? bevsize
: bevel2==false ? 0
: bevel2=="reverse" ? -bevsize
: bevel2;
down(_shoulder_len+flat_height-eps_shank)
if (_teardrop!=false)
teardrop(d=d_major*rad_scale+islop, cap_h=is_num(_teardrop) ? (d_major*rad_scale+islop)/2*(1+_teardrop) : undef,
h=L+eps_shank, anchor=FRONT, orient=BACK, $fn=sides, chamfer1=bev1, chamfer2=bev2);
else
cyl(d=d_major*rad_scale+islop, h=L+eps_shank, anchor=TOP, $fn=sides, chamfer1=bev1, chamfer2=bev2);
}
if (thread_len>0 && pitch>0){
down(_shoulder_len+flat_height+shank_len-eps_thread)
threaded_rod([mean(struct_val(threadspec, "d_minor")),
mean(struct_val(threadspec, "d_pitch")),
d_major],
pitch = struct_val(threadspec, "pitch"),
l=thread_len+eps_thread, left_handed=false, internal=_internal,
bevel1=bevel1,
bevel2=bevel2,teardrop=_teardrop,
blunt_start=blunt_start, blunt_start1=blunt_start1, blunt_start2=blunt_start2,
$fn=sides, anchor=TOP);
}
}
if (!_internal) _driver(spec);
}
children();
}
}
function screw_hole(spec, head, thread, oversize, hole_oversize, head_oversize,
length, l, thread_len, tolerance=undef, counterbore, teardrop=false,
bevel, bevel1, bevel2, blunt_start, blunt_start1, blunt_start2,
atype="screw",anchor=CENTER,spin=0, orient=UP)
= no_function("screw_hole");
module screw_hole(spec, head, thread, oversize, hole_oversize, head_oversize,
length, l, thread_len, tolerance=undef, counterbore, teardrop=false,
bevel, bevel1, bevel2, blunt_start, blunt_start1, blunt_start2,
atype="screw",anchor=CENTER,spin=0, orient=UP)
{
screwspec = _get_spec(spec, "screw_info", "screw_hole",
thread=thread, head=head);
bevel1 = first_defined([bevel1,bevel,false]);
bevel2 = first_defined([bevel2,bevel,tolerance=="self tap"]);
thread = default(thread,false);
checkhead = struct_val(screwspec,"head");
default_counterbore = checkhead=="none" || starts_with(checkhead,"flat") ? 0 : true;
counterbore = default(counterbore, default_counterbore);
dummy = _validate_screw_spec(screwspec);
threaded = thread==true || (is_finite(thread) && thread>0) || (is_undef(thread) && struct_val(screwspec,"pitch")>0);
oversize = force_list(oversize,2);
hole_oversize = first_defined([hole_oversize, oversize[0],struct_val(screwspec,"shaft_oversize")]);
head_oversize = first_defined([head_oversize, oversize[1],struct_val(screwspec,"head_oversize")]);
if (threaded || is_def(hole_oversize) || tolerance==0 || tolerance=="none") {
default_tag("remove")
screw(spec,head=head,thread=thread,shaft_undersize=u_mul(-1,hole_oversize), head_undersize=u_mul(-1,head_oversize),
blunt_start=blunt_start, blunt_start1=blunt_start1, blunt_start2=blunt_start2,
length=length,l=l,thread_len=thread_len, tolerance=tolerance, _counterbore=counterbore,
bevel1=bevel1, bevel2=bevel2,
atype=atype, anchor=anchor, spin=spin, orient=orient, _internal=true, _teardrop=teardrop)
children();
}
else {
tolerance = default(tolerance, "normal");
pitch = struct_val(screwspec,"pitch");
dummy3 = assert((downcase(tolerance) != "tap" && downcase(tolerance)!="self tap") || pitch!=0,
"\"tap\" clearance requires a pitch size, but pitch is set to zero");
UTS_clearance = [
[
[0.1120 * INCH,0.008*INCH],
[0.1250 * INCH, 1/64*INCH],
[7/16   * INCH, 1/64*INCH],
[1/2    * INCH, 1/32*INCH],
[1.25   * INCH, 1/32*INCH],
[1.375  * INCH, 1/16*INCH]
],
[
[0.1120 * INCH, 1/64*INCH],
[0.1250 * INCH, 1/32*INCH],
[7/16   * INCH, 1/32*INCH],
[1/2    * INCH, 1/16*INCH],
[7/8    * INCH, 1/16*INCH],
[1      * INCH, 3/32*INCH],
[1.25   * INCH, 3/32*INCH],
[1.375  * INCH,  1/8*INCH],
],
[
[0.1120 * INCH, 1/32*INCH],
[0.1250 * INCH, 3/64*INCH],
[7/16   * INCH, 3/64*INCH],
[1/2    * INCH, 7/64*INCH],
[5/8    * INCH, 7/64*INCH],
[3/4    * INCH, 5/32*INCH],
[1      * INCH, 5/32*INCH],
[1.125  * INCH, 3/16*INCH],
[1.25   * INCH, 3/16*INCH],
[1.375  * INCH,15/64*INCH]
]
];
ISO_clearance = [
[
[2.5, 0.1],
[3.5, 0.2],
[4,   0.3],
[5,   0.3],
[6,   0.4],
[8,   0.4],
[10,  0.5],
[12,  1],
[42,  1],
[48,  2],
[80,  2],
[90,  3],
[100, 4],
],
[
[1.6, 0.2],
[2,   0.4],
[3.5, 0.4],
[4,   0.5],
[5,   0.5],
[6,   0.6],
[8,   1],
[10,  1],
[12,  1.5],
[16,  1.5],
[20,  2],
[24,  2],
[30,  3],
[42,  3],
[48,  4],
[56,  6],
[90,  6],
[100, 7],
],
[
[1.6, 0.25],
[2,   0.3],
[3,   0.6],
[3.5, 0.7],
[4,   0.8],
[5,   0.8],
[6,   1],
[8,   2],
[10,  2],
[12,  2.5],
[16,  2.5],
[20,  4],
[24,  4],
[30,  5],
[36,  6],
[42,  6],
[48,  8],
[56, 10],
[72, 10],
[80, 11],
[90, 11],
[100,12],
]
];
tol_ind = in_list(downcase(tolerance), ["close", "fine", "tight"]) ? 0
: in_list(downcase(tolerance), ["normal", "medium", "tap", "self tap"]) ? 1
: in_list(downcase(tolerance), ["loose", "coarse"]) ? 2
: in_list(tolerance, ["H12","H13","H14"]) ?
assert(struct_val(screwspec,"system")=="ISO", str("Hole tolerance ", tolerance, " only allowed with ISO screws"))
parse_int(substr(tolerance,1))-12
: assert(false,str("Unknown tolerance ",tolerance, " for unthreaded clearance hole.  Use one of \"close\", \"normal\", or \"loose\""));
tol_table = struct_val(screwspec,"system")=="UTS" ? UTS_clearance[tol_ind] : ISO_clearance[tol_ind];
tol_gap = lookup(_nominal_diam(screwspec), tol_table);
hole_oversize = downcase(tolerance)=="tap" ? -pitch
: downcase(tolerance)=="self tap" ? -pitch*lookup(pitch,[[1,0.72],[1.5,.6]])
: tol_gap;
head_oversize = default(head_oversize, tol_gap);
default_tag("remove")
screw(spec,head=head,thread=0,shaft_undersize=-hole_oversize, head_undersize=-head_oversize,
length=length,l=l,thread_len=thread_len, _counterbore=counterbore,
bevel1=bevel1, bevel2=bevel2, bevelsize=pitch>0?pitch:undef,
atype=atype, anchor=anchor, spin=spin, orient=orient, _internal=true, _teardrop=teardrop)
children();
}
}
function shoulder_screw(s,d,length,head, thread_len, tolerance, head_size, drive, drive_size, thread,
undersize, shaft_undersize, head_undersize, shoulder_undersize=0,
blunt_start, blunt_start1, blunt_start2,
atype="screw", anchor=BOT, orient,spin) = no_function("shoulder_screw");
module shoulder_screw(s,d,length,head, thread_len, tolerance, head_size, drive, drive_size, thread,
undersize, shaft_undersize, head_undersize, shoulder_undersize=0,
blunt_start, blunt_start1, blunt_start2,
atype="screw", anchor=BOT, orient,spin)
{
d1= assert(is_num(d) && d>0, "Must specify shoulder diameter")
assert (is_num(length) && length>0, "Must specify shoulder length");
systemOK=is_string(s) && in_list(downcase(s),["iso","metric","uts","english"]);
info_temp = systemOK ? undef
: is_struct(s) ? s
: screw_info(s);
infoOK = systemOK ? false
: _nominal_diam(info_temp) && struct_val(info_temp,"pitch") && struct_val(info_temp,"system");
d2=assert(systemOK || infoOK, "System must be \"ISO\", \"UTS\", \"English\" or \"metric\" or a valid screw specification string")
assert(!is_struct(s) || num_defined([drive, drive_size, thread, head])==0,
"With screw struct, \"head\", \"drive\", \"drive_size\" and \"thread\" are not allowed");
drive = drive=="none" ? undef : default(drive,"hex");
thread = default(thread,"coarse");
head = default(head, "socket");
usersize = systemOK ? undef : s;
system = systemOK ? s : struct_val(info_temp,"system");
undersize = is_undef(undersize) ? undersize
: is_num(undersize) ? [undersize,undersize]
: undersize;
shaft_undersize = first_defined([shaft_undersize, undersize[0], 0]);
head_undersize = first_defined([head_undersize, undersize[1], 0]);
iso = in_list(downcase(system), ["iso","metric"]);
factor = iso ? 1 : INCH;
table = iso ?
[
[6.5,  ["M5",   9.5,   10,   3,  2.4,     4.5]],
[8  ,  ["M6",   11 ,   13,   4,  3.3,     5.5]],
[10 ,  ["M8",   13 ,   16,   5,  4.2,     7  ]],
[13 ,  ["M10",  16 ,   18,   6,  4.9,     9  ]],
[16 ,  ["M12",  18 ,   24,   8,  6.6,    11  ]],
[20 ,  ["M16",  22 ,   30,  10,  8.8,    14  ]],
[25 ,  ["M20",  27 ,   36,  12,  10 ,    16  ]]
]
:
[
[1/8  ,  ["#4",     5/32 ,    1/4      ,  5/64   ,  0.067]],
[5/32 ,  ["#6",     3/16 ,    9/32     ,  3/32   ,  0.067]],
[3/16 ,  ["#8",     3/16 ,    5/16     ,  3/32   ,  0.079]],
[1/4  ,  ["#10",    3/8  ,    3/8      ,  1/8    ,  0.094]],
[5/16 ,  ["1/4",    7/16 ,    7/16     ,  5/32   ,  0.117]],
[3/8  ,  ["5/16",   1/2  ,    9/16     ,  3/16   ,  0.141]],
[1/2  ,  ["3/8",    5/8  ,    3/4      ,  1/4    ,  0.188]],
[5/8  ,  ["1/2",    3/4  ,    7/8      ,  5/16   ,  0.234]],
[3/4  ,  ["5/8",    7/8  ,    1        ,  3/8    ,  0.281]],
[1    ,  ["3/4",    1    ,    1+5/16   ,  1/2    ,  0.375]],
[1+1/4,  ["7/8",    1+1/8,    1+3/4    ,  5/8    ,  0.469]],
[1+1/2,  ["1.125",  1+1/2,    2+1/8    ,  7/8    ,  0.656]],
[1+3/4,  ["1.25",   1+3/4,    2+3/8    ,  1      ,  0.750]],
[2    ,  ["1.5",    2    ,    2+3/4    ,  1+1/4  ,  0.937]]
];
entry = struct_val(table, d);
shoulder_diam = d * factor - shoulder_undersize;
spec = first_defined([usersize, entry[0]]);
dummy2=assert(is_def(spec),"No shoulder screw found with specified diameter");
thread_len = first_defined([thread_len, u_mul(entry[1],factor)]);
head_size = first_defined([head_size, u_mul(entry[2],factor)]);
drive_size = first_defined([drive_size, u_mul(entry[3],factor)]);
drive_depth = u_mul(entry[4],factor);
head_height_table = iso? first_defined([entry[5],d/2+1.5])
: d<3/4 ? (d/2 + 1/16)*INCH
: (d/2 + 1/8)*INCH;
shoulder_tol = tolerance==0 || tolerance=="none" ? 0
: iso ? lookup(d, [[10,0.03],[13,0.037],[16,0.037],[20,0.046]])
: 1;
info = is_struct(s) ? s
: screw_info(spec, head, drive, drive_size=drive_size, thread=thread);
final_headsize = is_num(head_size) ? head_size
: head_size[0];
d5=assert(is_num(final_headsize), "Head size invalid or missing");
final_sharpsize =  head!="flat" ? undef : is_vector(head_size)? head_size[1] : final_headsize*1.12;
head_height_flat = head!="flat" ? undef : (final_sharpsize-(shoulder_diam-shoulder_tol))/2/tan(struct_val(info,"head_angle")/2);
headfields = concat(
["head_size", final_headsize],
head=="flat" ? ["head_size_sharp", final_sharpsize, "head_height", head_height_flat]
: ["head_height",   is_vector(head_size) ? head_size[1]
: is_num(head_height_table)? head_height_table
: final_headsize/2 + 1.5],
is_def(drive_depth) ? ["drive_depth", drive_depth] :[]
);
dummy3=assert(is_num(length) && length>0, "Must give a positive shoulder length");
screw(struct_set(info, headfields),
_shoulder_len = length, _shoulder_diam = shoulder_diam-shoulder_tol,
length=thread_len, tolerance=tolerance, shaft_undersize=shaft_undersize, head_undersize=head_undersize,
blunt_start=blunt_start, blunt_start1=blunt_start1, blunt_start2=blunt_start2,
atype=atype, anchor=anchor, orient=orient, spin=spin)
children();
}
module _driver(spec)
{
drive = struct_val(spec,"drive");
if (is_def(drive) && drive!="none") {
head = struct_val(spec,"head");
diameter = _nominal_diam(spec);
drive_size = struct_val(spec,"drive_size");
drive_diameter = struct_val(spec, "drive_diameter");
drive_depth = first_defined([struct_val(spec, "drive_depth"), .7*diameter]);
head_top = starts_with(head,"flat") || head=="none" ? 0 :
struct_val(spec,"head_height");
up(head_top-drive_depth){
if (drive=="phillips") phillips_mask(drive_size,anchor=BOTTOM);
if (drive=="torx") torx_mask(size=drive_size, l=drive_depth+1, center=false);
if (drive=="hex") hex_drive_mask(drive_size,drive_depth+1,anchor=BOT);
if (drive=="slot") {
head_width = first_defined([u_add(struct_val(spec, "head_size"),struct_val(spec,"head_oversize",0)), diameter]);
cuboid([2*head_width, drive_size, drive_depth+1],anchor=BOTTOM);
}
}
}
}
function _ISO_thread_tolerance(diameter, pitch, internal=false, tolerance=undef) =
let(
P = pitch,
H = P*sqrt(3)/2,
tolerance = first_defined([tolerance, internal?"6H":"6g"]),
pdiam = diameter - 2*3/8*H,
mindiam = diameter - 2*5/8*H,
EI = [
["G", 15+11*P],
["H", 0],
],
es = [
["e", -(50+11*P)],
["f", -(30+11*P)],
["g", -(15+11*P)],
["h", 0]
],
T_d6 = 180*pow(P,2/3)-3.15/sqrt(P),
T_d = [
[4, 0.63*T_d6],
[6, T_d6],
[8, 1.6*T_d6]
],
T_D1_6 = 0.2 <= P && P <= 0.8 ? 433*P - 190*pow(P,1.22) :
P > .8 ? 230 * pow(P,0.7) : undef,
T_D1 = [
[4, 0.63*T_D1_6],
[5, 0.8*T_D1_6],
[6, T_D1_6],
[7, 1.25*T_D1_6],
[8, 1.6*T_D1_6]
],
rangepts = [0.99, 1.4, 2.8, 5.6, 11.2, 22.4, 45, 90, 180, 300],
d_ind = floor(lookup(diameter,hstack(rangepts,count(len(rangepts))))),
avgd = sqrt(rangepts[d_ind]* rangepts[d_ind+1]),
T_d2_6 = 90*pow(P, 0.4)*pow(avgd,0.1),
T_d2 = [
[3, 0.5*T_d2_6],
[4, 0.63*T_d2_6],
[5, 0.8*T_d2_6],
[6, T_d2_6],
[7, 1.25*T_d2_6],
[8, 1.6*T_d2_6],
[9, 2*T_d2_6],
],
T_D2 = [
[4, 0.85*T_d2_6],
[5, 1.06*T_d2_6],
[6, 1.32*T_d2_6],
[7, 1.7*T_d2_6],
[8, 2.12*T_d2_6]
],
internal = is_def(internal) ? internal : tolerance[1] != downcase(tolerance[1]),
internalok = !internal || (
len(tolerance)==2 && str_find("GH",tolerance[1])!=undef && str_find("45678",tolerance[0])!=undef),
tol_str = str(tolerance,tolerance),
externalok = internal || (
(len(tolerance)==2 || len(tolerance)==4)
&& str_find("efgh", tol_str[1])!=undef
&& str_find("efgh", tol_str[3])!=undef
&& str_find("3456789", tol_str[0]) != undef
&& str_find("468", tol_str[2]) !=undef)
)
assert(internalok,str("Invalid ISO internal thread tolerance, ",tolerance,".  Must have form <digit><letter>"))
assert(externalok,str("invalid ISO external thread tolerance, ",tolerance,".  Must have form <digit><letter> or <digit><letter><digit><letter>"))
let(
tol_num_pitch = parse_num(tol_str[0]),
tol_num_crest = parse_num(tol_str[2]),
tol_letter = tol_str[1]
)
assert(tol_letter==tol_str[3],str("Invalid tolerance, ",tolerance,".  Cannot mix different letters"))
internal ?
let(
fdev = struct_val(EI,tol_letter)/1000,
Tdval = struct_val(T_D1, tol_num_crest)/1000,
Td2val = struct_val(T_D2, tol_num_pitch)/1000,
bot=[diameter+fdev, diameter+fdev+Td2val+H/6],
xdiam = [mindiam+fdev,mindiam+fdev+Tdval],
pitchdiam = [pdiam + fdev, pdiam+fdev+Td2val]
)
[["pitch",P],["d_minor",xdiam], ["d_pitch",pitchdiam], ["d_major",bot],["basic",[mindiam,pdiam,diameter]]]
:
let(
fdev = struct_val(es,tol_letter)/1000,
Tdval = struct_val(T_d, tol_num_crest)/1000,
Td2val = struct_val(T_d2, tol_num_pitch)/1000,
mintrunc = P/8,
d1 = diameter-5*H/4,
maxtrunc = H/4 - mintrunc * (1-cos(60-acos(1-Td2val/4/mintrunc)))+Td2val/2,
bot = [diameter-2*H+2*mintrunc+fdev, diameter-2*H+2*maxtrunc+fdev],
xdiam = [diameter+fdev,diameter+fdev-Tdval],
pitchdiam = [pdiam + fdev, pdiam+fdev-Td2val]
)
[["pitch",P],["d_major",xdiam], ["d_pitch",pitchdiam], ["d_minor",bot],["basic",[mindiam,pdiam,diameter]]];
function _UTS_thread_tolerance(diam, pitch, internal=false, tolerance=undef) =
let(
d = diam/INCH,
P = pitch/INCH,
H = P*sqrt(3)/2,
tolerance = first_defined([tolerance, internal?"2B":"2A"]),
tolOK = in_list(tolerance, ["1A","1B","2A","2B","3A","3B"]),
internal = tolerance[1]=="B"
)
assert(tolOK,str("Tolerance was ",tolerance,". Must be one of 1A, 2A, 3A, 1B, 2B, 3B"))
let(
LE = 9*P,
pitchtol_2A = 0.0015*pow(d,1/3) + 0.0015*sqrt(LE) + 0.015*pow(P,2/3),
pitchtol_table = [
["1A", 1.500*pitchtol_2A],
["2A",       pitchtol_2A],
["3A", 0.750*pitchtol_2A],
["1B", 1.950*pitchtol_2A],
["2B", 1.300*pitchtol_2A],
["3B", 0.975*pitchtol_2A]
],
pitchtol = struct_val(pitchtol_table, tolerance),
allowance = tolerance=="1A" || tolerance=="2A" ? 0.3 * pitchtol_2A : 0,
majortol = tolerance == "1A" ? 0.090*pow(P,2/3) :
tolerance == "2A" || tolerance == "3A" ? 0.060*pow(P,2/3) :
pitchtol+pitch/4/sqrt(3),
minortol = tolerance=="1B" || tolerance=="2B" ?
(
d < 0.25 ? constrain(0.05*pow(P,2/3)+0.03*P/d - 0.002, 0.25*P-0.4*P*P, 0.394*P)
: (P > 0.25 ? 0.15*P : 0.25*P-0.4*P*P)
) :
tolerance=="3B" ? constrain(0.05*pow(P,2/3)+0.03*P/d - 0.002, P<1/13 ? 0.12*P : 0.23*P-1.5*P*P, 0.394*P)
:0,
basic_minordiam = d - 5/4*H,
basic_pitchdiam = d - 3/4*H,
majordiam = internal ? [d,d] :
[d-allowance-majortol, d-allowance],
pitchdiam = internal ? [basic_pitchdiam, basic_pitchdiam + pitchtol]
: [majordiam[1] - 3/4*H-pitchtol, majordiam[1]-3/4*H],
minordiam = internal ? [basic_minordiam, basic_minordiam + minortol]
: [pitchdiam[0] - 3/4*H, basic_minordiam - allowance - H/8]
)
[["pitch",P*INCH],["d_major",majordiam*INCH], ["d_pitch", pitchdiam*INCH], ["d_minor",minordiam*INCH],
["basic", INCH*[basic_minordiam, basic_pitchdiam, d]]];
function _exact_thread_tolerance(d,P) =
let(
H = P*sqrt(3)/2,
basic_minordiam = d - 5/4*H,
basic_pitchdiam = d - 3/4*H
)
[["pitch", P], ["d_major", [d,d]], ["d_pitch", [basic_pitchdiam,basic_pitchdiam]], ["d_minor", [basic_minordiam,basic_minordiam]],
["basic", [basic_minordiam, basic_pitchdiam, d]]];
function _parse_screw_name(name) =
let( commasplit = str_split(name,","),
length = parse_num(commasplit[1]),
xdash = str_split(commasplit[0], "-x"),
type = xdash[0],
thread = parse_float(xdash[1])
)
assert(len(commasplit)<=2, str("More than one comma found in screw name, \"",name,"\""))
assert(len(xdash)<=2, str("Screw name has too many '-' or 'x' characters, \"",name,"\""))
assert(len(commasplit)==1 || is_num(length), str("Invalid length \"", commasplit[1],"\" in screw name, \"",name,"\""))
assert(len(xdash)==1 || all_nonnegative(thread),str("Thread pitch not a valid number in screw name, \"",name,"\""))
type[0] == "M" || type[0] == "m" ?
let(diam = parse_float(substr(type,1)))
assert(is_num(diam), str("Screw size must be a number in screw name, \"",name,"\""))
["metric", parse_float(substr(type,1)), thread, length]
:
let(
diam = type[0] == "#" ? type :
suffix(type,2)=="''" ? parse_float(substr(type,0,len(type)-2)) :
let(val=parse_num(type))
assert(all_positive(val), str("Screw size must be a number in screw name, \"",name,"\""))
val == floor(val) && val>=0 && val<=12 ? str("#",type) : val
)
assert(is_str(diam) || is_num(diam), str("Invalid screw diameter in screw name, \"",name,"\""))
["english", diam, thread, u_mul(25.4,length)];
function _parse_drive(drive=undef, drive_size=undef) =
is_undef(drive) ? ["none",undef]
: assert(is_string(drive))
let(drive = downcase(drive))
in_list(drive,["hex","phillips", "slot", "torx", "phillips", "none"]) ? [drive, drive_size]
: drive[0]=="t" ? let(size = parse_int(substr(drive,1))) ["torx",size,torx_depth(size) ]
: starts_with(drive,"ph") && search(drive[2], "01234")!=[] ? ["phillips", ord(drive[2])-ord("0")]
: assert(false,str("Unknown screw drive type ",drive));
function screw_head(screw_info,details=false, counterbore=0,flat_height,teardrop=false,slop=0) = no_function("screw_head");
module screw_head(screw_info,details=false, counterbore=0,flat_height,teardrop=false,slop=0) {
no_children($children);
head_oversize = struct_val(screw_info, "head_oversize",0) + slop;
head = struct_val(screw_info, "head");
head_size = struct_val(screw_info, "head_size",0) + head_oversize;
head_height = struct_val(screw_info, "head_height");
dum0=assert(is_def(head_height) || in_list(head,["flat","none"]), "Undefined head height only allowed with flat head or headless screws")
assert(is_bool(teardrop) || teardrop=="max" || all_nonnegative([teardrop]),"Teardrop parameter invalid");
teardrop = teardrop==true ? .05 : teardrop;
heightok = (is_undef(head_height) && in_list(head,["flat","none"])) || all_positive(head_height);
dum1=assert(heightok, "Head hight must be a postive number");
dum2=assert(counterbore==0 || counterbore==false || head!="none", "Cannot counterbore a headless screw");
counterbore_temp = counterbore==false? 0
: head!="flat" && counterbore==true ? head_height
: counterbore;
dum3=assert(is_finite(counterbore_temp) && counterbore_temp>=0, str(counterbore==true? "Must specify numerical counterbore height with flat head screw"
: "Counterbore must be a nonnegative number"));
counterbore = counterbore_temp==0 && head!="flat" ? counterbore_temp : counterbore_temp + 0.01;
adj_diam = struct_val(screw_info, "diameter") + head_oversize;
attachable(){
union(){
if (head!="flat" && counterbore>0){
d = head=="hex"? 2*head_size/sqrt(3) : head_size;
if (teardrop!=false)
teardrop(d=d, l=counterbore, cap_h=is_num(teardrop) ? d/2*(1+teardrop):undef, orient=BACK, anchor=BACK);
else
cyl(d=d, l=counterbore, anchor=BOTTOM);
}
if (head=="flat") {
dummy = assert(all_positive([flat_height]), "flat_height must be given for flat heads");
angle = struct_val(screw_info, "head_angle")/2;
sharpsize = struct_val(screw_info, "head_size_sharp")+head_oversize;
sidewall_height = (sharpsize - head_size)/2 / tan(angle);
cylheight = counterbore + sidewall_height;
slopeheight = flat_height - sidewall_height;
r1 = head_size/2;
r2 = r1 - tan(angle)*slopeheight;
n = segs(r1);
prof1 = teardrop!=false ? teardrop2d(r=r1,cap_h=is_num(teardrop)?r1*(1+teardrop):undef,$fn=n) : circle(r=r1, $fn=n);
prof2 = teardrop!=false ? teardrop2d(r=r2,cap_h=is_num(teardrop)?r2*(1+teardrop):undef,$fn=n) : circle(r=r2, $fn=n);
skin([prof2,prof1,prof1], z=[-flat_height, -flat_height+slopeheight, counterbore],slices=0);
}
if (head!="flat" && counterbore==0) {
if (in_list(head,["round","pan round","button","fillister","cheese"])) {
base = head=="fillister" ? 0.75*head_height :
head=="pan round" ? .6 * head_height :
head=="cheese" ? .7 * head_height :
0.1 * head_height;
head_size2 = head=="cheese" ?  head_size-2*tan(5)*head_height : head_size;
segs = segs(head_size);
cyl(l=base, d1=head_size, d2=head_size2,anchor=BOTTOM, $fn=segs)
attach(TOP)
zrot(180)
rotate_extrude($fn=segs)
intersection(){
arc(points=[[-head_size2/2,0], [0,-base+head_height * (head=="button"?4/3:1)], [head_size2/2,0]]);
square([head_size2, head_height-base]);
}
}
if (head=="pan flat")
cyl(l=head_height, d=head_size, rounding2=0.2*head_size, anchor=BOTTOM);
if (head=="socket")
cyl(l=head_height, d=head_size, anchor=BOTTOM, chamfer2=details? adj_diam/10:undef);
if (head=="socket ribbed"){
rib_size = [[2, .09],
[3, .09],
[6, .11],
[12, .135],
[20, .165]];
intersection() {
cyl(h=head_height/4, d=head_size, anchor=BOT)
attach(TOP) cyl(l=head_height*3/4, d=head_size, anchor=BOT, texture="trunc_ribs", tex_reps=[31,1],
tex_inset=true, tex_depth=-lookup(adj_diam,rib_size));
cyl(h=head_height,d=head_size, chamfer2=adj_diam/10, anchor=BOT);
}
}
if (head=="hex")
up(head_height/2)_nutshape(head_size,head_height,"hex",false,true);
}
}
union(){};
}
}
function nut(spec, shape, thickness, nutwidth, thread, tolerance, hole_oversize,
bevel,bevel1,bevel2,bevang=15,ibevel,ibevel1,ibevel2,blunt_start, blunt_start1, blunt_start2, anchor=BOTTOM, spin=0, orient=UP, oversize=0)
= no_function("nut");
module nut(spec, shape, thickness, nutwidth, thread, tolerance, hole_oversize,
bevel,bevel1,bevel2,bevang=15,ibevel,ibevel1,ibevel2,blunt_start, blunt_start1, blunt_start2, anchor=BOTTOM, spin=0, orient=UP, oversize=0)
{
dummyA = assert(is_undef(nutwidth) || (is_num(nutwidth) && nutwidth>0));
tempspec = _get_spec(spec, "nut_info", "nut",
thread=thread, shape=shape, thickness=thickness);
spec=_struct_reset(tempspec,[
["width", nutwidth],
["shaft_oversize", hole_oversize],
]);
dummy=_validate_nut_spec(spec);
$screw_spec = spec;
shape = struct_val(spec, "shape");
pitch =  struct_val(spec, "pitch") ;
threadspec = pitch==0 ? undef : thread_specification(spec, internal=true, tolerance=tolerance);
nutwidth = struct_val(spec, "width");
thickness = struct_val(spec, "thickness");
threaded_nut(
nutwidth=nutwidth,
id=pitch==0 ? _nominal_diam(spec)
: [mean(struct_val(threadspec, "d_minor")),
mean(struct_val(threadspec, "d_pitch")),
mean(struct_val(threadspec, "d_major"))],
pitch = pitch,
h=thickness,
shape=shape,
bevel=bevel,bevel1=bevel1,bevel2=bevel2,bevang=bevang,
ibevel=ibevel,ibevel1=ibevel1,ibevel2=ibevel2,
blunt_start=blunt_start, blunt_start1=blunt_start1, blunt_start2=blunt_start2,
anchor=anchor,spin=spin,orient=orient) children();
}
module nut_trap_side(trap_width, spec, shape, thickness, nutwidth, anchor=BOT, orient, spin, poke_len=0, poke_diam) {
dummy9=assert(is_num(trap_width), "trap_width is missing or the wrong type");
tempspec = _get_spec(spec, "nut_info", "nut_trap", shape=shape, thickness=thickness);
nutdata = _struct_reset(tempspec, [["width", nutwidth]]);
$screw_spec = is_def(spec) ? nutdata : $screw_spec;
dummy8 = _validate_nut_spec(nutdata);
nutwidth = struct_val(nutdata,"width")+2*get_slop();
dummy = assert(is_num(poke_len) && poke_len>=0, "poke_len must be a nonnegative number")
assert(is_undef(poke_diam) || (is_num(poke_diam) && poke_diam>0), "poke_diam must be a positive number")
assert(is_num(trap_width) && trap_width>=nutwidth/2, str("trap_width is smaller than nut width: ",nutwidth));
nutthickness = struct_val(nutdata, "thickness")+2*get_slop();
cubesize = [trap_width, nutwidth,nutthickness];
halfwidth = shape=="square" ? nutwidth/2 : nutwidth/sqrt(3);
shift = cubesize[0]/2 - halfwidth/2;
default_tag("remove")
attachable(size=cubesize+[halfwidth,0,0], offset=[shift,0,0],anchor=anchor,orient=orient,spin=spin)
{
union(){
if (shape=="square") left(nutwidth/2) cuboid(cubesize+[halfwidth,0,0],anchor=LEFT);
else {
cuboid(cubesize,anchor=LEFT);
linear_extrude(height=nutthickness,center=true)hexagon(id=nutwidth);
}
if (poke_len>0)
xcyl(l=poke_len, d=default(poke_diam, nutthickness), anchor=RIGHT);
}
children();
}
}
module nut_trap_inline(length, spec, shape, l, height, h, nutwidth, anchor, orient, spin) {
tempspec = _get_spec(spec, "nut_info", "nut_trap", shape=shape, thickness=undef);
nutdata = _struct_reset(tempspec, [["width", nutwidth]]);
$screw_spec = is_def(spec) ? nutdata : $screw_spec;
dummy = _validate_nut_spec(nutdata);
length = one_defined([l,length,h,height],"l,length,h,height");
assert(is_num(length) && length>0, "length must be a positive number");
nutwidth = struct_val(nutdata,"width")+2*get_slop();
default_tag("remove"){
if (shape=="square")
cuboid([nutwidth,nutwidth,length], anchor=anchor, orient=orient, spin=spin) children();
else
linear_sweep(hexagon(id=nutwidth),height=length, anchor=anchor,orient=orient, spin=spin) children();
}
}
function screw_info(name, head, drive, thread, drive_size, shaft_oversize, head_oversize, _origin) =
assert(is_string(name), "Screw specification must be a string")
let(
thread = is_undef(thread) || thread==true ? "coarse"
: thread==false || thread=="none" ? 0
: thread,
head = default(head,"none"),
type=_parse_screw_name(name),
drive_info = _parse_drive(drive, drive_size),
drive=drive_info[0],
screwdata =   type[0] == "english" ? _screw_info_english(type[1],type[2], head, thread, drive)
: type[0] == "metric" ? _screw_info_metric(type[1], type[2], head, thread, drive)
: []
)
assert(is_def(struct_val(screwdata,"head")),str("Screw head \"",head,"\" unknown or unsupported for specified screw"))
_struct_reset(screwdata,
[
["drive_depth", drive_info[2]],
["length", type[3]],
["drive_size", drive_info[1]],
["name", name],
["shaft_oversize", shaft_oversize],
["head_oversize", head_oversize],
["origin",_origin]
]);
function nut_info(name, shape, thickness, thread, hole_oversize=0, width, _origin) =
assert(is_undef(thickness) || (is_num(thickness) && thickness>0) ||
in_list(_downcase_if_str(thickness),["thin","normal","thick","undersized","din"]),
"thickness must be a positive number of one of \"thin\", \"thick\", \"normal\", \"undersized\", or \"DIN\"")
let(
shape = _downcase_if_str(default(shape,"hex")),
thickness = _downcase_if_str(default(thickness, "normal"))
)
assert(is_string(name), str("Nut nameification must be a string ",name))
assert(in_list(shape, ["hex","square"]), "Nut shape must be \"hex\" or \"square\"")
assert(is_undef(width) || (is_num(width) && width>0), "Specified width must be a positive number")
let(
type = _parse_screw_name(name),
thread = is_undef(thread) || thread==true ? "coarse"
: thread==false || thread=="none" ? 0
: thread,
nutdata = type[0]=="english" ? _nut_info_english(type[1],type[2], thread, shape, thickness, width)
: type[0]=="metric" ?  _nut_info_metric(type[1],type[2], thread, shape, thickness, width)
: []
)
_struct_reset(nutdata, [["name", name],
["shaft_oversize",hole_oversize],
["width", width],
["origin",_origin]
]);
function _nut_info_english(diam, threadcount, thread, shape, thickness, width) =
assert(!is_string(thickness) || in_list(thickness,["normal","thin","thick"]),
"You cannot use thickness \"DIN\" or \"undersized\" with English nuts")
let(
screwspec=_screw_info_english(diam, threadcount, head="none", thread=thread),
diameter = struct_val(screwspec,"diameter")/INCH,
normal = [
["#0", [ 3/64 , 5/32  ]],
["#1", [ 3/64 , 5/32  ]],
["#2", [ 1/16 , 3/16  ]],
["#3", [ 1/16 , 3/16  ]],
["#4", [ 3/32 ,  1/4  ]],
["#5", [ 7/64 , 5/16  ]],
["#6", [ 7/64 , 5/16  ]],
["#8", [  1/8 ,11/32  ]],
["#10",[  1/8 ,  3/8  ]],
["#12",[ 5/32 , 7/16  ]],
[1/4,  [ 7/32 , 7/16  ]],
],
thin = [
[1/4,  [ 5/32]],
[5/16, [ 3/16]],
[3/8,  [ 7/32]],
[7/16, [  1/4]],
[1/2,  [ 5/16]],
[9/16, [ 5/16]],
[5/8,  [  3/8]]
],
thick = [
[1/4,  [9/32 ]],
[5/16, [21/64]],
[3/8,  [13/32]],
[7/16, [29/64]],
[1/2,  [9/16]],
[9/16, [39/64]],
[5/8,  [23/32]],
[3/4,  [13/16]],
[7/8,  [29/32]],
[1,    [1]],
[1+1/8,[1+5/32]],
[1+1/4,[1+1/4]],
[1+3/8,[1+3/8]],
[1+1/2,[1+1/2]]
]
)
assert(is_num(thickness) || thickness=="normal" || diameter >=1/4,
str("No ", thickness, " nut available at requested thread size"))
assert(diameter <= 1.5, "No thickness available for nut diameter over 1.5 inches")
assert(shape=="hex" || thickness=="normal" || is_num(thickness),"Square nuts only come in normal thickness")
let(
table = thickness=="normal" ? normal
: thickness=="thick" ? thick
: thickness=="thin"  ? thin
: [],
entry = struct_val(table, diam),
thickness = is_num(thickness) ? thickness/INCH
: is_def(entry) ? entry[0]
: shape=="square" ? ( approx(diameter,1.125) ? 1
: quantdn(7/8 * diameter,1/64))
: thickness=="thin" ? (diameter < 1+3/16 ? quantdn(0.5*diameter + 3/64,1/64)
: 0.5*diameter + 3/32)
: diameter < 11/16 ? quantdn(7/8*diameter,1/64)
: diameter < 1+3/16 ? 7/8*diameter - 1/64
: 7/8 * diameter - 1/32,
width = is_num(width) ? width/INCH
: is_def(entry[1]) ? entry[1]
: shape=="square" ? (diameter<5/8 ? quantup(1.5*diameter,1/16)+1/16 : 1.5*diameter)
: quantup(1.5*diameter,1/16)
)
[["type","nut_info"],
["system", "UTS"],
["diameter", struct_val(screwspec, "diameter")],
["pitch", struct_val(screwspec,"pitch")],
["width", width*INCH],
["thickness", thickness*INCH],
["shape", shape]];
function _downcase_if_str(s) = is_string(s) ? downcase(s) : s;
function _nut_info_metric(diam, pitch, thread, shape, thickness, width) =
let(
screwspec=_screw_info_metric(diam, pitch, head="none", thread=thread),
diameter = struct_val(screwspec,"diameter"),
ISO_table =
[
[1.6,   [3.2 ,     1.2,       1.3,       1.0   ]],
[2,     [4   ,     1.5,       1.6,       1.2   ]],
[2.5,   [5   ,     1.875,     2,         1.6   ]],
[3,     [5.5 ,     2.25,      2.4,       1.8   ]],
[4,     [7   ,     3,         3.2,       2.2   ]],
[5,     [8   ,     4.5 ,      4.7,       2.7,      5.1]],
[6,     [10  ,     5,         5.2,       3.2,      5.7]],
[8,     [13  ,     6.675,     6.8,      undef,      7.5]],
[10,    [16  ,     8.25,      8.4,      undef,      9.3]],
[12,    [18  ,     10.5,     10.8,      undef,     12  ]],
[16,    [24  ,     14.5,     14.8,      undef,     16.4]],
[20,    [30  ,     17.5,     18,        undef,     20.3]],
[24,    [36  ,     21,       21.5,      undef,     23.9]],
[30,    [46  ,     25,       25.6,      undef,     28.6]],
[36,    [55  ,     30,       31,        undef,     34.7]],
[42,    [65  ,     33,       34,        undef      ]],
[48,    [75  ,     37,       38,        undef      ]],
[56,    [85  ,     44,       45,        undef      ]],
[64,    [95  ,     50,       51,        undef      ]],
[3.5,   [ 6,       2.675,     2.8,      2          ]],
[14,    [21,      12.5,      12.8,      undef,     14.1]],
[18,    [27,      15.5,      15.8,      undef,     17.6]],
[22,    [34,      19,        19.4,      undef,     21.8]],
[27,    [41,      23,        23.8,      undef,     26.7]],
[33,    [50,      28,        28.7,      undef,     32.5]],
[39,    [60,      33,        33.4,      undef      ]],
[45,    [70,      35,        36,        undef      ]],
[52,    [80,      41,        42,        undef      ]],
[60,    [90,      47,        48,        undef      ]]
],
DIN_table =
[
[   1,    [   2.5,    0.8,   undef]],
[   1.2,  [   3,      1  ,   undef]],
[   1.4,  [   3,      1.2,   undef]],
[   1.6,  [   3.2,    1.3,   undef,      1.0]],
[   2,    [   4,      1.6,   undef,      1.2]],
[   2.5,  [   5,      2  ,   undef,      1.6]],
[   3,    [   5.5,    2.4,   undef,      1.8]],
[   3.5,  [   6,      2.8,   undef,      2.0]],
[   4,    [   7,      3.2,     2.8,      2.2]],
[   5,    [   8,      4,       3.5,      2.7]],
[   6,    [  10,      5,       4  ,      3.2]],
[   7,    [  11,      5.5,     4  ]],
[   8,    [  13,      6.5,     5        ]],
[  10,    [  17,      8,       6        ]],
[  12,    [  19,     10,       7  ]],
[  14,    [  22,     11,       8  ]],
[  16,    [  24,     13,       8  ]],
[  18,    [  27,     15,       9  ]],
[  20,    [  30,     16,       9  ]],
[  22,    [  32,     18,      10  ]],
[  24,    [  36,     19,      10  ]],
[  27,    [  41,     22,      12  ]],
[  30,    [  46,     24,      12  ]],
[  33,    [  50,     26,      14  ]],
[  36,    [  55,     29,      14  ]],
[  39,    [  60,     31,      16  ]],
[  42,    [  65,     34,      16  ]],
[  45,    [  70,     36,      18  ]],
[  48,    [  75,     38,      18  ]],
[  52,    [  80,     42,      20  ]],
[  56,    [  85,     45]],
[  60,    [  90,     48]],
[  64,    [  95,     51]],
[  68,    [ 100,     54]],
[  72,    [ 105,     58]],
[  76,    [ 110,     61]],
[  80,    [ 115,     64]],
[  85,    [ 120,     68]],
[  90,    [ 130,     72]],
[ 100,    [ 145,     80]],
[ 110,    [ 155,     88]],
[ 125,    [ 180,    100]],
[ 140,    [ 200,    112]],
[ 160,    [ 230,    128]]
],
useDIN = thickness=="din" || thickness=="undersized" || shape=="square",
entry = struct_val(useDIN ? DIN_table : ISO_table, diameter),
width = is_def(width) ? width
: entry[0],
thickind = useDIN && thickness=="thin" ? 3
: useDIN ? 1
: thickness=="normal" ? 2
: thickness=="thin" ? 3
: thickness=="thick" ? 4
: undef,
thickness = is_num(thickness) ? thickness
: is_def(entry[thickind]) ? entry[thickind]
: thickness=="thin" && diameter > 8 ? diam/2
: undef
)
assert(is_def(thickness) && is_def(width), "Unknown thickness, size and shape combination for nut")
[["type","nut_info"],
["system", "ISO"],
["diameter", struct_val(screwspec, "diameter")],
["pitch", struct_val(screwspec,"pitch")],
["width", width],
["thickness", thickness],
["shape", shape]];
function _screw_info_english(diam, threadcount, head, thread, drive) =
let(
diameter = is_string(diam) ? parse_int(substr(diam,1))*0.013 +0.06
: diam,
diamgroup = diameter<7/16 ? 0
: diameter==7/16 ? 1
: 2,
pitch =
is_num(thread) ? thread :
is_def(threadcount) ? INCH/threadcount :
let(
tind=struct_val([["coarse",0],["unc",0],
["fine",1],["unf",1],
["extra fine",2],["extrafine",2],["unef",2]],
downcase(thread)),
dummy = assert(is_def(tind), str("Unknown thread type, \"",thread,"\"")),
UTS_thread = [
["#0", [undef,    80, undef]],
["#1", [   64,    72, undef]],
["#2", [   56,    64, undef]],
["#3", [   48,    56, undef]],
["#4", [   40,    48, undef]],
["#5", [   40,    44, undef]],
["#6", [   32,    40, undef]],
["#8", [   32,    36, undef]],
["#10",[   24,    32, undef]],
["#12",[   24,    28,    32]],
[1/4,  [   20,    28,    32]],
[5/16, [   18,    24,    32]],
[3/8,  [   16,    24,    32]],
[7/16, [   14,    20,    28]],
[1/2,  [   13,    20,    28]],
[9/16, [   12,    18,    24]],
[5/8,  [   11,    18,    24]],
[3/4,  [   10,    16,    20]],
[7/8,  [    9,    14,    20]],
[1,    [    8,    12,    20]],
[1.125,[    7,    12,    18]],
[1.25, [    7,    12,    18]],
[1.375,[    6,    12,    18]],
[1.5,  [    6,    12,    18]],
[1.75, [    5, undef, undef]],
[2,    [  4.5, undef, undef]],
],
tentry = struct_val(UTS_thread, diam)
)
assert(is_def(tentry), str("Unknown screw size, \"",diam,"\""))
assert(is_def(tentry[tind]), str("No ",thread," pitch known for screw size, \"",diam,"\""))
INCH / tentry[tind],
head_data =
head=="none" ? let (
UTS_setscrew = [
["#0", [0.028,   0.050,   undef,     undef,       0.012,       0.018]],
["#1", [0.035,   0.060,   undef,     undef,       0.014,       0.018]],
["#2", [0.035,   0.060,   undef,     undef,       0.016,       0.022]],
["#3", [0.05 ,   0.070,   undef,     undef,       0.018,       0.025]],
["#4", [0.05 ,   0.045,      6,      0.027,       0.021,       0.028]],
["#5", [1/16 ,   0.080,      7,      0.036,       0.023,       0.031]],
["#6", [1/16 ,   0.080,      7,      0.036,       0.025,       0.035]],
["#8", [5/64 ,   0.090,      8,      0.041,       0.029,       0.041]],
["#10",[3/32 ,   0.100,      10,     0.049,       0.032,       0.048]],
["#12",[undef,   undef,   undef,    undef,        0.038,       0.056]],
[1/4,  [1/8  ,   0.125,      15,     0.068,       0.045,       0.063]],
[5/16, [5/32 ,   0.156,      25,     0.088,       0.051,       0.078]],
[3/8,  [3/16 ,   0.188,      30,     0.097,       0.064,       0.094]],
[7/16, [7/32 ,   0.219,      40,     0.117,       0.072,       0.109]],
[1/2,  [1/4  ,   0.250,      45,     0.137,       0.081,       0.125]],
[9/16, [undef,   undef,   undef,    undef,        0.091,       0.141]],
[5/8,  [5/16 ,   0.312,      55,     0.202,       0.102,       0.156]],
[3/4,  [3/8  ,   0.375,      60,     0.202,       0.129,       0.188]],
[7/8,  [1/2  ,   0.500,      70,     0.291]],
[1,    [9/16 ,   0.562,      70,     0.291]],
[1.125,[9/16 ,   0.562]],
[1.25, [5/8  ,   0.625]],
[1.375,[5/8  ,   0.625]],
[1.5,  [3/4  ,   0.750]],
[1.75, [1    ,   1.000]],
[2,    [1    ,   1.000]],
],
entry = struct_val(UTS_setscrew, diam),
dummy=assert(is_def(entry), str("Screw size ",diam," unsupported for headless screws")),
drive_dims = drive == "hex" ? [["drive_size", INCH*entry[0]], ["drive_depth", INCH*entry[1]]]
: drive == "torx" ? [["drive_size", entry[2]], ["drive_depth", INCH*entry[3]]]
: drive == "slot" ? [["drive_size", INCH*entry[4]], ["drive_depth", INCH*entry[5]]]
: []
) concat([["head","none"]], drive_dims)
: head=="hex" ? let(
UTS_hex = [
["#2", [    1/8,   1/16]],
["#4", [   3/16,   1/16]],
["#6", [    1/4,   3/32]],
["#8", [    1/4,   7/64]],
["#10",[   5/16,    1/8]],
["#12",[   5/16,   5/32]],
[1/4,  [   7/16,   5/32]],
[5/16, [    1/2,  13/64]],
[3/8,  [   9/16,    1/4]],
[7/16, [    5/8,  19/64]],
[1/2,  [    3/4,  11/32]],
[9/16, [  13/16,  23/64]],
[5/8,  [  15/16,  27/64]],
[3/4,  [  1.125,    1/2]],
[7/8,  [ 1+5/16,  37/64]],
[1,    [    1.5,  43/64]],
[1.125,[1+11/16,  11/16]],
[1.25, [  1+7/8,  27/32]],
[1.5,  [   2.25,  15/16]],
[1.75, [  2+5/8, 1+3/32]],
[2,    [      3, 1+7/32]],
],
entry = struct_val(UTS_hex, diam)
)
assert(is_def(entry), str("Screw size ",diam," unsupported for head type \"",head,"\""))
[["head", "hex"], ["head_size", INCH*entry[0]], ["head_height", INCH*entry[1]]]
: in_list(head,["socket","socket ribbed"]) ? let(
UTS_socket = [
["#0", [  0.096,  0.05, 6,         0.025,      0.027]],
["#1", [  0.118,  1/16, 7,         0.031,      0.036]],
["#2", [   9/64,  5/64, 8,         0.038,      0.037]],
["#3", [  0.161,  5/64, 8,         0.044,      0.041]],
["#4", [  0.183,  3/32, 10,        0.051,      0.049]],
["#5", [  0.205,  3/32, 10,        0.057,      0.049]],
["#6", [  0.226,  7/64, 15,        0.064,      0.058]],
["#8", [  0.270,  9/64, 25,        0.077,      0.078]],
["#10",[   5/16,  5/32, 27,        undef,      0.088]],
["#12",[  0.324,  5/32, 27,        undef,      0.088]],
[1/4,  [    3/8,  3/16, 30,        undef,      0.097]],
[5/16, [  15/32,   1/4, 45,        undef,      0.137]],
[3/8,  [   9/16,  5/16, 50,        undef,      0.155]],
[7/16, [  21/32,   3/8, 55,        undef,      0.202]],
[1/2,  [    3/4,   3/8, 55,        undef,      0.202]],
[9/16, [  27/32,  7/16, 60,        undef,      0.240]],
[5/8,  [  15/16,   1/2, 70,        undef,      0.291]],
[3/4,  [  1.125,   5/8, 80,        undef,      0.332]],
[7/8,  [ 1+5/16,   3/4, 100,       undef,      0.425]],
[1,    [    1.5,   3/4, 100,       undef,      0.425]],
[1.125,[1+11/16,   7/8, undef,     undef,      undef]],
[1.25, [  1+7/8,   7/8, undef,     undef,      undef]],
[1.375,[ 2+1/16,     1, undef,     undef,      undef]],
[1.5,  [   2.25,     1, undef,     undef,      undef]],
[1.75, [  2+5/8,  1.25, undef,     undef,      undef]],
[2,    [      3,   1.5, undef,     undef,      undef]],
],
entry = struct_val(UTS_socket, diam),
dummy=assert(is_def(entry), str("Screw size ",diam," unsupported for head type \"",head,"\"")),
hexdepth = is_def(entry[3]) ? entry[3]
: is_def(diameter) ? diameter/2
: undef,
drive_size =  drive=="hex" ? [["drive_size",INCH*entry[1]], ["drive_depth",INCH*hexdepth]] :
drive=="torx" ? [["drive_size",entry[2]],["drive_depth",INCH*entry[4]]] : []
)
concat([["head",head],["head_size",INCH*entry[0]], ["head_height", INCH*diameter]],drive_size)
: head=="pan" ? let (
UTS_pan = [
["#0", [0.116,   0.039,   0.044,        0,          0.067,          0.013,           0.039,       0.023,         0.022]],
["#1", [0.142,   0.046,   0.053,        0,          0.085,          0.015,           0.049,       0.027,         0.027]],
["#2", [0.167,   0.053,   0.063,        1,          0.104,          0.017,           0.059,       0.031,         0.031,      8]],
["#3", [0.193,   0.060,   0.071,        1,          0.112,          0.019,           0.068,       0.035,         0.036]],
["#4", [0.219,   0.068,   0.080,        1,          0.122,          0.019,           0.078,       0.039,         0.040,     10]],
["#5", [0.245,   0.075,   0.089,        2,          0.158,          0.028,           0.083,       0.043,         0.045]],
["#6", [0.270,   0.082,   0.097,        2,          0.166,          0.028,           0.091,       0.048,         0.050,     15]],
["#8", [0.322,   0.096,   0.115,        2,          0.182,          0.030,           0.108,       0.054,         0.058,     20]],
["#10",[0.373,   0.110,   0.133,        2,          0.199,          0.031,           0.124,       0.060,         0.068,     25]],
["#12",[0.425,   0.125,   0.151,        3,          0.259,          0.034,           0.141,       0.067,         0.077]],
[1/4,  [0.492,   0.144,   0.175,        3,          0.281,          0.036,           0.161,       0.075,         0.087,     30]],
[5/16, [0.615,   0.178,   0.218,        4,          0.350,          0.059,           0.193,       0.084,         0.106]],
[3/8,  [0.740,   0.212,   0.261,        4,          0.389,          0.065,           0.233,       0.094,         0.124]],
],
htind = drive=="slot" ? 1 : 2,
entry = struct_val(UTS_pan, diam),
dummy=assert(is_def(entry), str("Screw size ",diam," unsupported for head type \"",head,"\"")),
drive_size = drive=="phillips" ? [["drive_size", entry[3]],
["drive_depth",INCH*entry[6]]]
: [["drive_size", INCH*entry[7]],
["drive_depth",INCH*entry[8]]])
concat([["head","pan round"], ["head_size", INCH*entry[0]], ["head_height", INCH*entry[htind]]], drive_size)
: head=="button" || head=="round" ? let(
UTS_button = [
["#0", [0.114,    0.032,   undef,   0.035,  5    , 0.020, 0.015]],
["#1", [0.139,    0.039,   undef,   3/64,   5    , 0.028, 0.022]],
["#2", [0.164,    0.046,   undef,   3/64,   6    , 0.028, 0.023]],
["#3", [0.188,    0.052,   undef,   1/16,   undef, 0.035, undef]],
["#4", [0.213,    0.059,   undef,   1/16,   8    , 0.035, 0.032]],
["#5", [0.238,    0.066,   undef,   5/64,   10   , 0.044, 0.038]],
["#6", [0.262,    0.073,   undef,   5/64,   10   , 0.044, 0.038]],
["#8", [0.312,    0.087,   undef,   3/32,   15   , 0.052, 0.045]],
["#10",[0.361,    0.101,   undef,   1/8,    25   , 0.070, 0.052]],
["#12",[0.413,    0.114,   undef,   1/8,    undef, 0.070, undef]],
[1/4,  [0.437,    0.132,   undef,   5/32,   27   , 0.087, 0.068]],
[5/16, [0.547,    0.166,   undef,   3/16,   40   , 0.105, 0.090]],
[3/8,  [0.656,    0.199,   undef,   7/32,   45   , 0.122, 0.106]],
[7/16, [0.750,    0.220,   undef,   1/4,    undef, 0.193, undef]],
[1/2,  [0.875,    0.265,   undef,   5/16,   55   , 0.175, 0.158]],
[5/8,  [1.000,    0.331,   undef,   3/8,    60   , 0.210, 0.192]],
[3/4,  [1.1,      0.375,   undef,   7/16,   undef, 0.241]],
],
UTS_round = [
["#0", [0.113, 0.053, 0, undef, undef]],
["#1", [0.138, 0.061, 0, undef, undef]],
["#2", [0.162, 0.069, 1, undef, undef, 0.100, 0.017, 0.053, 0.031, 0.048]],
["#3", [0.187, 0.078, 1, undef, undef, 0.109, 0.018, 0.062, 0.035, 0.053]],
["#4", [0.211, 0.086, 1, undef, undef, 0.118, 0.019, 0.072, 0.039, 0.058]],
["#5", [0.236, 0.095, 2, undef, undef, 0.154, 0.027, 0.074, 0.043, 0.063]],
["#6", [0.260, 0.103, 2, undef, undef, 0.162, 0.027, 0.084, 0.048, 0.068]],
["#8", [0.309, 0.120, 2, undef, undef, 0.178, 0.030, 0.101, 0.054, 0.077]],
["#10",[0.359, 0.137, 2, undef, undef, 0.195, 0.031, 0.119, 0.060, 0.087]],
["#12",[0.408, 0.153, 3, undef, undef, 0.249, 0.032, 0.125, 0.067, 0.096]],
[1/4,  [0.472, 0.175, 3, undef, undef, 0.268, 0.034, 0.147, 0.075, 0.109]],
[5/16, [0.590, 0.216, 3, undef, undef, 0.308, 0.040, 0.187, 0.084, 0.132]],
[3/8,  [0.708, 0.256, 4, undef, undef, 0.387, 0.064, 0.228, 0.094, 0.155]],
[1/2,  [0.813, 0.355, 4, undef, undef, 0.416, 0.068, 0.256, 0.106, 0.211]]
],
entry = struct_val(head=="button" ? UTS_button : UTS_round, diam),
dummy=assert(is_def(entry), str("Screw size ",diam," unsupported for head type \"",head,"\"")),
drive_index = drive=="phillips" ? 2 :
drive=="hex" ? 3 :
drive=="torx" ? 4 : undef,
drive_size = drive=="phillips" && head=="round" ? [["drive_size", entry[2]],
["drive_depth",INCH*entry[7]]]
: drive=="slot" && head=="round" ?  [["drive_size", INCH*entry[8]],
["drive_depth",u_mul(INCH,entry[9])]]
: drive=="hex" && head=="button" ? [["drive_size", INCH*entry[drive_index]],
["drive_depth", u_mul(INCH,entry[5])]]
: drive=="torx" && head=="button" ? [["drive_size", entry[drive_index]],
["drive_depth", u_mul(INCH,entry[6])]]
: is_def(drive_index) && head=="button" ? [["drive_size", entry[drive_index]]] : []
)
concat([["head",head],["head_size",INCH*entry[0]], ["head_height", INCH*entry[1]]],drive_size)
: head=="fillister" ? let(
UTS_fillister = [
["#0", [0.096, 0.055, 0.023, 0.025, 0.067, 0.039, 0.013, 0]],
["#1", [0.118, 0.069, 0.027, 0.031, 0.085, 0.049, 0.015,  ]],
["#2", [0.140, 0.083, 0.031, 0.037, 0.104, 0.059, 0.017,  ]],
["#3", [0.161, 0.095, 0.035, 0.043, 0.112, 0.068, 0.019, 1]],
["#4", [0.183, 0.107, 0.039, 0.048, 0.122, 0.078, 0.019, 1]],
["#5", [0.205, 0.120, 0.043, 0.054, 0.143, 0.067, 0.027, 2]],
["#6", [0.226, 0.132, 0.048, 0.060, 0.166, 0.091, 0.028, 2]],
["#8", [0.270, 0.156, 0.054, 0.071, 0.182, 0.108, 0.030, 2]],
["#10",[0.313, 0.180, 0.060, 0.083, 0.199, 0.124, 0.031, 2]],
["#12",[0.357, 0.205, 0.067, 0.094, 0.259, 0.141, 0.034, 3]],
[1/4,  [0.414, 0.237, 0.075, 0.109, 0.281, 0.161, 0.036, 3]],
[5/16, [0.518, 0.295, 0.084, 0.137, 0.322, 0.203, 0.042, 3]],
[3/8,  [0.622, 0.355, 0.094, 0.164, 0.389, 0.233, 0.065, 4]],
],
entry = struct_val(UTS_fillister, diam),
dummy=assert(is_def(entry), str("Screw size ",diam," unsupported for head type \"",head,"\"")),
drive_size = drive=="phillips" ? [["drive_size", entry[7]],
["drive_depth",INCH*entry[5]]]
: drive=="slot"?  [["drive_size", INCH*entry[2]],
["drive_depth",INCH*entry[3]]] : []
)
concat([["head", "fillister"], ["head_size", INCH*entry[0]], ["head_height", INCH*entry[1]]], drive_size)
: starts_with(head,"flat ") || head=="flat" ?
let(
headparts = str_split(head," ",keep_nulls=false),
partsok = [for (part=headparts) if (!in_list(part, ["flat","undercut","100","82","small","large","sharp"])) part],
dummy1=assert(partsok==[], str("Unknown flat head parameter(s) ",partsok)),
dummy2=assert(!(in_list("small",headparts) && in_list("large",headparts)), "Cannot specify large and small flat head at the same time"),
undercut = in_list("undercut", headparts),
small = in_list("small",headparts) || (!in_list("large",headparts) && drive!="hex" && drive!="torx"),
angle = in_list("100", headparts) ? 100 : 82,
dummy3=assert(!undercut || angle==82, "Cannot make undercut 100 degree screw"),
dummy4=assert(small || angle==82, "Only 82 deg large screws are supported"),
dummy5=assert(small || !undercut, "Undercut only supported for small flatheads"),
UTS_flat_small = [
["#0", [  0,     undef, 0.062, 0.035, 0.014,   0.023,   0.062, 0.035, 0.014]],
["#1", [  0,     undef, 0.070, 0.043, 0.015,   0.026,   0.070, 0.043, 0.015]],
["#2", [  1,     6    , 0.096, 0.055, 0.017,   0.031,   0.088, 0.048, 0.017]],
["#3", [  1,     undef, 0.100, 0.060, 0.018,   0.035,   0.099, 0.059, 0.018]],
["#4", [  1,     8    , 0.122, 0.081, 0.018,   0.039,   0.110, 0.070, 0.018]],
["#5", [  2,     undef, 0.148, 0.074, 0.027,   0.043,   0.122, 0.081, 0.018]],
["#6", [  2,     10   , 0.168, 0.094, 0.029,   0.048,   0.140, 0.066, 0.025]],
["#8", [  2,     15   , 0.182, 0.110, 0.030,   0.054,   0.168, 0.094, 0.029]],
["#10",[  2,     20   , 0.198, 0.124, 0.032,   0.060,   0.182, 0.110, 0.030]],
["#12",[  3,     undef, 0.262, 0.144, 0.035,   0.067,   0.226, 0.110, 0.030]],
[1/4,  [  3,     27   , 0.276, 0.160, 0.036,   0.075,   0.244, 0.124, 0.032]],
[5/16, [  4,     40   , 0.358, 0.205, 0.061,   0.084,   0.310, 0.157, 0.053]],
[3/8,  [  4,     40   , 0.386, 0.234, 0.065,   0.094,   0.358, 0.205, 0.061]],
[1/2,  [  4,     undef, 0.418, 0.265, 0.069,   0.106,   0.402, 0.252, 0.068]]
],
UTS_flat_small_100 = [
["#0", [  0,     undef, 0.054, 0.027, 0.013,   0.023]],
["#1", [  0,     undef, 0.062, 0.035, 0.014,   0.026]],
["#2", [  1,     6    , 0.088, 0.048, 0.012,   0.031]],
["#3", [  1,     undef, 0.096, 0.055, 0.014,   0.035]],
["#4", [  1,     8    , 0.110, 0.070, 0.018,   0.039]],
["#6", [  2,     10   , 0.148, 0.074, 0.027,   0.048]],
["#8", [  2,     15   , 0.162, 0.090, 0.028,   0.054]],
["#10",[  2,     20   , 0.178, 0.104, 0.030,   0.060]],
[1/4,  [  3,     27   , 0.240, 0.124, 0.033,   0.075]],
[5/16, [  4,     40   , 0.310, 0.157, 0.053,   0.084]],
[3/8,  [  4,     40   , 0.336, 0.182, 0.056,   0.094]],
],
UTS_flat_large = [
["#0", [ 0.117,   1/32,            3    ,     0.025,    0.016]],
["#1", [ 0.143,   3/64,            6    ,     0.031,    0.036]],
["#2", [ 0.168,   3/64,            6    ,     0.038,    0.036]],
["#3", [ 0.193,   1/16,            8    ,     0.044,    0.041]],
["#4", [ 0.218,   1/16,            10   ,     0.055,    0.038]],
["#5", [ 0.240,   5/64,            10   ,     0.061,    0.038]],
["#6", [ 0.263,   5/64,            15   ,     0.066,    0.045]],
["#8", [ 0.311,   3/32,            20   ,     0.076,    0.053]],
["#10",[ 0.359,    1/8,            25   ,     0.087,    0.061]],
[1/4,  [ 0.480,   5/32,            30   ,     0.111,    0.075]],
[5/16, [ 0.600,   3/16,            40   ,     0.135,    0.090]],
[3/8,  [ 0.720,   7/32,            45   ,     0.159,    0.106]],
[7/16, [ 0.781,    1/4,            50   ,     0.172,    0.120]],
[1/2,  [ 0.872,   5/16,            50   ,     0.220,    0.120]],
[5/8,  [ 1.112,    3/8,            55   ,     0.220,    0.158]],
[3/4,  [ 1.355,    1/2,            60   ,     0.248,    0.192]],
[7/8,  [ 1.604,   9/16,            undef,     0.297,    undef]],
[1,    [ 1.841,    5/8,            undef,     0.325,    undef]],
[1.125,[ 2.079,    3/4,            undef,     0.358,    undef]],
[1.25, [ 2.316,    7/8,            undef,     0.402,    undef]],
[1.375,[ 2.688,    7/8,            undef,     0.402,    undef]],
[1.5,  [ 2.938,      1,            undef,     0.435,    undef]],
],
entry = struct_val(    angle==100 ? UTS_flat_small_100
: small ? UTS_flat_small
: UTS_flat_large,
diam),
dummy=assert(is_def(entry), str("Screw size ",diam," unsupported for head type \"",head,"\"")),
a=[1.92+1.82, 1.88+1.8, 1.88+1.8]/2,
b=[.003+.013, .063+.073, .125+.135]/2,
smallsize = a[diamgroup]*diameter-b[diamgroup],
csmall=[2.04, 2, 2],
dsmall=[.003, .063, .125],
dlarge = [-.031, .031, .062],
sharpsize = small ? csmall[diamgroup]*diameter-dsmall[diamgroup]
: diameter < 0.1 ? [0.138,0.168,0.0822,0.0949][(diameter - 0.06)/.013]
: 2*diameter-dlarge[diamgroup],
largesize = lerp(entry[0],sharpsize,.20),
undercut_height = let(
a=[.432+.386, .417+.37, .417+.37]/2,
b=[.001+.005, .026+.029, .052+.055]/2
)
a[diamgroup]*diameter + b[diamgroup],
e=undercut ? [.202+.134, .192+.129, .192+.129]/2
: angle==100 ? [.222+.184]/2
: [.288+.192, .274+.184, .274+.184]/2,
f=undercut ? [.002, .012+.011, .024+.019]/2
: angle==100 ? [.0005+.004]/2
: [.004, .015+.017, .034+.027],
tipdepth_small = e[diamgroup]*diameter + f[diamgroup],
driveind = small && drive=="phillips" ? 0
: !small && drive=="hex" ? 1
: drive=="torx" ? 2
: undef,
drive_dims = small ? (
drive=="phillips" && !undercut ? [
["drive_depth",INCH*entry[3]]
]
: drive=="phillips" && undercut ?  [
["drive_depth",INCH*entry[7]]
]
: drive=="slot" ? [["drive_size", INCH*entry[5]],
["drive_depth", INCH*tipdepth_small]] :
[]
)
:
(
drive=="hex" ? [["drive_depth", INCH*entry[3]]] :
drive=="torx" ? [["drive_depth", INCH*entry[4]]] : []
)
)
[
["head","flat"],
["head_angle",angle],
["head_size", in_list("sharp",headparts) ? sharpsize*INCH
: small ? smallsize*INCH : largesize*INCH],
["head_size_sharp", sharpsize*INCH],
if (is_def(driveind)) ["drive_size", (drive=="hex"?INCH:1)*entry[driveind]],
if (undercut) ["head_height", undercut_height*INCH],
each drive_dims
]
: []
)
concat([
["type","screw_info"],
["system","UTS"],
["diameter",INCH*diameter],
["pitch", pitch],
["drive",drive]
],
head_data
);
function _screw_info_metric(diam, pitch, head, thread, drive) =
let(
pitch =
is_num(thread) ? thread :
is_def(pitch) ? pitch :
let(
tind=struct_val([["coarse",0],
["fine",1],
["extra fine",2],["extrafine",2],
["super fine",3],["superfine",3]],
downcase(thread)),
dummy = assert(is_def(tind), str("Unknown thread type, \"",thread,"\"")),
ISO_thread = [
[1  , [0.25,    0.2 ,   undef, undef,]],
[1.2, [0.25,    0.2 ,   undef, undef,]],
[1.4, [0.3 ,    0.2 ,   undef, undef,]],
[1.6, [0.35,    0.2 ,   undef, undef,]],
[1.7, [0.35,   undef,   undef, undef,]],
[1.8, [0.35,    0.2 ,   undef, undef,]],
[2  , [0.4 ,    0.25,   undef, undef,]],
[2.2, [0.45,    0.25,   undef, undef,]],
[2.3, [0.4 ,   undef,   undef, undef,]],
[2.5, [0.45,    0.35,   undef, undef,]],
[2.6, [0.45,   undef,   undef, undef,]],
[3  , [0.5 ,    0.35,   undef, undef,]],
[3.5, [0.6 ,    0.35,   undef, undef,]],
[4  , [0.7 ,    0.5 ,   undef, undef,]],
[5  , [0.8 ,    0.5 ,   undef, undef,]],
[6  , [1   ,    0.75,   undef, undef,]],
[7  , [1   ,    0.75,   undef, undef,]],
[8  , [1.25,    1   ,    0.75, undef,]],
[9  , [1.25,    1   ,    0.75, undef,]],
[10 , [1.5 ,    1.25,    1   ,  0.75,]],
[11 , [1.5 ,    1   ,    0.75, undef,]],
[12 , [1.75,    1.5 ,    1.25,  1,   ]],
[14 , [2   ,    1.5 ,    1.25,  1,   ]],
[16 , [2   ,    1.5 ,    1   , undef,]],
[18 , [2.5 ,    2   ,    1.5 ,  1,   ]],
[20 , [2.5 ,    2   ,    1.5 ,  1,   ]],
[22 , [2.5 ,    2   ,    1.5 ,  1,]],
[24 , [3   ,    2   ,    1.5 ,  1,]],
[27 , [3   ,    2   ,    1.5 ,  1,]],
[30 , [3.5 ,    3   ,    2   ,  1.5,]],
[33 , [3.5 ,    3   ,    2   ,  1.5,]],
[36 , [4   ,    3   ,    2   ,  1.5,]],
[39 , [4   ,    3   ,    2   ,  1.5,]],
[42 , [4.5 ,    4   ,    3   ,  2,]],
[45 , [4.5 ,    4   ,    3   ,  2,]],
[48 , [5   ,    4   ,    3   ,  2,]],
[52 , [5   ,    4   ,    3   ,  2,]],
[56 , [5.5 ,    4   ,    3   ,  2,]],
[60 , [5.5 ,    4   ,    3   ,  2,]],
[64 , [6   ,    4   ,    3   ,  2,]],
[68 , [6   ,    4   ,    3   ,  2,]],
[72 , [6   ,    4   ,    3   ,  2,]],
[80 , [6   ,    4   ,    3   ,  2,]],
[90 , [6   ,    4   ,    3   ,  2,]],
[100, [6   ,    4   ,    3   ,  2,]],
],
tentry = struct_val(ISO_thread, diam)
)
assert(is_def(tentry), str("Unknown screw size, M",diam))
assert(is_def(tentry[tind]), str("No ",thread," pitch known for M",diam))
tentry[tind],
head_data =
head=="none" ? let(
metric_setscrew =
[
[1.2, [undef, undef,   undef,    0.330,        0.460]],
[1.4, [0.7,   undef,   undef,    undef,        undef]],
[1.6, [0.7,   undef,   undef,    0.380,        0.650]],
[1.8, [0.7,   undef,   undef,    undef,        undef]],
[2,   [0.9,   undef,   undef,    0.380,        0.740]],
[2.5, [1.3,   undef,   undef,    0.530,        0.835]],
[3,   [1.5,     6,     0.77,     0.530,        0.925]],
[3.5, [undef, undef,   undef,    0.630,        1.085]],
[4,   [2,       8,     1.05,     0.730,        1.270]],
[5,   [2.5,    10,     1.24,     0.930,        1.455]],
[6,   [3,      15,     1.74,     1.130,        1.800]],
[8,   [4,      25,     2.24,     1.385,        2.250]],
[10,  [5,      40,     2.97,     1.785,        2.700]],
[12,  [6,      45,     3.48,     2.185,        3.200]],
[16,  [8,      55,     5.15]],
[20,  [10,   undef,    undef]],
],
entry = struct_val(metric_setscrew, diam),
dummy=assert(drive=="none" || is_undef(drive) || is_def(entry), str("Screw size M",diam," unsupported for headless screws")),
drive_dim = drive=="hex" ? [["drive_size", entry[0]], ["drive_depth", diam/2]]
: drive=="torx" ? [["drive_size", entry[1]], ["drive_depth", entry[2]]]
: drive=="slot" ? [["drive_size", entry[3]], ["drive_depth", entry[4]]]
: []
)
concat([["head","none"]], drive_dim)
: head=="hex" ? let(
metric_hex = [
[5, [8, 3.5]],
[6, [10,4]],
[8, [13, 5.3]],
[10, [17, 6.4]],
[12, [19, 7.5]],
[14, [22, 8.8]],
[16, [24, 10]],
[18, [27,11.5]],
[20, [30, 12.5]],
[24, [36, 15]],
[30, [46, 18.7]],
],
entry = struct_val(metric_hex, diam)
)
assert(is_def(entry), str("Screw size M",diam," unsupported for head type \"",head,"\""))
[["head", "hex"], ["head_size", entry[0]], ["head_height", entry[1]]]
: in_list(head,["socket","socket ribbed"]) ? let(
metric_socket = [
[1.4, [2.5,   1.3]],
[1.6, [3,     1.5]],
[2,   [3.8,   1.5,    6,        0.775]],
[2.5, [4.5,     2,    8,        0.975]],
[2.6, [5,       2,    8,        1.05]],
[3,   [5.5,   2.5,    10,       1.14]],
[3.5, [6.2,   2.5]]   ,
[4,   [7,       3,    25,       1.61]],
[5,   [8.5,     4,    27,       1.84]],
[6,   [10,      5,    30,       2.22]],
[7,   [12,      6]],
[8,   [13,      6,    45,       3.115]],
[10,  [16,      8,    50,       3.82]],
[12,  [18,     10,    55,       5.015]],
[14,  [21,     12,    60,       5.805]],
[16,  [24,     14,    70,       6.815]],
[18,  [27,     14,    80,       7.75]],
[20,  [30,     17,    90,       8.945]],
[22,  [33,     17]],
[24,  [36,     19,    100,     10.79]],
[27,  [40,     19]],
[30,  [45,     22]],
[33,  [50,     24]],
[36,  [54,     27]],
[42,  [63,     32]],
[48,  [72,     36]],
],
entry = struct_val(metric_socket, diam),
dummy=assert(is_def(entry), str("Screw size M",diam," unsupported for head type \"",head,"\"")),
drive_size =  drive=="hex" ? [["drive_size",entry[1]],["drive_depth",diam/2]] :
drive=="torx" ? [["drive_size", entry[2]], ["drive_depth", entry[3]]] :
[]
)
concat([["head",head],["head_size",entry[0]], ["head_height", diam]],drive_size)
: in_list(head,["pan","pan round","pan flat"]) ? let (
metric_pan = [
[1.6,   [3.2,   1  ,     1.3,        0,          undef,         undef,        undef,       0.4,      0.35]],
[2,     [4,     1.3,     1.6,        1,          1.82,          1.19,         0.48,        0.5,      0.5,        6,         0.7]],
[2.5,   [5,     1.5,     2,          1,          2.68,          1.53,         0.70,        0.6,      0.6,        8,         0.975]],
[3,     [5.6,   1.8,     2.4,        1,          2.90,          1.76,         0.74,        0.8,      0.7,        10,        1.14]],
[3.5,   [7,     2.1,     3.1,        2,          3.92,          1.95,         0.87,        1.0,      0.8,        15,        1.2]],
[4,     [8,     2.4 ,    3.1,        2,          4.40,          2.45,         0.93,        1.2,      1.0,        20,        1.465]],
[5,     [9.5,   3,       3.8,        2,          4.90,          2.95,         1.00,        1.2,      1.2,        25,        1.715]],
[6,     [12,    3.6,     4.6,        3,          6.92,          3.81,         1.14,        1.6,      1.4,        30,        2.22]],
[8,     [16,    4.8,     6,          4,          9.02,          4.88,         1.69,        2.0,      1.9,        45,        2.985]],
[10,    [20,    6.0,     7.5,        4,          10.18,         5.09,         1.84,        2.5,      2.4,        50,        3.82]],
],
type = head=="pan" ? (drive=="slot" ? "pan flat" : "pan round") : head,
htind = drive=="slot" ? 1 : 2,
entry = struct_val(metric_pan, diam),
dummy=assert(is_def(entry), str("Screw size M",diam," unsupported for head type \"",head,"\"")),
drive_size = drive=="phillips" ? [["drive_size", entry[3]],
["drive_depth",entry[5]],
]
: drive=="torx" ? [["drive_size", entry[9]], ["drive_depth", entry[10]]]
: drive=="slot" ? [["drive_size", entry[7]], ["drive_depth", entry[8]]]
: []
)
concat([["head",type], ["head_size", entry[0]], ["head_height", entry[htind]]], drive_size)
: head=="button" || head=="cheese" ? let(
metric_button = [
[1.6, [2.9,     0.8,    0.9, undef,    0.55]],
[2,   [3.5,     1.3,    1.3, undef,    0.69]],
[2.2, [3.8,     0.9,    1.3, undef,    0.76]],
[2.5, [4.6,     1.5,    1.5, undef,    0.87]],
[3,   [5.7,     1.65,   2,   undef,    1.04,                8,      0.81]],
[3.5, [5.7,     1.65,   2,   undef,    1.21]],
[4,   [7.6,     2.2,    2.5, undef,    1.30,                15,     1.3]],
[5,   [9.5,     2.75,   3,   undef,    1.56,                25,     1.56]],
[6,   [10.5,    3.3,    4,   undef,    2.08,                27,     2.08]],
[8,   [14,      4.4,    5,   undef,    2.60,                40,     2.3]],
[10,  [17.5,    5.5,    6,   undef,    3.12,                45,     2.69]],
[12,  [21,      6.6,    8,   undef,    4.16,                55,     4.02]],
[16,  [28,      8.8,    10,  undef,    5.2]],
],
metric_cheese = [
[1,   [2,     0.7,         undef,      undef]],
[1.2, [2.3,   0.8,         undef,      undef]],
[1.4, [2.6,   0.9,         undef,      undef]],
[1.6, [3,     1,           undef,      undef,         0.4,        0.45]],
[2,   [3.8,   1.3,         undef,      1    ,         0.5,        0.6,        undef,       undef]],
[2.5, [4.5,   1.6,         undef,      1    ,         0.6,        0.7,          2.7,        1.20]],
[3,   [5.5,   2,           undef,      2    ,         0.8,        0.85,         3.5,        0.86]],
[3.5, [6,     2.4,         undef,      2    ,         1.0,        1.0,          3.8,        1.15]],
[4,   [7,     2.6,         undef,      2    ,         1.2,        1.1,          4.1,        1.45]],
[5,   [8.5,   3.3,         undef,      2    ,         1.2,        1.3,          4.8,        2.14]],
[6,   [10,    3.9,         undef,      3    ,         1.6,        1.6,          6.2,        2.25]],
[8,   [13,    5,           undef,      3    ,         2.0,        2.0,          7.7,        3.73]],
[10,  [16,    6,           undef,      undef,         2.5,        2.4,        undef,       undef]]
],
metric_cheese_torx = [
[2,   [3.8,        1.55,         6,         0.775]],
[2.5, [4.5,        1.85,         8,         0.845]],
[3,   [5.5,        2.4,         10,         1.14]],
[3.5, [6,          2.6,         15,         1.2]],
[4,   [7,          3.1,         20,         1.465]],
[5,   [8.5,        3.65,        25,         1.715]],
[6,   [10,         4.4,         30,         2.095]],
[8,   [13,         5.8,         45,         2.855]],
[10,  [16,         6.9,         59,         3.235]]
],
entry = struct_val( head=="button" ? metric_button
: drive=="torx"? metric_cheese_torx
: metric_cheese,
diam),
dummy=assert(is_def(entry), str("Screw size M",diam," unsupported for head type \"",head,"\"")),
drive_index = drive=="phillips" ? 3
: drive=="hex" ? 2
: undef,
drive_dim = head=="button" && drive=="hex" ? [["drive_depth", entry[4]]]
: head=="button" && drive=="torx" ? [["drive_size", entry[5]],["drive_depth", entry[6]]]
: head=="cheese" && drive=="torx" ? [["drive_size", entry[2]],["drive_depth", entry[3]]]
: head=="cheese" && drive=="slot" ? [["drive_size", entry[4]], ["drive_depth", entry[5]]]
: head=="cheese" && drive=="phillips" ? [
["drive_depth", entry[7]],
]
:[],
drive_size = is_def(drive_index) ? [["drive_size", entry[drive_index]]] : []
)
concat([["head",head],["head_size",entry[0]], ["head_height", entry[1]]],drive_size, drive_dim)
: starts_with(head,"flat ") || head=="flat" ?
let(
headparts = str_split(head," ",keep_nulls=false),
partsok = [for (part=headparts) if (!in_list(part, ["flat","small","large","sharp","90"])) part],
dummy1=assert(partsok==[], str("Unknown flat head parameter(s) ",partsok)),
dummy2=assert(!(in_list("small",headparts) && in_list("large",headparts)), "Cannot specify large and small flat head at the same time"),
small = in_list("small",headparts) || (!in_list("large",headparts) && drive!="hex"),
metric_flat_large = [
[3,  [6.72,     5.54,      2  ,       1.1,        10,   0.96]],
[4,  [8.96,     7.53,      2.5,       1.5,        20,   1.34]],
[5,  [11.20,    9.43,      3  ,       1.9,        25,   1.54]],
[6,  [13.44,    11.34,     4  ,       2.2,        30,   1.91]],
[8,  [17.92,    15.24,     5  ,       3.0,        40,   2.3]],
[10, [22.4,     19.22,     6  ,       3.6,        50,   3.04]],
[12, [26.88,    23.12,     8  ,       4.3]],
[14, [30.8,     26.52,    10  ,       4.5]],
[16, [33.6,     29.01,    10  ,       4.8]],
[20, [40.32,    36.05,    12  ,       5.6]]
],
metric_flat_small = [
[1.6, [ 3.6,    2.85,         0,     1.6,    0.75,    undef,     0.4,         0.41,     undef,  undef  ]],
[2,   [ 4.4,    3.65,         0,     1.9,    1.05,     0.53,     0.5,         0.5,         6,    0.575 ]],
[2.5, [ 5.5,    4.55,         1,     2.9,    1.6,      0.74,     0.6,         0.625,       8,    0.725 ]],
[3,   [ 6.3,    5.35,         1,     3.2,    1.90,     0.79,     0.8,         0.725,      10,    0.765 ]],
[3.5, [ 8.2,    7.12,         2,     4.4,    2.15,     0.91,     1.0,         1.05,       15,    1.240 ]],
[4,   [ 9.4,    8.22,         2,     4.6,    2.35,     0.96,     1.2,         1.15,       10,    1.335 ]],
[5,   [10.4,    9.12,         2,     5.2,    2.95,     1.04,     1.2,         1.25,       25,    1.315 ]],
[6,   [12.6,   11.085,        3,     6.8,    3.25,     1.12,     1.6,         1.4,        30,    1.585 ]],
[8,   [17.3,   15.585,        4,     8.9,    4.30,     1.80,     2.0,         2.05,       45,    2.345 ]],
[10,  [20  ,   18.04,         4,    10.0,    5.40,    undef,     2.5,         2.3,        50,    2.605 ]],
[12,  [24  ,   21.75 ]],
[14,  [28  ,   25.25 ]],
[16,  [32  ,   28.75 ]],
[18,  [36  ,   32.2  ]],
[20,  [40  ,   35.7  ]]
],
entry = struct_val(small ? metric_flat_small : metric_flat_large, diam),
dummy=assert(is_def(entry), str("Screw size M",diam," unsupported for head type \"",head,"\"")),
driveind = small && drive=="phillips" ? 2
: !small && drive=="hex" ? 2
: !small && drive=="torx" ? 4
: small && drive=="torx" ? 8 : undef,
drive_dim = small && drive=="phillips" ? [
["drive_depth",entry[4]],
]
: small && drive=="slot" ? [["drive_size", entry[6]], ["drive_depth", entry[7]]]
: drive=="torx" ? [["drive_depth", entry[driveind+1]]]
: !small && drive=="hex" ? [["drive_depth", entry[3]]]
: [],
sharpsize = entry[0]
)
[
["head","flat"],
["head_angle",90],
["head_size", in_list("sharp",headparts) ? sharpsize
: small ? entry[1]
: lerp(entry[1],entry[0],.2)],
["head_size_sharp", sharpsize],
if (is_def(driveind)) ["drive_size", entry[driveind]],
each drive_dim
]
: []
)
concat(
[
["type","screw_info"],
["system","ISO"],
["diameter",diam],
["pitch", pitch],
["drive",drive]
],
head_data
);
function _is_positive(x) = is_num(x) && x>0;
function _validate_nut_spec(spec) =
let(
systemOK = in_list(struct_val(spec,"system"), ["UTS","ISO"]),
diamOK = _is_positive(struct_val(spec, "diameter")),
pitch = struct_val(spec,"pitch"),
pitchOK = is_undef(pitch) || (is_num(pitch) && pitch>=0),
shape = struct_val(spec, "shape"),
shapeOK = shape=="hex" || shape=="square",
thicknessOK = _is_positive(struct_val(spec, "thickness")),
widthOK = _is_positive(struct_val(spec, "width"))
)
assert(systemOK, str("Nut spec has invalid \"system\", ", struct_val(spec,"system"), ".  Must be \"ISO\" or \"UTS\""))
assert(diamOK, str("Nut spec has invalid \"diameter\", ", struct_val(spec,"diameter")))
assert(pitchOK, str("Nut spec has invalid \"pitch\", ", pitch))
assert(shapeOK, str("Nut spec has invalid \"shape\", ", shape, ".  Must be \"square\" or \"hex\""))
assert(thicknessOK, str("Nut spec thickness is not a postive number: ",struct_val(spec,"thickness")))
assert(widthOK, str("Nut spec width is not a postive number: ",struct_val(spec,"width")))
spec;
function _validate_screw_spec(spec) =
let(
systemOK = in_list(struct_val(spec,"system"), ["UTS","ISO"]),
diamOK = _is_positive(struct_val(spec, "diameter")),
pitch = struct_val(spec,"pitch"),
pitchOK = is_undef(pitch) || (is_num(pitch) && pitch>=0),
head = struct_val(spec,"head"),
headOK = head=="none" ||
(in_list(head, ["cheese","pan flat","pan round", "flat", "button","socket","socket ribbed", "fillister","round","hex"]) &&
_is_positive(struct_val(spec, "head_size"))),
flatheadOK = (head!="flat" || _is_positive(struct_val(spec,"head_size_sharp"))),
drive = struct_val(spec, "drive"),
driveOK = is_undef(drive) || drive=="none"
|| (_is_positive(struct_val(spec, "drive_depth")) && _is_positive(struct_val(spec, "drive_size")))
)
assert(systemOK, str("Screw spec has invalid \"system\", ", struct_val(spec,"system"), ".  Must be \"ISO\" or \"UTS\""))
assert(diamOK, str("Screw spec has invalid \"diameter\", ", struct_val(spec,"diameter")))
assert(pitchOK, str("Screw spec has invalid \"pitch\", ", pitch))
assert(headOK, "Screw head type invalid or unknown for your screw type and size")
assert(flatheadOK, "Flat head screw invalid because no \"head_size_sharp\" value is present.")
assert(driveOK, str("Screw drive type \"",drive,"\" invalid or unknown for your screw size or head type, \"",head,"\""))
spec;
function thread_specification(screw_spec, tolerance=undef, internal=false) =
let(
diam = _nominal_diam(screw_spec),
pitch = struct_val(screw_spec, "pitch"),
tspec = tolerance == 0 || tolerance=="none" ? _exact_thread_tolerance(diam, pitch)
:  struct_val(screw_spec,"system") == "ISO" ? _ISO_thread_tolerance(diam, pitch, internal, tolerance)
:  struct_val(screw_spec,"system") == "UTS" ? _UTS_thread_tolerance(diam, pitch, internal, tolerance)
:  assert(false,"Unknown screw system ",struct_val(screw_spec,"system"))
)
assert(min(struct_val(tspec,"d_minor"))>0, "Thread specification is too coarse for the diameter")
tspec;
