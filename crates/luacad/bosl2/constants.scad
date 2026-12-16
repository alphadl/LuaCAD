_UNDEF="LRG+HX7dy89RyHvDlAKvb9Y04OTuaikpx205CTh8BSI";
function get_slop() = is_undef($slop) ? 0 : $slop;
INCH = 25.4;
IDENT=ident(4);
LEFT  = [-1,  0,  0];
RIGHT = [ 1,  0,  0];
FRONT = [ 0, -1,  0];
FWD = FRONT;
FORWARD = FRONT;
BACK  = [ 0,  1,  0];
BOTTOM  = [ 0,  0, -1];
BOT = BOTTOM;
DOWN = BOTTOM;
TOP = [ 0,  0,  1];
UP = TOP;
CENTER = [ 0,  0,  0];
CTR = CENTER;
CENTRE = CENTER;
function EDGE(a,b) =
is_undef(b) ? str("edge",a)
: assert(in_list(a,[TOP,BOT,CTR,1,0,-1]),str("Invalid direction: ",a))
let(
choices=["bot_","","top_"],
ind=is_vector(a) ? a.z : a
)
str(choices[ind+1],"edge",b);
function FACE(i) = str("face",i);
SEGMENT = [true,true];
RAY = [true, false];
LINE = [false, false];
