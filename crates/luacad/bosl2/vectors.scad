function is_vector(v, length, zero, all_nonzero=false, eps=EPSILON) =
is_list(v) && len(v)>0 && []==[for(vi=v) if(!is_finite(vi)) 0]
&& (is_undef(length) || (assert(is_num(length))len(v)==length))
&& (is_undef(zero) || ((norm(v) >= eps) == !zero))
&& (!all_nonzero || all_nonzero(v)) ;
function add_scalar(v,s) =
assert(is_vector(v), "Input v must be a vector")
assert(is_finite(s), "Input s must be a finite scalar")
[for(entry=v) entry+s];
function v_mul(v1, v2) =
assert( is_list(v1) && is_list(v2) && len(v1)==len(v2), "Incompatible input")
[for (i = [0:1:len(v1)-1]) v1[i]*v2[i]];
function v_div(v1, v2) =
assert( is_vector(v1) && is_vector(v2,len(v1)), "Incompatible vectors")
[for (i = [0:1:len(v1)-1]) v1[i]/v2[i]];
function v_abs(v) =
assert( is_vector(v), "Invalid vector" )
[for (x=v) abs(x)];
function v_floor(v) =
assert( is_vector(v), "Invalid vector" )
[for (x=v) floor(x)];
function v_ceil(v) =
assert( is_vector(v), "Invalid vector" )
[for (x=v) ceil(x)];
function v_lookup(x, v) =
is_num(v[0][1])? lookup(x,v) :
let(
i = lookup(x, [for (i=idx(v)) [v[i].x,i]]),
vlo = v[floor(i)],
vhi = v[ceil(i)],
lo = vlo[1],
hi = vhi[1]
)
assert(is_vector(lo) && is_vector(hi),
"Result values must all be numbers, or all be vectors.")
assert(len(lo) == len(hi), "Vector result values must be the same length")
vlo.x == vhi.x? vlo[1] :
let( u = (x - vlo.x) / (vhi.x - vlo.x) )
lerp(lo,hi,u);
function unit(v, error=[[["ASSERT"]]]) =
assert(is_vector(v), "Invalid vector")
norm(v)<EPSILON? (error==[[["ASSERT"]]]? assert(norm(v)>=EPSILON,"Cannot normalize a zero vector") : error) :
v/norm(v);
function v_theta(v) =
assert( is_vector(v,2) || is_vector(v,3) , "Invalid vector")
atan2(v.y,v.x);
function vector_angle(v1,v2,v3) =
assert( ( is_undef(v3) && ( is_undef(v2) || same_shape(v1,v2) ) )
|| is_consistent([v1,v2,v3]) ,
"Bad arguments.")
assert( is_vector(v1) || is_consistent(v1), "Bad arguments.")
let( vecs = ! is_undef(v3) ? [v1-v2,v3-v2] :
! is_undef(v2) ? [v1,v2] :
len(v1) == 3   ? [v1[0]-v1[1], v1[2]-v1[1]]
: v1
)
assert(is_vector(vecs[0],2) || is_vector(vecs[0],3), "Bad arguments.")
let(
norm0 = norm(vecs[0]),
norm1 = norm(vecs[1])
)
assert(norm0>0 && norm1>0, "Zero length vector.")
acos(constrain((vecs[0]*vecs[1])/(norm0*norm1), -1, 1));
function vector_axis(v1,v2=undef,v3=undef) =
is_vector(v3)
?   assert(is_consistent([v3,v2,v1]), "Bad arguments.")
vector_axis(v1-v2, v3-v2)
:   assert( is_undef(v3), "Bad arguments.")
is_undef(v2)
?   assert( is_list(v1), "Bad arguments.")
len(v1) == 2
?   vector_axis(v1[0],v1[1])
:   vector_axis(v1[0],v1[1],v1[2])
:   assert( is_vector(v1,zero=false) && is_vector(v2,zero=false) && is_consistent([v1,v2])
, "Bad arguments.")
let(
eps = 1e-6,
w1 = point3d(v1/norm(v1)),
w2 = point3d(v2/norm(v2)),
w3 = (norm(w1-w2) > eps && norm(w1+w2) > eps) ? w2
: (norm(v_abs(w2)-UP) > eps)? UP
: RIGHT
) unit(cross(w1,w3));
function vector_bisect(v1,v2) =
assert(is_vector(v1))
assert(is_vector(v2))
assert(!approx(norm(v1),0), "Zero length vector.")
assert(!approx(norm(v2),0), "Zero length vector.")
assert(len(v1)==len(v2), "Vectors are of different sizes.")
let( v1 = unit(v1), v2 = unit(v2) )
approx(v1,-v2)? undef :
let(
axis = vector_axis(v1,v2),
ang = vector_angle(v1,v2),
v3 = unit(rot(ang/2, v=axis, p=v1))
) v3;
function vector_perp(v,w) =
assert(is_vector(v) && is_vector(w) && len(v)==len(w), "Invalid or mismatched inputs")
w - w*v*v/(v*v);
function pointlist_bounds(pts) =
assert(is_path(pts,dim=undef,fast=true) , "Invalid pointlist." )
let(
select = ident(len(pts[0])),
spread = [
for(i=[0:len(pts[0])-1])
let( spreadi = pts*select[i] )
[ min(spreadi), max(spreadi) ]
]
) transpose(spread);
function closest_point(pt, points) =
assert( is_vector(pt), "Invalid point." )
assert(is_path(points,dim=len(pt)), "Invalid pointlist or incompatible dimensions." )
min_index([for (p=points) norm(p-pt)]);
function furthest_point(pt, points) =
assert( is_vector(pt), "Invalid point." )
assert(is_path(points,dim=len(pt)), "Invalid pointlist or incompatible dimensions." )
max_index([for (p=points) norm(p-pt)]);
function vector_search(query, r, target) =
query==[] ? [] :
is_list(query) && target==[] ? is_vector(query) ? [] : [for(q=query) [] ] :
assert( is_finite(r) && r>=0,
"The query radius should be a positive number." )
let(
tgpts  = is_matrix(target),
tgtree = is_list(target)
&& (len(target)==2)
&& is_matrix(target[0])
&& is_list(target[1])
&& (len(target[1])==4 || (len(target[1])==1 && is_list(target[1][0])) )
)
assert( tgpts || tgtree,
"The target should be a list of points or a search tree compatible with the query." )
let(
dim    = tgpts ? len(target[0]) : len(target[0][0]),
simple = is_vector(query, dim)
)
assert( simple || is_matrix(query,undef,dim),
"The query points should be a list of points compatible with the target point list.")
tgpts
?   len(target)<=400
?   simple ? [for(i=idx(target)) if(norm(target[i]-query)<=r) i ] :
[for(q=query) [for(i=idx(target)) if(norm(target[i]-q)<=r) i ] ]
:   let( tree = _bt_tree(target, count(len(target)), leafsize=25) )
simple ? _bt_search(query, r, target, tree) :
[for(q=query) _bt_search(q, r, target, tree)]
:   simple ?  _bt_search(query, r, target[0], target[1]) :
[for(q=query) _bt_search(q, r, target[0], target[1])];
function _bt_search(query, r, points, tree) =
assert( is_list(tree)
&& (   ( len(tree)==1 && is_list(tree[0]) )
|| ( len(tree)==4 && is_num(tree[0]) && is_num(tree[1]) ) ),
"The tree is invalid.")
len(tree)==1
?   assert( tree[0]==[] || is_vector(tree[0]), "The tree is invalid." )
[for(i=tree[0]) if(norm(points[i]-query)<=r) i ]
:   norm(query-points[tree[0]]) > r+tree[1] ? [] :
concat(
[ if(norm(query-points[tree[0]])<=r) tree[0] ],
_bt_search(query, r, points, tree[2]),
_bt_search(query, r, points, tree[3]) ) ;
function vector_search_tree(points, leafsize=25, treemin=400) =
points==[] ? [] :
assert( is_matrix(points), "The input list entries should be points." )
assert( is_int(leafsize) && leafsize>=1,
"The tree leaf size should be an integer greater than zero.")
len(points)<treemin ? points :
[ points, _bt_tree(points, count(len(points)), leafsize) ];
function _bt_tree(points, ind, leafsize=25) =
len(ind)<=leafsize ? [ind] :
let(
bounds = pointlist_bounds(select(points,ind)),
coord  = max_index(bounds[1]-bounds[0]),
projc  = [for(i=ind) points[i][coord] ],
meanpr = mean(projc),
pivot  = min_index([for(p=projc) abs(p-meanpr)]),
radius = max([for(i=ind) norm(points[ind[pivot]]-points[i]) ]),
Lind   = [for(i=idx(ind)) if(projc[i]<=meanpr && i!=pivot) ind[i] ],
Rind   = [for(i=idx(ind)) if(projc[i] >meanpr && i!=pivot) ind[i] ]
)
[ ind[pivot], radius, _bt_tree(points, Lind, leafsize), _bt_tree(points, Rind, leafsize) ];
function vector_nearest(query, k, target) =
assert(is_int(k) && k>0)
assert(is_vector(query), "Query must be a vector.")
let(
tgpts  = is_matrix(target,undef,len(query)),
tgtree = is_list(target)
&& (len(target)==2)
&& is_matrix(target[0],undef,len(query))
&& (len(target[1])==4 || (len(target[1])==1 && is_list(target[1][0])) )
)
assert( tgpts || tgtree,
"The target should be a list of points or a search tree compatible with the query." )
assert((tgpts && (k<=len(target))) || (tgtree && (k<=len(target[0]))),
"More results are requested than the number of points.")
tgpts
?   let( tree = _bt_tree(target, count(len(target))) )
column(_bt_nearest( query, k, target,  tree),0)
:   column(_bt_nearest( query, k, target[0], target[1]),0);
function _bt_nearest(p, k, points, tree, answers=[]) =
assert( is_list(tree)
&& (   ( len(tree)==1 && is_list(tree[0]) )
|| ( len(tree)==4 && is_num(tree[0]) && is_num(tree[1]) ) ),
"The tree is invalid.")
len(tree)==1
?   _insert_many(answers, k, [for(entry=tree[0]) [entry, norm(points[entry]-p)]])
:   let( d = norm(p-points[tree[0]]) )
len(answers)==k && ( d > last(answers)[1]+tree[1] ) ? answers :
let(
answers1 = _insert_sorted(answers, k, [tree[0],d]),
answers2 = _bt_nearest(p, k, points, tree[2], answers1),
answers3 = _bt_nearest(p, k, points, tree[3], answers2)
)
answers3;
function _insert_sorted(list, k, new) =
(len(list)==k && new[1]>= last(list)[1]) ? list
: [
for(entry=list) if (entry[1]<=new[1]) entry,
new,
for(i=[0:1:min(k-1,len(list))-1]) if (list[i][1]>new[1]) list[i]
];
function _insert_many(list, k, newlist,i=0) =
i==len(newlist)
? list
: assert(is_vector(newlist[i],2), "The tree is invalid.")
_insert_many(_insert_sorted(list,k,newlist[i]),k,newlist,i+1);
