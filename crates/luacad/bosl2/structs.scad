function struct_set(struct, key, value, grow=true) =
is_def(value) ? struct_set(struct,[key,value],grow=grow)
:
assert(is_list(key) && len(key)%2==0, "[key,value] pair list is not a list or has an odd length")
let(
new_entries = [for(i=[0:1:len(key)/2-1]) [key[2*i], key[2*i+1]]],
newkeys = column(new_entries,0),
indlist = search(newkeys, struct,0,0),
badkeys = grow ? (search([undef],new_entries,1,0)[0] != [] ? [undef] : [])
: [for(i=idx(indlist)) if (is_undef(newkeys[i]) || len(indlist[i])==0) newkeys[i]],
ind = flatten(indlist),
dupfind = search(newkeys, new_entries,0,0),
dupkeys = [for(i=idx(dupfind)) if (len(dupfind[i])>1) newkeys[i]]
)
assert(badkeys==[], str("Unknown or bad key ",_format_key(badkeys[0])," in struct_set"))
assert(dupkeys==[], str("Duplicate key ",_format_key(dupkeys[0])," for struct"))
concat(list_remove(struct,ind), new_entries);
function _format_key(key) = is_string(key) ? str("\"",key,"\""): key;
function struct_remove(struct, key) =
!is_list(key) ? struct_remove(struct, [key]) :
let(ind = search(key, struct))
list_remove(struct, [for(i=ind) if (i!=[]) i]);
function struct_val(struct, key, default=undef) =
assert(is_def(key),"key is missing")
let(ind = search([key],struct)[0])
ind == [] ? default : struct[ind][1];
function struct_keys(struct) = column(struct,0);
function echo_struct(struct,name="") =
let( keylist = [for(entry=struct) str("  ",entry[0],": ",entry[1],"\n")])
echo(str("\nStructure ",name,"\n",str_join(keylist)))
undef;
module echo_struct(struct,name="") {
no_children($children);
dummy = echo_struct(struct,name);
}
function is_struct(x) =
is_list(x) && [for (xx=x) if(!(is_list(xx) && len(xx)==2)) 1] == [];
