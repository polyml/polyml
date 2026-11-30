(*
    Copyright (c) 2009-2015, 2025-6 David C.J. Matthews

    This library is free software; you can redistribute it and/or
    modify it under the terms of the GNU Lesser General Public
    License version 2.1 as published by the Free Software Foundation.
    
    This library is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
    Lesser General Public License for more details.
    
    You should have received a copy of the GNU Lesser General Public
    License along with this library; if not, write to the Free Software
    Foundation, Inc., 51 Franklin St, Fifth Floor, Boston, MA  02110-1301  USA
*)

(*
    Derived from the STRUCTURES module:
    Copyright (c) 2000-9
        Cambridge University Technical Services Limited
    Title:      Module Structure and Operations.
    Author:     Dave Matthews, Cambridge University Computer Laboratory
    Copyright   Cambridge University 1985

*)

functor COPIER(
    structure STRUCTVALS : STRUCTVALSIG;
    structure TYPETREE : TYPETREESIG

    structure UNIVERSALTABLE:
    sig
        type universal = Universal.universal
        type univTable
        type 'a tag = 'a Universal.tag

        val univEnter:  univTable * 'a tag * string * 'a -> unit;
        val univLookup: univTable * 'a tag * string -> 'a option;
        val univFold:   univTable * (string * universal * 'a -> 'a) * 'a -> 'a;
    end;

sharing STRUCTVALS.Sharing = TYPETREE.Sharing

sharing type
    UNIVERSALTABLE.univTable
=   STRUCTVALS.univTable
)
:COPIERSIG =
struct
    open STRUCTVALS TYPETREE UNIVERSALTABLE
    open Universal; (* for tag record selectors *)

    type tsvEnv = { enterType:   string * typeConstrSet -> unit,
                  enterStruct: string * structVals  -> unit,
                  enterVal   : string * values      -> unit };

    (* Helper function from STRUCT_VALS.  Should be replaced by patterns. *)
    fun tcName       (TypeConstrs {name,...})       = name
    fun tcIdentifier (TypeConstrs {identifier,...}) = identifier
    fun tcLocations  (TypeConstrs {locations, ...}) = locations

    fun tsConstr(TypeConstrSet(ts, _)) = ts
    and tsConstructors(TypeConstrSet(_, tvs)) = tvs

    (* Type constructor cache.  This maps typeIDs in the copied signature to
       type constructors.  More importantly, it identifies a type constructor
       that carries that type ID so that when we copy the values the string
       name is appropriate. *)
    fun makeTypeCache(sourceTab, strName, mapTypeId, cacheTail) =
    let
        fun buildTypeCache(sourceTab, strName, mapTypeId, buildDatatypes, initialCache, cacheTail) =
        let
            (* Process sub-directories first.  That way they will be further down the list. *)
            fun foldSubStructs(dName, dVal, rest) =
            if tagIs structVar dVal
            then
            let
                val Struct { signat = Signatures { tab, typeIdMap, ...}, ...} = tagProject structVar dVal
            in
                buildTypeCache(tab, strName ^ dName ^ "." (* Add structure names. *),
                    composeMaps(typeIdMap, mapTypeId), buildDatatypes, initialCache, rest)
            end
            else rest

            (* Then the types within this structure. *)
            fun foldTypes(_, dVal, rest) =
            if tagIs typeConstrVar dVal
            then
            let
                val TypeConstrSet(tcon, _) = tagProject typeConstrVar dVal
                fun makeName s = strName ^ s
                fun copyId(TypeId{idKind=Bound{ offset, ...}, ...}) = SOME(mapTypeId offset)
                |   copyId _ = NONE
                fun makeTypeConstructor (name, uid, locations) =
                    TypeConstrs
                    {
                        name       = name,
                        identifier = uid,
                        locations = locations
                    }
            in
                (* On the first pass we build datatypes, on the second type abbreviations
                   using the copied datatypes. *)
                case tcIdentifier tcon of
                    TypeId{idKind=TypeFn{arity, resType=equiv, ...}, access, description, ...} =>
                    if buildDatatypes then rest (* Not on this pass. *)
                    else (* Build a new entry whether the typeID has changed or not. *)
                    let
                        val (copiedEquiv, _) =
                            copyType(equiv,
                                fn tcon =>
                                    copyTypeConstrWithCache(tcon, copyId, makeName, fn () => initialCache))
                        val copiedId =
                            makeGeneralTypeFunction(arity, copiedEquiv, description, access)
                    in
                        makeTypeConstructor(makeName(tcName tcon), copiedId, tcLocations tcon) :: rest
                    end

                |   id =>
                    if not buildDatatypes then rest (* Not on this pass. *)
                    else
                    (
                        case copyId id of
                            NONE => rest (* Skip (or add to cache?) *)
                        |   SOME newId => makeTypeConstructor (makeName(tcName tcon), newId, tcLocations tcon) :: rest
                    )
            end
            else rest
        in
             univFold(sourceTab, foldTypes,
                univFold(sourceTab, foldSubStructs, cacheTail))
        end

        (* The cache is only built when it is first used. *)
        val cache = ref NONE
    in
        fn () =>
            case !cache of
                SOME typeCache => typeCache
            |   NONE =>
                let
                    (* Process datatypes.  While processing these we make new entries for every
                       datatype even if they are already in the cache.  That way we end up with
                       the last entry in the list being the most local and that's the one we want
                       to use for type abbreviations and values. *)
                    val datatypeCache =
                        buildTypeCache(sourceTab, strName, mapTypeId, true, (* Datatypes *) [], cacheTail ())
                    (* Now add any type abbreviations.  These can refer to datatypes we added in the
                       previous pass but don't reuse type abbreviations we add elsewhere. *)
                    val typeCache =
                        buildTypeCache(sourceTab, strName, mapTypeId, false, (* Type abbreviations. *)datatypeCache, datatypeCache)
                in
                    cache := SOME typeCache;
                    typeCache
                end
    end

    fun copyTypeCons(mapTypeId, strName, typeCache) tcon =
    let
        fun copyId(TypeId{idKind=Bound{ offset, ...}, ...}) = SOME(mapTypeId offset)
        |   copyId _ = NONE
    in
        copyTypeConstrWithCache (tcon, copyId, fn s => strName ^ s, typeCache)
    end

    fun copyValue(Value{name, typeOf=ValueType(typeOf, templates), class, access, locations, references, ...},
                  mapTypeId, strName, typeCache) =
        Value{name=name, typeOf=ValueType(#1(copyType(typeOf, copyTypeCons(mapTypeId, strName, typeCache))), templates),
              class=class, access=access, locations = locations, references = references }

    fun copyTypeConstrSet(TypeConstrSet(oldConstr, tcConstructors), mapTypeId, strName, typeCache) =
    let
        val (newConstr, _) = copyTypeCons(mapTypeId, strName, typeCache) oldConstr
        (* Copy the value constructors for a datatype. *)
        val copiedConstrs = map (fn v => copyValue(v, mapTypeId, strName, typeCache)) tcConstructors
    in
        TypeConstrSet(newConstr, copiedConstrs)
    end

    fun copyStruct(Struct { signat, name=structName, access, locations=structLocs, ...}, mapTypeId) =
    let
        val Signatures { name=sigName, tab, typeIdMap, firstBoundIndex, locations=sigLocs, ...} = signat
        (* Just compose the maps. *)
        val newSig = makeSignature(sigName, tab, firstBoundIndex, sigLocs, composeMaps(typeIdMap, mapTypeId), [])
    in
        Struct { name = structName, signat = newSig, access = access, locations = structLocs}
    end

    (* Copy the entries of a signature into resEnv.  Sub-structures are not copied:
       their maps are composed. *)
    fun localCopySig(sourceTab, resEnv, mapTypeId, strName): unit =
    let
        val typeCache = makeTypeCache(sourceTab, strName, mapTypeId, fn () => [])
    in
        univFold
            (sourceTab,
            fn (dName: string, dVal: universal, _) =>
            if tagIs structVar dVal
            then
                #enterStruct resEnv (dName, copyStruct(tagProject structVar dVal, mapTypeId))
                 
            else if tagIs typeConstrVar dVal
            then
                #enterType resEnv (dName, copyTypeConstrSet(tagProject typeConstrVar dVal, mapTypeId, strName, typeCache))

            (* Finally the values and exceptions. *)
            else if tagIs valueVar dVal
            then
            let
                val res as Value {name, ...} = copyValue(tagProject valueVar dVal, mapTypeId, strName, typeCache)
            in
                #enterVal resEnv (name, res)
            end 
            else (),
            ()
            )
    end (* localCopySig *)

    (* Exported versions of these. *)

    (* Open a structure or include a signature. *)
    fun openSignature(Signatures{ tab, typeIdMap, ...}, resEnv, strName) =
        localCopySig(tab, resEnv, typeIdMap, strName)

    and fullCopyDatatype(oldConstr:typeConstrSet, mapTypeId, strName) =
    let
        val sigSpace = makeSignatureTable()
        val Env { enterType, ...} = makeEnv sigSpace
        val () = enterType(tcName(tsConstr oldConstr), oldConstr)
        val resType = ref NONE
        val resEnv =
            {
                enterType = fn (_, tc) => resType := SOME tc,
                enterStruct = fn (s, _) => raise Misc.InternalError ("enterStruct "^s),
                enterVal = fn (s, _) => raise Misc.InternalError ("enterVal "^s)
            }
        val () = localCopySig(sigSpace, resEnv, mapTypeId, strName)
    in
        valOf(! resType)
    end

    (* Find the maximum run-time offset used for a value or structure in a signature.
       This excludes type IDs. *)
    fun getNextRuntimeOffset(Signatures{tab, ...}): int =
    let
        fun getOffset(_, dVal, m) =
        if tagIs valueVar dVal
        then case tagProject valueVar dVal of
            Value { access = Formal addr, ...} => Int.max(addr+1, m)
        |   _ => m
        else if tagIs structVar dVal
        then case tagProject structVar dVal of
            Struct{access=Formal addr, ...} => Int.max(addr+1, m)
        |   _ => m
        else if tagIs typeConstrVar dVal
        then
        let
            fun getConstrOffset(Value { access = Formal addr, ...}, m) = Int.max(addr+1, m)
            |   getConstrOffset(_, m) = m
        in
            List.foldl getConstrOffset m (tsConstructors (tagProject typeConstrVar dVal))
        end
        else m
    in
        univFold(tab, getOffset, 0)
    end

    structure Sharing =
    struct
        type signatures     = signatures
        type typeConstrSet  = typeConstrSet
        type typeConstrs    = typeConstrs
        type structVals     = structVals
        type values         = values
        type typeId         = typeId
        type valAccess      = valAccess
        type types          = types
        type univTable      = univTable
    end

end;
