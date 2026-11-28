(* PolyML.exportSmallToFD writes the same image as PolyML.exportSmall,
   also beyond its 64 KiB buffer and with references back round cycles. *)
case #lookupStruct (PolyML.globalNameSpace) "Posix" of
    SOME _ => ()
|   NONE => raise NotApplicable;

datatype node = Nil | Node of int * node ref;
local
    fun pair i = let val a = ref Nil val b = ref (Node (i, a)) in a := Node (~i, b); a end
    fun ring n =
        let val first = ref Nil
            fun go 0 = first | go k = ref (Node (k, go (k - 1)))
        in first := Node (0, go n); first end
in
    val value = (Vector.tabulate (20000, pair), ring 20000)
end;

val file = OS.FileSys.tmpName ();
val fd = Posix.FileSys.createf (file, Posix.FileSys.O_WRONLY, Posix.FileSys.O.trunc, Posix.FileSys.S.irwxu);
val () = PolyML.exportSmallToFD (fd, value);
val () = Posix.IO.close fd;
val stream = BinIO.openIn file;
val image = BinIO.inputAll stream;
val () = BinIO.closeIn stream;
val () = OS.FileSys.remove file;

val () = if Word8Vector.length image > 65536 andalso image = PolyML.exportSmall value then () else raise Fail "wrong";
