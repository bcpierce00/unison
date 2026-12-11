(* Unison file synchronizer: src/test.ml *)
(* Copyright 1999-2020, Benjamin C. Pierce

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <http://www.gnu.org/licenses/>.
*)


let (>>=) = Lwt.(>>=)

(* ---------------------------------------------------------------------- *)
(* Utility functions *)

let debug = Trace.debug "test"
let verbose = Trace.debug "test"

let rec remove_file_or_dir d =
  match try Some(Fs.lstat d) with Unix.Unix_error((Unix.ENOENT | Unix.ENOTDIR),_,_) -> None with
  | Some(s) ->
    if s.Unix.LargeFile.st_kind = Unix.S_DIR then begin
      let handle = Fs.opendir d in
      let rec loop () =
        let r = try Some(handle.Fs.readdir ()) with End_of_file -> None in
        match r with
        | Some f ->
            if f="." || f=".." then loop ()
            else begin
              remove_file_or_dir (Fspath.concat d (Path.fromString f));
              loop ()
            end
        | None ->
            handle.Fs.closedir ();
            Fs.rmdir d
      in loop ()
    end else
      Fs.unlink d
  | None -> ()

let read_chan chan =
  let nbytes = in_channel_length chan in
  let string = Bytes.create nbytes in
  really_input chan string 0 nbytes;
  string

let read file =
(*
  if file = "-" then
    read_chan stdin
  else
*)
    let chan = Fs.open_in_bin file in
    try
      let r = read_chan chan in
      close_in chan;
      r
    with exn ->
      close_in chan;
      raise exn

let write file s =
(*
  if file = "-" then
    output_string stdout s
  else
*)
    let chan =
      Fs.open_out_gen
        [Open_wronly; Open_creat; Open_trunc; Open_binary] 0o600 file in
    try
      output_string chan s;
      close_out chan
    with exn ->
      close_out chan;
      raise exn

let read_dir d =
  let ignored = ["."; ".."] in
  let d = Fs.opendir d in
  let rec do_read acc =
    try
      (match (d.Fs.readdir ()) with
       | s when Safelist.mem s ignored -> do_read acc
       | f -> do_read (f :: acc))
    with End_of_file -> acc
  in
  let files = do_read [] in
  d.Fs.closedir ();
  files

let extend p file = Fspath.concat p (Path.fromString file)

type fs =
  | File of string
  | Link of string
  | Dir of (string * fs) list

let mfs_rec fs = Umarshal.(sum3 string string (list (prod2 string fs id id))
                             (function
                              | File a -> I31 a
                              | Link a -> I32 a
                              | Dir a -> I33 a)
                             (function
                              | I31 a -> File a
                              | I32 a -> Link a
                              | I33 a -> Dir a))

let mfs = Umarshal.rec1 mfs_rec

let rec equal fs1 fs2 =
  match fs1,fs2 with
    | File s1, File s2 -> s1=s2
    | Link s1, Link s2 -> s1=s2
    | Dir d1, Dir d2 ->
        let dom d = Safelist.sort String.compare (Safelist.map fst d) in
           (dom d1 = dom d2)
        && (Safelist.for_all
              (fun x ->
                equal (Safelist.assoc x d1) (Safelist.assoc x d2)))
             (dom d1)
    | _,_ -> false

let rec fs2string = function
  | File s -> "File \"" ^ s ^ "\""
  | Link s -> "Link \"" ^ s ^ "\""
  | Dir s -> "Dir [" ^ (String.concat "; "
                          (Safelist.map (fun (n,fs') -> "(\""^n^"\", "^(fs2string fs')^")") s)) ^ "]"

let fsopt2string = function
    None -> "MISSING"
  | Some(f) -> fs2string f

let readfs p =
  let rec loop p =
    let s = Fs.lstat p in
    match s.Unix.LargeFile.st_kind with
      | Unix.S_REG -> File (Bytes.to_string (read p))
      | Unix.S_LNK -> Link (Fs.readlink p)
      | Unix.S_DIR -> Dir (Safelist.map (fun x -> (x, loop (extend p x))) (read_dir p))
      | _ -> assert false
  in try Some(loop p) with
    Unix.Unix_error (Unix.ENOENT,_,_) -> None

let default_perm = 0o755

let writefs p fs =
  verbose (fun() -> Util.msg "Writing new test filesystem\n");
  let rec loop p = function
    | File s ->
        verbose (fun() -> Util.msg "Writing %s with contents %s\n"
                   (Fspath.toDebugString p) s);
        write p s
    | Link s -> Fs.symlink s p
    | Dir files ->
        Fs.mkdir p default_perm;
        Safelist.iter (fun (x,cont) -> loop (extend p x) cont) files
  in
  remove_file_or_dir p;
  loop p fs

let checkRootEmpty : Common.root -> unit -> unit Lwt.t =
  Remote.registerRootCmd
    "checkRootEmpty" Umarshal.unit Umarshal.unit
    (fun (fspath, ()) ->
       if Os.exists fspath Path.empty then
         raise (Util.Fatal (Printf.sprintf
           "Path %s is not empty at start of tests!"
             (Fspath.toPrintString fspath)));
       Lwt.return ())

let makeRootEmpty : Common.root -> unit -> unit Lwt.t =
  Remote.registerRootCmd
    "makeRootEmpty" Umarshal.unit Umarshal.unit
    (fun (fspath, ()) ->
       remove_file_or_dir fspath;
       Lwt.return ())

let getfs : Common.root -> unit -> (fs option) Lwt.t =
  Remote.registerRootCmd
    "getfs" Umarshal.unit Umarshal.(option mfs)
    (fun (fspath, ()) ->
       Lwt.return (readfs fspath))

let getbackup : Common.root -> unit -> (fs option) Lwt.t =
  Remote.registerRootCmd
    "getbackup" Umarshal.unit Umarshal.(option mfs)
    (fun (fspath, ()) ->
       Lwt.return (readfs (Stasher.backupDirectory ())))

let makeBackupEmpty : Common.root -> unit -> unit Lwt.t =
  Remote.registerRootCmd
    "makeBackupEmpty" Umarshal.unit Umarshal.unit
    (fun (fspath, ()) ->
       let b = Stasher.backupDirectory () in
       debug (fun () -> Util.msg "Removing %s\n" (Fspath.toDebugString b));
       Lwt.return (remove_file_or_dir b))

let putfs : Common.root -> fs -> unit Lwt.t =
  Remote.registerRootCmd
    "putfs" mfs Umarshal.unit
    (fun (fspath, fs) ->
       writefs fspath fs;
       Lwt.return ())

let loadPrefs l =
  Prefs.loadStrings l;
  Lwt_unix.run (Globals.propagatePrefs ());
  Stasher.initBackups()

(* ---------------------------------------------------------------------------- *)

let displayRis ris =
  Safelist.iter
    (fun ri ->
      Util.msg "%s\n" (Uicommon.reconItem2string Path.empty ri ""))
    ris

let minisleep (sec: float) =
  ignore (Unix.select [] [] [] sec)

let sync ?(verbose=false) () =
  let (reconItemList, _, _) =
    Recon.reconcileAll (Update.findUpdates None) in
  if verbose then begin
    Util.msg "Sync result:\n";
    displayRis reconItemList
  end;
  minisleep 0.1;
  Uicommon.transportItems (Array.of_list reconItemList) (fun _ -> true)
    (fun _ ri ->
      Transport.transportItem ri (Uutil.File.ofLine 0) (fun _ _ -> true));
  Update.commitUpdates()

let currentTest = ref ""

type checkable = R1 | R2 | BACKUP1 | BACKUP2

let checkable2string = function
  R1 -> "R1" | R2 -> "R2" | BACKUP1 -> "BACKUP1" | BACKUP2 -> "BACKUP2"

let test() =
  Util.warnPrinter := None;
  Prefs.set Trace.logging false;
  Prefs.set Trace.terse true;
  Trace.sendLogMsgsToStderr := false;

  let origPrefs = Prefs.dump 1 in

  let runtest name prefs f =
    Util.msg "%s...\n" name;
    Util.convertUnixErrorsToFatal "Test.test" (fun() ->
      currentTest := name;
      Prefs.load origPrefs 1;
      loadPrefs prefs;
      debug (fun() -> Util.msg "Emptying backup directory\n");
      Lwt_unix.run (Globals.allRootsIter (fun r -> makeBackupEmpty r ()));
      debug (fun() -> Util.msg "Running test\n");
      f();
    ) in

  Util.msg "Running internal tests...\n";

  (* Paranoid checks, to make sure we do not delete anybody's filesystem! *)
  if not (Safelist.for_all
            (fun r -> Util.findsubstring "test" r <> None)
            (Globals.rawRoots())) then
    raise (Util.Fatal
      "Self-tests can only be run if both roots include the string 'test'");
  if Util.findsubstring "test" (Fspath.toPrintString (Stasher.backupDirectory())) = None then
    raise (Util.Fatal
        ("Self-tests can only be run if the 'backupdir' preference (or wherever the backup "
       ^ "directory name is coming from, e.g. the UNISONBACKUPDIR environment variable) "
       ^ "includes the string 'test'"));

  Lwt_unix.run (Globals.allRootsIter (fun r -> makeRootEmpty r ()));

  let (r2,r1) = Globals.roots () in
  let (rr2, rr1) = Globals.rawRootPair () in
  (* Util.msg "r1 = %s  r2 = %s...\n" (Common.root2string r1) (Common.root2string r2); *)
  let bothRootsLocal =
    match (r1,r2) with
      (Common.Local,_),(Common.Local,_) -> true
    | _ -> false in

  let put c fs =
    Lwt_unix.run
      (match c with
        R1 -> putfs r1 fs | R2 -> putfs r2 fs | BACKUP1 | BACKUP2 -> assert false) in

  let failures = ref 0 in

  let check name c fs =
    debug (fun() -> Util.msg "Checking %s / %s\n" (!currentTest) name);
    let actual =
        Lwt_unix.run
          ((match c with
            R1 -> getfs r1 | R2 -> getfs r2 | BACKUP1 -> getbackup r1 | BACKUP2 -> getbackup r2) ())  in
    let fail () =
      Util.msg
        "Test %s / %s: \nExpected %s = \n  %s\nbut found\n  %s\n"
        (!currentTest) name (checkable2string c) (fs2string fs) (fsopt2string actual);
      failures := !failures+1;
      raise (Util.Fatal (Printf.sprintf "Self-test %s / %s failed!" (!currentTest) name)) in
    match actual with
        Some(a) -> if not (equal a fs) then fail()
      | None -> fail() in

  let checkmissing name c =
    debug (fun() -> Util.msg "Checking nonexistence %s / %s\n" (!currentTest) name);
    let actual =
      Lwt_unix.run
        ((match c with
          R1 -> getfs r1 | R2 -> getfs r2 | BACKUP1 -> getbackup r1 | BACKUP2 -> getbackup r2) ()) in
    if  actual <> None then begin
      Util.msg
        "Test %s / %s: \nExpected %s MISSING\nbut found\n  %s\n"
        (!currentTest) name (checkable2string c) (fsopt2string actual);
      failures := !failures+1;
      raise (Util.Fatal (Printf.sprintf "Self-test %s / %s failed!" (!currentTest) name))
    end in

  let check_assert name thunk =
    debug (fun () -> Util.msg "Checking %s / %s\n" (!currentTest) name);
    let fail s =
      Util.msg "Test %s / %s: \n%s\n" (!currentTest) name s;
      incr failures;
      raise (Util.Fatal (Printf.sprintf "Self-test %s / %s failed!" (!currentTest) name)) in
    match thunk () with
    | None -> ()
    | Some err -> fail err in

  let assert_n_ris n err () =
    match Recon.reconcileAll (Update.findUpdates None) with
    | (ris, _, _) when List.compare_length_with ris n = 0 -> None
    | (ris, _, _) -> debug (fun () -> displayRis ris); Some err
  in

  let assert_eq a b err () = if a = b then None else Some err in

  (* N.b.: When making up tests, it's important to choose file contents of different
     lengths.  The reason for this is that, on some Unix systems, it is possible for
     the inode number of a just-deleted file to be reassigned to the very next file
     created -- i.e., to the updated version of the file that the test script has
     just written.  If the length of the contents is also the same and the test is
     running fast enough that the whole thing happens within a second, then the
     update will be missed! *)

  (* Test that update propagation transport works *)
  let maxth = [| "0"; "1"; "5"; "6"; "7" |] in
    (* Number of threads: default (0); 1 (corner case);
       one less, equal to, and one more than number of updates *)
  for i = 1 to Array.length maxth do
    runtest ("propagation 1." ^ string_of_int i) ["maxthreads = " ^ maxth.(i - 1)] (fun () ->
      put R1 (Dir []); put R2 (Dir []); sync ();
      let r1 = ["a", File "a"; "b", File "b"; "d1", Dir ["a", File "a1"; "b", File "b1"]]
      and r2 = ["x", File "x"; "y", File "y"; "d2", Dir ["x", File "x2"; "y", File "y2"]] in
      let expect = Dir (r1 @ r2) in
      put R1 (Dir r1); put R2 (Dir r2); sync ();
      check "1" R1 expect;
      check "2" R2 expect;
      (* File->file update, file->dir update, subdir update, dir->file update, delete *)
      let r1 = ["a", File "au"; "b", Dir []; "d1", Dir ["a", File "a1u"; "b", File "b1"]; "d2", File "du"] in
      let expect = Dir r1 in
      put R1 (Dir r1); sync ();
      check "3" R1 expect;
      check "4" R2 expect;
      let r2 = ["a", File "au2"; "b", File "bu2"; "d1", Dir ["a", File "a1u2"]; "d2", Dir ["z", File "z"]] in
      let expect = Dir r2 in
      put R2 (Dir r2); sync ();
      check "5" R1 expect;
      check "6" R2 expect
    )
  done;

  (* Test that .git is treated atomically. *)
  runtest "Atomicity of certain directories 1" ["atomic = Name .git";
                                                "force = newer"] (fun() ->
      let orig = (Dir ["foo", Dir [".git", Dir ["a", File "foo";
                                                "b", File "bar";
                                                "c", File "baz"]]]) in
      put R1 orig;
      Unix.sleep 2; (* in case time granularity is coarse on this FS *)
      put R2 orig; sync();
      let expected = (Dir ["foo", Dir [".git", Dir ["a", File "modified on R1";
                                                    "b", File "bar";
                                                    "c", File "modified on R1"]]]) in
      put R2 (Dir ["foo", Dir [".git",
                               Dir ["a", File "foo";
                                    "b", File "modified on R2";
                                    "c", File "modified on R2"]]]);
      Unix.sleep 2; 
      put R1 expected;
      sync ();
      check "1" R2 expected;
      check "2" R1 expected
    );

  runtest "Atomicity of certain directories 2" ["atomic = Name .git"] (fun() ->
      let a = (Dir ["foo", Dir [".git", Dir ["a", File "foo";
                                             "b", File "bar";
                                             "c", File "baz";
                                             "d", File "quux"]]]) in
      let b = (Dir ["foo", Dir [".git", Dir ["a", File "foo";
                                             "b", File "bar";
                                             "c", File "baz";
                                             "e", File "quux"]]]) in
      put R1 a; put R2 b; sync();
      check "1" R1 a;
      check "2" R2 b
    );

  (* Check for the bug reported by Ralf Lehmann *)
  if not bothRootsLocal then
    runtest "backups 1 (remote)" ["backup = Name *"] (fun() ->
      put R1 (Dir []); put R2 (Dir []); sync();
      debug (fun () -> Util.msg "First check\n");
      checkmissing "1" BACKUP1;
      checkmissing "2" BACKUP2;
      (* Create a file *)
      put R1 (Dir ["test.txt", File "1"]); sync();
      checkmissing "3" BACKUP1;
      checkmissing "4" BACKUP2;
      (* Change it and check that the old version got backed up on the target host *)
      put R1 (Dir ["test.txt", File "2"]); sync();
      checkmissing "5" BACKUP1;
      check "6" BACKUP2 (Dir [("test.txt", File "1")]);
    );

  if bothRootsLocal then
    runtest "fastercheckUNSAFE 1" ["fastercheckUNSAFE = true"] (fun() ->
      put R1 (Dir []); put R2 (Dir []); sync();
      (* Create a file on both sides with different contents *)
      put R1 (Dir ["x", File "foo"]);
      put R2 (Dir ["x", File "bar"]); sync();
      check "1a" R1 (Dir ["x", File "foo"]);
      check "1b" R2 (Dir ["x", File "bar"]);
      (* Change contents on one side and see that we do NOT get a conflict (!) *)
      put R1 (Dir ["x", File "newcontents"]); sync();
      check "2a" R1 (Dir ["x", File "newcontents"]);
      check "2b" R2 (Dir ["x", File "newcontents"]);

      (* Start again *)
      put R1 (Dir []); put R2 (Dir []); sync();
      (* Create a file on both sides with different contents *)
      put R1 (Dir ["x", File "foo"]);
      put R2 (Dir ["x", File "bar"]); sync();
      (* Change contents without changing size and check that change is propagated *)
      put R1 (Dir ["x", File "f00"]); sync();

      check "3a" R1 (Dir ["x", File "f00"]);
      check "3b" R2 (Dir ["x", File "f00"]);

      (* Start again *)
      put R1 (Dir []); put R2 (Dir []); sync();
      (* Create a new file on one side only *)
      put R1 (Dir ["x", File "foo"]); sync();
      (* Check that change is propagated *)
      check "4" R2 (Dir ["x", File "foo"]);
    );

  if bothRootsLocal then
    runtest "backups 1 (local)" ["backup = Name *"] (fun() ->
      put R1 (Dir []); put R2 (Dir []); sync();
      (* Create a file and a directory *)
      put R1 (Dir ["x", File "foo"; "d", Dir ["a", File "barr"]]); sync();
      (* Delete them *)
      put R1 (Dir []); sync();
      check "1" BACKUP1 (Dir ["x", File "foo"; "d", Dir ["a", File "barr"]]);
      (* Put them back and delete them once more *)
      put R1 (Dir ["x", File "FOO"; "d", Dir ["a", File "BARR"]]); sync();
      put R1 (Dir []); sync();
      check "2" BACKUP1 (Dir [("x", File "FOO"); ("d", Dir [("a", File "BARR")]);
                              (".bak.1.x", File "foo"); (".bak.1.d", Dir [("a", File "barr")])])
    );

  runtest "backups 2" ["backup = Name *"; "backuplocation = local"] (fun() ->
    put R1 (Dir []); put R2 (Dir []); sync();
    (* Create a file and a directory *)
    put R1 (Dir ["x", File "foo"; "d", Dir ["a", File "barr"]]); sync();
    (* Delete them *)
    put R1 (Dir []); sync();
    (* Check that they have been backed up correctly on the other side *)
    check "1" R2 (Dir [(".bak.0.x", File "foo"); (".bak.0.d", Dir [("a", File "barr")])]);
  );

  runtest "backups 2a" ["backup = Name *"; "backuplocation = local"] (fun() ->
    put R1 (Dir []); put R2 (Dir []); sync();
    (* Create a file and a directory *)
    put R1 (Dir ["foo", File "1"]); sync();
    check "1" R1 (Dir [("foo", File "1")]);
    check "2" R2 (Dir [("foo", File "1")]);
    put R1 (Dir ["foo", File "2"]); sync();
    check "3" R1 (Dir [("foo", File "2")]);
    check "4" R2 (Dir [("foo", File "2"); (".bak.0.foo", File "1")]);
  );

  runtest "backups 3" ["backup = Name *"; "backuplocation = local"; "backupcurrent = Name *"] (fun() ->
    put R1 (Dir []); put R2 (Dir []); sync();
    put R1 (Dir ["x", File "foo"]); sync ();
    check "1a" R1 (Dir [("x", File "foo"); (".bak.0.x", File "foo")]);
    check "1b" R2 (Dir [("x", File "foo"); (".bak.0.x", File "foo")]);
    put R2 (Dir ["x", File "barr"; (".bak.0.x", File "foo")]); sync ();
    check "2a" R1 (Dir [("x", File "barr"); (".bak.1.x", File "foo"); (".bak.0.x", File "barr")]);
    check "2b" R2 (Dir [("x", File "barr"); (".bak.1.x", File "foo"); (".bak.0.x", File "barr")]);
  );

  runtest "backups 4" ["backup = Name *"; "backupcurrent = Name *"; "maxbackups = 7"] (fun() ->
    put R1 (Dir []); put R2 (Dir []); sync();
    put R1 (Dir ["x", File "foo"]); sync();
    check "1a" BACKUP1 (Dir [("x", File "foo")]);
    put R1 (Dir ["x", File "barr"]); sync();
    check "1b" BACKUP1 (Dir [("x", File "barr"); (".bak.1.x", File "foo")]);
    put R2 (Dir ["x", File "bazzz"]); sync();
    check "1c" BACKUP1 (Dir [("x", File "bazzz"); (".bak.2.x", File "foo"); (".bak.1.x", File "barr")]);
  );

  runtest "backups 5 (directories)" ["backup = Name *"; "backupcurrent = Name *"; "maxbackups = 7"] (fun() ->
    put R1 (Dir []); put R2 (Dir []); sync();
    (* Create a directory x containing files a and l; check that the current version gets backed up *)
    put R1 (Dir ["x", Dir ["a", File "foo"; "l", File "./foo"]]); sync();
    check "1" BACKUP1 (Dir [("x", Dir [("l", File "./foo"); ("a", File "foo")])]);
    (* On replica 2, delete file a, create file b, and edit file l *)
    put R2 (Dir ["x", Dir ["b", File "barr"; "l", File "./barr"]]); sync();
    check "2" BACKUP1 (Dir [("x", Dir [("l", File "./barr"); ("b", File "barr"); ("a", File "foo"); (".bak.1.l", File "./foo")])]);
    (* On replica 1, replace the whole directory by a file; when we check the result, we need to know
       whether we're running the test locally or remotely; in the former case, we should see *both* the
       old and the new version as backups *)
    put R1 (Dir ["x", File "bazzz"]); sync();
    if bothRootsLocal then
      check "3" BACKUP1 (Dir [("x", File "bazzz"); (".bak.2.x", Dir [("l", File "./barr"); ("b", File "barr"); ("a", File "foo"); (".bak.1.l", File "./foo")]); (".bak.1.x", Dir [("l", File "./barr"); ("b", File "barr")])])
    else
      check "3" BACKUP1 (Dir [("x", File "bazzz"); (".bak.1.x", Dir [("l", File "./barr"); ("b", File "barr"); ("a", File "foo"); (".bak.1.l", File "./foo")])]);
  );

  runtest "backups 6 (backup prefix/suffix)" ["backup = Name *";
               "backuplocation = local";
               "backupprefix = back/$VERSION-";
               "backupsuffix = .backup";
               "backupcurrent = Name *"] (fun() ->
    put R1 (Dir []); put R2 (Dir []); sync();
    put R1 (Dir ["x", File "foo"]); sync();
    check "1" R1 (Dir [("x", File "foo"); ("back", Dir [("0-x.backup", File "foo")])]);
  );

  if not (Prefs.read Globals.someHostIsRunningWindows) then begin
    runtest "links 1 (directories and links)" ["backup = Name *"; "backupcurrent = Name *"; "maxbackups = 7"] (fun() ->
      put R1 (Dir []); put R2 (Dir []); sync();
      put R1 (Dir ["x", Dir ["a", File "foo"; "l", Link "./foo"]]); sync();
      check "1" BACKUP1 (Dir [("x", Dir [("l", Link "./foo"); ("a", File "foo")])]);
      put R2 (Dir ["x", Dir ["b", File "barr"; "l", Link "./barr"]]); sync();
      check "2" BACKUP1 (Dir [("x", Dir [("l", Link "./barr"); ("b", File "barr"); ("a", File "foo"); (".bak.1.l", Link "./foo")])]);
      put R1 (Dir ["x", File "bazzz"]); sync();
      if bothRootsLocal then
        check "3" BACKUP1
          (Dir [("x", File "bazzz");
                (".bak.2.x", Dir [("l", Link "./barr"); ("b", File "barr"); ("a", File "foo");
                                  (".bak.1.l", Link "./foo")]);
                (".bak.1.x", Dir [("l", Link "./barr"); ("b", File "barr")])])
      else
        check "3" BACKUP1
          (Dir [("x", File "bazzz");
                (".bak.1.x", Dir [("l", Link "./barr"); ("b", File "barr");
                                  ("a", File "foo"); (".bak.1.l", Link "./foo")])]);
    );

    (* Test that we correctly fail when we try to 'follow' a symlink that does not
       point to anything *)
    runtest "links 2 (symlink to nowhere)" ["follow = Name y"] (fun() ->
      let orig = (Dir []) in
      put R1 orig; put R2 orig; sync();
      put R1 (Dir ["y", Link "x"]); sync();
      check "1" R2 orig;
    );

    (* Check for the bug reported by Sebastian Elsner (Jan 2018) *)
    (* NOT POSSIBLE because the test API does not enable one to play with file
       owners, but I put the test here anyway. *)
    (*
    runtest "owner of path directories" ["owner"; "path = a/b"] (fun() ->
      put R1 (Dir ["a", Dir ["b", Dir["foo", File "Foo";
                                      "bar", File "Bar";
                                      "baz", File "Baz";]]]]);
      setOwner R1 "a/b" "testuser";  (* does not exist *)
      put R2 (Dir []);
      sync();
      checkOwner "1" R2 "a/b" "testuser";  (* does not exist *)
    );
    *)
  end;

  if Moves.enabled () then begin
    let sync_count_moves () =
      let moved = ref 0 in
      let count_moves _ _ dbg =
        (* A very crude way of counting propagated moves *)
        if dbg = "mov" then incr moved
      in
      Uutil.setProgressPrinter count_moves;
      sync ~verbose:false ();
      Uutil.setProgressPrinter (fun _ _ _ -> ());
      !moved
    in

    let assert_n_mov n err () = assert_eq (sync_count_moves ()) n err () in

    let testmoves n name (expect_move : [`NoMove | `Move | `RevertMove | `RevertNoMove]) ?total expect_n_mov =
      let expect_n_ris = match total with Some x -> x | None -> expect_n_mov in
      let err = name ^ " was not detected" in
      check_assert (n ^ "a") (assert_n_ris expect_n_ris err);
      let expect_n_moved = match expect_move with
        | `NoMove | `RevertNoMove -> 0
        | `Move | `RevertMove -> expect_n_mov
      in
      let err = name ^ match expect_move with
        | `NoMove -> " was propagated as a move"
        | `Move -> " was not propagated as a move"
        | `RevertMove -> " was not reverted as a move"
        | `RevertNoMove -> " was reverted as a move"
      in
      check_assert (n ^ "b") (assert_n_mov expect_n_moved err)
    in

    runtest "moves/renames 1 (plain)" ["moves-experimental = true"] (fun () ->
      put R1 (Dir []); put R2 (Dir []); sync ();
      (* Create a file and a directory *)
      put R1 (Dir ["x", File "foo"; "d", Dir ["a", File "barr"]]); sync ();
      (* Rename a file *)
      let newfs = Dir ["y", File "foo"; "d", Dir ["a", File "barr"]] in
      put R2 newfs;
      testmoves "1" "File rename" `Move 1;
      check "2" R1 newfs;
      (* Rename a directory *)
      let newfs = Dir ["y", File "foo"; "e", Dir ["a", File "barr"]] in
      put R2 newfs;
      testmoves "3" "Directory rename" `Move 1;
      check "4" R1 newfs;
      (* Move a file *)
      let newfs = Dir ["e", Dir ["a", File "barr"; "y", File "foo"]] in
      put R2 newfs;
      testmoves "5" "File move" `Move 1;
      check "6" R1 newfs;
      (* Move a directory *)
      put R1 (Dir ["d", Dir ["a", File "barr"]; "q", Dir []]); sync ();
      let newfs = Dir ["q", Dir ["d", Dir ["a", File "barr"]]] in
      put R2 newfs;
      testmoves "7" "Directory move" `Move 1;
      check "8" R1 newfs;
      (* Multiple moves and renames *)
      put R1 (Dir []); put R2 (Dir []); sync ();
      put R1 (Dir ["x", File "foo"; "y", File "bar"; "z", File "bah";
        "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]]);
      sync ();
      let newfs = Dir ["y", File "bar"; "o", File "bah";
        "c", Dir ["b", File "quu"; "x", File "foo"; "z", File "bar"];
        "e", Dir ["a", File "barr"]] in
      put R1 newfs;
      testmoves "9" "Multi-rename" `Move ~total:4 3;
      check "10" R2 newfs;
      (* Non-rename a file *)
      put R1 (Dir []); put R2 (Dir []); sync ();
      put R1 (Dir ["y", File "bar"]); sync ();
      put R1 (Dir ["x", File "bah"]);
      testmoves "11" "Non-rename" `NoMove ~total:2 0;
      check "12" R2 (Dir ["x", File "bah"]);
      (* Non-rename a dir *)
      put R1 (Dir []); put R2 (Dir []); sync ();
      put R1 (Dir ["y", Dir ["a", File "bar"]]); sync ();
      put R1 (Dir ["x", Dir ["a", File "bah"]]);
      testmoves "13" "Non-rename dir" `NoMove ~total:2 0;
      check "14" R2 (Dir ["x", Dir ["a", File "bah"]]);
    );

    runtest "moves/renames 2 (reverting)" ["moves-experimental = true"; "force = " ^ rr1] (fun () ->
      put R1 (Dir []); put R2 (Dir []); sync ();
      (* Create a file and a directory *)
      let origfs = Dir ["x", File "foo"; "d", Dir ["a", File "barr"]] in
      put R1 origfs; sync ();
      (* Rename a file *)
      let newfs = Dir ["y", File "foo"; "d", Dir ["a", File "barr"]] in
      put R2 newfs;
      testmoves "1" "File rename" `RevertMove 1;
      check "2" R2 origfs;
      (* Rename a directory *)
      let newfs = Dir ["x", File "foo"; "e", Dir ["a", File "barr"]] in
      put R2 newfs;
      testmoves "3" "Directory rename" `RevertMove 1;
      check "4" R2 origfs;
      (* Move a file *)
      let newfs = Dir ["d", Dir ["a", File "barr"; "x", File "foo"]] in
      put R2 newfs;
      testmoves "5" "File move" `RevertMove 1;
      check "6" R1 origfs;
      (* Move a directory *)
      let origfs = Dir ["d", Dir ["a", File "barr"]; "q", Dir []] in
      put R1 origfs; put R2 origfs; sync ();
      let newfs = Dir ["q", Dir ["d", Dir ["a", File "barr"]]] in
      put R2 newfs;
      testmoves "7" "Directory move" `RevertMove 1;
      check "8" R1 origfs;
      (* Multiple moves and renames *)
      put R1 (Dir []); put R2 (Dir []); sync ();
      let origfs = Dir ["x", File "foo"; "y", File "bar"; "z", File "bah";
        "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 origfs; put R2 origfs; sync ();
      let newfs = Dir ["y", File "bar"; "o", File "bah";
        "c", Dir ["b", File "quu"; "x", File "foo"; "z", File "bar"];
        "e", Dir ["a", File "barr"]] in
      put R2 newfs;
      testmoves "9" "Multi-rename" `Move ~total:4 3;
      check "10" R1 origfs;
    );

    runtest "moves/renames 3 (overwriting)" ["moves-experimental = true"] (fun () ->
      put R1 (Dir []); put R2 (Dir []); sync ();
      (* Create files and directories *)
      let origfs = Dir ["x", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 origfs; put R2 origfs; sync ();
      (* Rename a file over another *)
        (* Currently not supported by move detection *)
      (* Rename a file over a directory *)
      let newfs = Dir ["c", File "foo"; "y", File "bar"; "d", Dir ["a", File "barr"]] in
      put R1 newfs;
      testmoves "1" "File rename" `Move 1;
      check "2" R2 newfs;
      (* Rename a directory over another *)
        (* Currently not supported by move detection *)
      (* Rename a directory over a file *)
      put R1 origfs; put R2 origfs; sync ();
      let newfs = Dir ["x", File "foo"; "c", Dir ["b", File "quu"]; "y", Dir ["a", File "barr"]] in
      put R1 newfs;
      testmoves "3" "Directory rename" `Move 1;
      check "4" R2 newfs;
    );

    runtest "moves/renames 4 (reverting overwrites)" ["moves-experimental = true"; "force = " ^ rr1] (fun () ->
      put R1 (Dir []); put R2 (Dir []); sync ();
      (* Create files and directories *)
      let origfs = Dir ["x", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 origfs; sync ();
      (* Rename a file over a directory *)
      let newfs = Dir ["c", File "foo"; "y", File "bar"; "d", Dir ["a", File "barr"]] in
      put R2 newfs;
      testmoves "1" "File rename" `RevertNoMove 1;
      check "2" R2 origfs;
      (* Rename a directory over a file *)
      put R1 origfs; put R2 origfs; sync ();
      let newfs = Dir ["x", File "foo"; "c", Dir ["b", File "quu"]; "y", Dir ["a", File "barr"]] in
      put R2 newfs;
      testmoves "3" "Directory rename" `RevertNoMove 1;
      check "4" R2 origfs;
    );

    runtest "moves/renames 5 (conflicts)" ["moves-experimental = true"; "force = " ^ rr1] (fun () ->
      put R1 (Dir []); put R2 (Dir []); sync ();
      (* Create files and directories *)
      let origfs = Dir ["x", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 origfs; sync ();
      (* Rename a file with delete conflict *)
      let newfs1 = Dir ["c", File "foo"; "y", File "bar"; "d", Dir ["a", File "barr"]]
      and newfs2 = Dir ["x", File "foo"; "y", File "bar"; "d", Dir ["a", File "barr"]] in
      put R1 newfs1;
      put R2 newfs2;
      testmoves "1" "Conflicting file rename" `Move 1;
      check "2" R2 newfs1;
      (* Rename directory with delete conflict *)
      put R1 origfs; put R2 origfs; sync ();
      let newfs1 = Dir ["x", File "foo"; "y", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]]
      and newfs2 = Dir ["x", File "foo"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 newfs1;
      put R2 newfs2;
      testmoves "3" "Conflicting directory rename" `Move 1;
      check "4" R2 newfs1;
      (* Rename a file with change conflict *)
      put R1 origfs; put R2 origfs; sync ();
      let newfs1 = Dir ["z", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]]
      and newfs2 = Dir ["x", File "fooz"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 newfs1;
      put R2 newfs2;
      testmoves "5" "Conflicting file rename" `NoMove 1;
      check "6" R2 newfs1;
      (* Rename directory with change conflict *)
      let newfs = Dir ["x", File "foo"; "e", Dir ["a", File "barr"]] in
      put R1 newfs;
      put R2 (Dir ["x", File "foo"; "d", Dir ["b", File "barr"]]);
      testmoves "7" "Conflicting directory rename" `NoMove 1;
      check "8" R2 newfs;
      (* Rename a file with file create conflict *)
      put R1 origfs; put R2 origfs; sync ();
      let newfs1 = Dir ["z", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]]
      and newfs2 = Dir ["x", File "foo"; "y", File "bar"; "z", File "fooz"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 newfs1;
      put R2 newfs2;
      testmoves "9" "Conflicting file rename" `Move 1;
      check "10" R2 newfs1;
      (* Rename a file with dir create conflict *)
      put R1 origfs; put R2 origfs; sync ();
      let newfs1 = Dir ["z", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]]
      and newfs2 = Dir ["x", File "foo"; "y", File "bar"; "z", Dir []; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 newfs1;
      put R2 newfs2;
      testmoves "11" "Conflicting file rename" `Move 1;
      check "12" R2 newfs1;
      (* Rename a dir with file create conflict *)
      put R1 origfs; put R2 origfs; sync ();
      let newfs1 = Dir ["x", File "foo"; "y", File "bar"; "z", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]]
      and newfs2 = Dir ["x", File "foo"; "y", File "bar"; "z", File "fooz"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 newfs1;
      put R2 newfs2;
      testmoves "13" "Conflicting directory rename" `Move 1;
      check "14" R2 newfs1;
      (* Rename a dir with dir create conflict *)
        (* Currently not supported by reconciliation + move detection *)
    );

    runtest "moves/renames 6 (unsupported)" ["moves-experimental = true"] (fun () ->
      put R1 (Dir []); put R2 (Dir []); sync ();
      (* Create files and directories *)
      let origfs = Dir ["x", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 origfs; sync ();
      (* Rename two files with a target conflict *)
      let newfs1 = Dir ["z", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]]
      and newfs2 = Dir ["x", File "foo"; "z", File "bar"; "c", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]] in
      put R1 newfs1;
      put R2 newfs2;
      testmoves "1" "Unsupported conflicting file rename target" `NoMove ~total:2 0;
      (* Rename two directories with a target conflict *)
      let newfs1 = Dir ["x", File "foo"; "y", File "bar"; "z", Dir ["b", File "quu"]; "d", Dir ["a", File "barr"]]
      and newfs2 = Dir ["x", File "foo"; "y", File "bar"; "c", Dir ["b", File "quu"]; "z", Dir ["a", File "barr"]] in
      put R1 newfs1;
      put R2 newfs2;
      testmoves "2" "Unsupported conflicting dir rename target" `NoMove ~total:4 0;
      (* Rename a directory with renamed child *)
      put R1 (Dir []); put R2 (Dir []); sync ();
      put R1 (Dir ["y", Dir ["a", File "bar"]]); sync ();
      put R1 (Dir ["x", Dir ["b", File "bar"]]);
      testmoves "3" "Rename dir with renamed child" `NoMove ~total:2 0;
      check "4" R2 (Dir ["x", Dir ["b", File "bar"]]);
    );
  end;

  if not bothRootsLocal then
  begin
    let localR, remoteR, localRaw =
      match r1 with
      | Common.Local, _ -> R1, R2, r1
      | _ -> R2, R1, r2
    in

    (* Test RPC function "fingerprintSubfile" *)
    runtest "RPC: transfer append" [] (fun () ->
      let prefixLen = 1024 * 1024 + 1 in
      let len = prefixLen + 31 in
      let contents = String.make len '.' in
      let fileName = "bigfile" in
      let prefixPath = Path.fromString fileName in
      let (workingDir, _) = Fspath.findWorkingDir (snd localRaw) prefixPath in
      let prefixName = Path.toString (Os.tempPath ~fresh:false workingDir prefixPath) in
      put remoteR (Dir [(fileName, File contents)]);
      put localR (Dir [(prefixName, File (String.sub contents 0 prefixLen))]);
      sync ();
      check "1" localR (Dir [(fileName, File contents)]);
    );

    (* Test RPC function "updateProps" *)
    runtest "RPC: update props" ["times = true"] (fun () ->
      let state = [("a", File "x")] in
      put remoteR (Dir state);
      put localR (Dir []);
      sync ();
      (* Having to sleep here is an unfortunate side-effect of the current
         Windows limitations-inspired time comparison algorithm which is
         designed to work on FAT filesystems (2-second granularity). *)
      Unix.sleep 2;
      put remoteR (Dir state);
      sync ();
      check "1" localR (Dir state);
    );

    (* Test RPC function "replaceArchive" *)
    runtest "RPC: replaceArchive" [] (fun () ->
      put localR (Dir [("n", File "to delete")]);
      put remoteR (Dir []);
      sync ();
      put remoteR (Dir []);
      sync ();
      check "1" localR (Dir []);
    );

    (* Test RPC functions "mkdir" and "setDirProp" *)
    runtest "RPC: mkdir, setDirProp" [] (fun () ->
      let state = [("subd", Dir [])] in
      put localR (Dir state);
      put remoteR (Dir []);
      sync ();
      check "1" remoteR (Dir state);
    );

    (* Test RPC function "setupTargetPaths" *)
    runtest "RPC: merge" ["merge = Name ma -> echo x> NEW"; "backupcurr = Name ma"] (fun () ->
      let result = match Sys.os_type with
        | "Win32" -> ("ma", File "x\r\n")
        | _ -> ("ma", File "x\n")
      in
      put localR (Dir [("ma", File "a")]);
      put remoteR (Dir [("ma", File "b")]);
      sync ();
      check "1" localR (Dir [result]);
      check "2" remoteR (Dir [result]);
    );
  end;

  if !failures = 0 then
    Util.msg "Success :-)\n"
  else
    raise (Util.Fatal "Self-tests failed\n")

(* Initialization: tie the knot between this module and Uicommon *)
let _ = (Uicommon.testFunction := test)
