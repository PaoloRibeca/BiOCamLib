(*
    Files.ml -- (c) 2020-2025 Paolo Ribeca, <paolo.ribeca@gmail.com>

    This file is part of BiOCamLib, the OCaml foundations upon which
    a number of the bioinformatics tools I developed are built.

    Files.ml implements tools to iterate over sequences present in
    FASTA and SE/PE FASTQ files.
    Reads can be processed immediately or stored for future use when needed.

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <https://www.gnu.org/licenses/>.
*)

open Better

module Exception =
  struct
    include Exception
    let raise_malformed ?(comment = "") ?(path2 = "") __FUNCTION__ line kind path =
      let files =
        if path2 = "" then
          "file '" ^ path ^ "'"
        else
          "file(s) '" ^ path ^ "' and/or '" ^ path2 ^ "'"
      and comment =
        if comment <> "" then
          " (" ^ comment ^ ")"
        else
          comment in
      Exception.raise __FUNCTION__ IO_Format
        (Printf.sprintf "On line %d: Malformed %s %s%s" line kind files comment)
  end

(* Abstraction for paths to be used in scripts *)
module QuotedPath:
  sig
    type t = {
      unquoted : string;
      quoted : string
    }
    val none: t
    val to_string: t -> string
    val of_string: string -> t
    (* All the following functions can fail *)
    val get_absolute : string -> t
    val get_executable : string -> t
    val concat_to : t -> string -> t
    val append_to : t -> string -> t
    val get_in_directory : t -> string -> string -> t
  end
= struct
    (* PUBLIC *)
    type t = {
      unquoted: string;
      quoted: string
    }
    let none = { unquoted = ""; quoted = "" }
    (* Marshalling. We use double escaping of tabs *)
    let to_string { unquoted; quoted } = String.escaped unquoted ^ "\t" ^ String.escaped quoted |> String.escaped
    let of_string s =
      let s = Scanf.unescaped s |> String.Split.on_char_as_array '\t' in
      assert (Array.length s = 2);
      { unquoted = Scanf.unescaped s.(0); quoted = Scanf.unescaped s.(1) }
    (* PRIVATE *)
    let get_from_shell exc_f s =
      try
        Processes.Subprocess.spawn_and_read_single_line s
      with _ ->
        exc_f s
    let get_quoted s =
      get_from_shell
        (fun s -> Exception.raise __FUNCTION__ IO_Format (Printf.sprintf "Could not get quoted name for '%s'" s))
        (Printf.sprintf "bash -c 'printf \"%%q\" \"%s\"'" s)
    let get_in_path s =
      get_from_shell
        (fun s -> Exception.raise __FUNCTION__ IO_Format (Printf.sprintf "Executable '%s' not found in $PATH" s))
        (Printf.sprintf "bash -c 'command -v \"%s\"'" s)
    (* PUBLIC *)
    let get_absolute s =
      let unquoted =
        if Filename.is_relative s then
          Filename.concat (Sys.getcwd ()) s
        else
          s in
      { unquoted; quoted = get_quoted unquoted }
    let get_executable s =
      let unquoted = get_in_path s in
      { unquoted; quoted = get_quoted unquoted }
    let concat_to fn name =
      { unquoted = Filename.concat fn.unquoted name; quoted = Filename.concat fn.quoted (get_quoted name) }
    let append_to fn suffix =
      { unquoted = fn.unquoted ^ suffix; quoted = fn.quoted ^ (get_quoted suffix) }
    let get_in_directory directory basename extension = append_to (concat_to directory basename) extension
  end

(* Transparent decompression of gzip- and bzip2-compressed files.
   Compression is detected from the initial bytes of the file rather than from its name,
    as a compressed file is routinely handed over with the wrong extension *)
module Compressed:
  sig
    (* Returns the channel the (possibly decompressed) contents can be read from, and the
        function needed to close it - which is not always close_in(), as decompressed contents
        arrive through a helper process which has to be reaped.
       When compression is false, the file is assumed to be plain and nothing is spawned *)
    val open_input: ?compression:bool -> string -> in_channel * (unit -> unit)
  end
= struct
    (* PRIVATE *)
    (* Magic numbers of the formats we recognise, and the number of bytes needed to tell
        them apart *)
    let gzip_magic = "\031\139"
    let bzip2_magic = "BZh"
    let magic_length = 3
    (* Size of the buffer used to replay the contents of a stream *)
    let buffer_length = 65536
    (* The file might be shorter than magic_length bytes, or even empty.
       We read bytes rather than lines, as the contents can be binary *)
    let read_magic channel =
      let res = Bytes.create magic_length in
      let rec read_more so_far =
        if so_far = magic_length then
          so_far
        else
          let read = input channel res so_far (magic_length - so_far) in
          if read = 0 then so_far else read_more (so_far + read) in
      Bytes.sub_string res 0 (read_more 0)
    (* The command decompressing the magic number found, if any *)
    let decompressor magic =
      if String.starts_with ~prefix:gzip_magic magic then
        Some [| "gzip"; "-cd" |]
      else if String.starts_with ~prefix:bzip2_magic magic then
        Some [| "bzip2"; "-cd" |]
      else
        None
    (* The read ends of the pipes of every helper still open. The replayer forked below never
        execs, so it inherits the whole descriptor table - including these - and an inherited
        reader would keep an earlier decompressor from ever seeing EPIPE, leaving a reap of it
        blocked for good. cloexec cannot help where there is no exec, so the child closes them by
        hand and this is the list of what to close *)
    let live_read_ends = ref []
    (* Waits for a helper process, and decides whether its exit was legitimate.
       Two outcomes are expected and mean opposite things:
        - the contents were consumed to the end, and the helper exited by itself. Anything other
           than 0 is then a real failure - a truncated or corrupt archive exits 1 - and silently
           accepting it is how a short read becomes a short DATASET, with every downstream ratio
           computed over whatever happened to arrive;
        - the caller stopped reading early and closed the channel, so the helper died of SIGPIPE.
           That is not a failure and must not raise.
       The status alone separates them, which is why this stays local to reap: only a closed pipe
        produces SIGPIPE, and a helper reaped after a complete read cannot have received one *)
    let reap command pid =
      match Unix.waitpid [] pid with
      | _, Unix.WSIGNALED n when n = Sys.sigpipe -> ()
      | _, status ->
        let cmd = String.concat " " (Array.to_list command) in
        Processes.Subprocess.handle_termination_status
          ~kind:(Exception.Kind.Subprocess cmd) cmd "" status
      | exception Unix.Unix_error (Unix.ECHILD, _, _) -> () (* Already reaped, which is not an error *)
    (* Spawns command with descr as its standard input (of which we relinquish ownership).
       Returns the channel the output of the command can be read from, and the function
        closing it and reaping the process.
       The returned closure is idempotent: KPopCount calls delete on an iterator that has already
        deleted itself at EOF, so a second close is a live path rather than a hypothetical one *)
    let spawn command descr =
      let pipe_in, pipe_out = Unix.pipe ~cloexec:true () in
      let pid =
        try Unix.create_process command.(0) command descr pipe_out Unix.stderr with
        | Unix.Unix_error (Unix.ENOENT, _, _) ->
          (* Without this the failure escapes as a raw Unix_error, which Better.Exception.handle
              cannot classify and therefore reports as an uncaught exception plus a backtrace *)
          Exception.raise __FUNCTION__ Initialize
            (Printf.sprintf "Cannot decompress: '%s' not found in PATH" command.(0)) in
      Unix.close pipe_out;
      Unix.close descr;
      let channel = Unix.in_channel_of_descr pipe_in in
      live_read_ends := pipe_in :: !live_read_ends;
      let closed = ref false in
      channel,
      (fun () ->
        if not !closed then begin
          closed := true;
          live_read_ends := List.filter (fun fd -> fd <> pipe_in) !live_read_ends;
          close_in channel;
          reap command pid
        end)
    (* PUBLIC *)
    let open_input ?(compression = true) path =
      if not compression then begin
        (* The caller knows the contents to be plain, and we spawn nothing *)
        let channel = open_in path in
        channel, (fun () -> close_in channel)
      end else begin
        (* A failing stat() is not an error here - we just consider the path not to be a
            regular file, and let the open() which follows emit a better error message *)
        let is_regular = try (Unix.stat path).st_kind = Unix.S_REG with _ -> false in
        let channel = open_in path in
        let magic = read_magic channel in
        if is_regular then begin
          (* A regular file can be rewound by reopening it *)
          close_in channel;
          match decompressor magic with
          | None ->
            let channel = open_in path in
            channel, (fun () -> close_in channel)
          | Some command ->
            Unix.openfile path [ Unix.O_RDONLY ] 0 |> spawn command
        end else begin
          (* A stream cannot be rewound, so the bytes we have just read must be replayed by a
              forked writer feeding the standard input of the command.
             That has to happen for plain contents too, which is what cat is for - and the
              reason why ~compression:false is worth having *)
          let command =
            match decompressor magic with
            | Some command -> command
            | None -> [| "cat" |] in
          let pipe_in, pipe_out = Unix.pipe ~cloexec:true () in
          (* Sampled BEFORE the fork, so the child closes the helpers that existed when it was
              made and not, through a shared ref it does not have, any made afterwards *)
          let inherited = !live_read_ends in
          match Unix.fork () with
          | 0 -> (* I am the writer *)
            Unix.close pipe_in;
            (* Everything this child does not need: it never execs, so it holds the read end of
                every earlier decompressor's pipe, and while it does so that decompressor cannot
                receive EPIPE *)
            List.iter (fun fd -> try Unix.close fd with Unix.Unix_error _ -> ()) inherited;
            let out = Unix.out_channel_of_descr pipe_out and buf = Bytes.create buffer_length in
            begin try
              output_string out magic;
              (* We copy bytes rather than lines, as the contents can be binary.
                 We flush before each read, as the latter blocks - were we not to do so,
                  what we have replayed so far would sit in the buffer, and a stream
                  delivering its contents slowly would stall until 64 KB had accumulated *)
              let rec copy () =
                flush out;
                let read = input channel buf 0 buffer_length in
                if read > 0 then begin
                  output out buf 0 read;
                  copy ()
                end in
              copy ();
              close_out out
            with e ->
              Printf.eprintf "(%s): While replaying stream '%s': %s\n%!"
                __FUNCTION__ path (Printexc.to_string e);
              Unix._exit 1 (* Do not flush buffers or do anything else *)
            end;
            Unix._exit 0 (* Do not flush buffers or do anything else *)
          | pid -> (* I am the reader *)
            Unix.close pipe_out;
            close_in channel;
            let channel, close = spawn command pipe_in in
            (* Two processes to account for, and in this order: the decompressor first, because
                its status is the one that says whether the CONTENTS were whole, and then our own
                replayer, whose non-zero exit means the replay itself broke down (it reports the
                reason on stderr before exiting 1). The replayer is named rather than described,
                since a message about "gzip -cd" failing would send the reader to the wrong
                process entirely *)
            channel,
            (fun () ->
              close ();
              reap [| Printf.sprintf "<stream replayer for '%s'>" path |] pid)
        end
      end
  end

module Base =
  struct
    module Read =
      struct
        type t = {
          tag: string;
          seq: string;
          qua: string (* Reads from FASTA files have empty qualities *)
        }
        let empty = { tag = ""; seq = ""; qua = "" } (* Immutable *)
      end
    type linter_t = string -> string
    (* C++-style iterators *)
    module Iterator =
      struct
        (* Initialiser type is linter and path *)
        type init_t = linter_t * string
        (* Return type is read ID, segment ID, and (tag, sequence, qualities) *)
        type ret_t = int * int * Read.t
        module type Type_t =
          sig
            (* Everything a general iterator has but the creation, which is the
               member that differs: this one takes a flag enabling transparent
               decompression.  Included rather than written out again, so that a
               member added to Iterator_base_t cannot quietly fail to arrive *)
            include Iterator_base_t with type init_t := init_t and type ret_t := ret_t
            val create: ?compression:bool -> init_t -> t
            (* Returns file path and number of parsed lines *)
            val info: t -> string * int
            (* Same as get(), but applies different functions to SE and PE records.
               Helpful when processing files with unknown or variable format *)
            val get_se_pe: t -> (ret_t -> unit) -> (ret_t -> ret_t -> unit) -> unit
            val get_se_pe_and_incr: t -> (ret_t -> unit) -> (ret_t -> ret_t -> unit) -> unit
          end
        (* Here type 'a could be a string (path) or a format abstraction *)
        type 'a t = ?linter:linter_t -> ?compression:bool -> ?verbose:bool ->
                    (ret_t -> unit) -> 'a -> unit
        type 'a se_pe_t = ?linter:linter_t -> ?compression:bool -> ?verbose:bool ->
                          (ret_t -> unit) -> (ret_t -> ret_t -> unit) -> 'a -> unit
      end
  end

module FASTA:
  sig
    (* C++-style iterators *)
    module Iterator: Base.Iterator.Type_t (* Iterator.t is opaque *)
    (* OCaml-style iterator *)
    val iter: string Base.Iterator.t
    (* This file format also has a specialised parallelised high-throughput implementation *)
    val parallel_iter: ?linter:Base.linter_t -> ?compression:bool ->
                       ?buffered_chunks_per_thread:int -> ?max_memory:int -> ?verbose:bool ->
                       string -> (int -> (string * string) list -> 'a) -> ('a -> unit) -> int -> unit
  end
= struct
    module Iterator: Base.Iterator.Type_t =
      struct
        type t = {
          linter: string -> string;
          path: string;
          input: in_channel;
          close: unit -> unit; (* Closing the input might imply reaping a decompressor *)
          mutable lines: int; (* Number of lines read so far *)
          mutable eof_reached: bool;
          (* *)
          mutable progr: int; (* Sequence progressive (from 0) *)
          mutable tag: string; (* Tag of sequence currently in buffer *)
          mutable next: string; (* Tag of the next sequence *)
          buf: Buffer.t;
          mutable seq: string
        }
        let empty () = {
          linter = Fun.id;
          path = "";
          input = stdin;
          close = (fun () -> ());
          lines = 0;
          eof_reached = true;
          progr = -1;
          tag = "";
          next = "";
          buf = Buffer.create 128;
          seq = ""
        }
        let info it = it.path, it.lines
        let is_empty it =
          (* Here we have to be careful as the last sequence will be consumed
              _after_ the stream has ended *)
          it.eof_reached && it.tag = ""
        let delete it =
          it.close ();
          it.eof_reached <- true;
          Buffer.reset it.buf
          [@@inline]
        let incr it =
          if it.eof_reached then
            (* Here we have to be careful as the last sequence will be consumed
                _after_ the stream has ended *)
            if it.tag <> "" then begin
              it.tag <- "";
              it.seq <- ""
            end else
              ()
          else begin            
            try
              (* The invariant is to have the label of the new sequence loaded in it.next
                  and an empty buffer *)
              it.tag <- it.next;
              it.progr <- it.progr + 1;
              let line = ref "" in
              while line := input_line it.input; it.lines <- it.lines + 1; !line = "" || !line.[0] <> '>' do
                it.linter !line |> Buffer.add_string it.buf
              done;
              (* An empty tag already means that no record is currently in hand - it is what
                  incr() leaves behind once the last record has been consumed - so a nameless
                  record would be indistinguishable from it, and its sequence would vanish *)
              if String.length !line = 1 then
                Exception.raise_malformed __FUNCTION__ it.lines "FASTA" it.path
                  ~comment:"header has an empty name";
              it.next <- String.sub !line 1 (String.length !line - 1);
              it.seq <- Buffer.contents it.buf;
              Buffer.clear it.buf
            with
            | End_of_file ->
              it.next <- "";
              it.seq <- Buffer.contents it.buf;
              delete it
            | e ->
              (* Reaching the end is not the only way out of the walk above:
                 a malformed record raises too, and leaving through that arm
                 alone skipped the close, so the channel and the helper behind
                 it were left to process exit to tidy up.
                 What this does NOT do is recover the helper's exit status.
                 Abandoning the read closes the pipe, the helper dies of
                 SIGPIPE, and reap() reads that as the legitimate early stop it
                 usually is -- so a corrupt archive that decodes to malformed
                 content still reports the content.  Asking destroys the
                 answer; the case that is caught is the archive read to its
                 end, which is also the dangerous one, since there the content
                 stays well-formed and nothing else would say a word. *)
              delete it;
              raise e
          end
          [@@inline]
        let create ?(compression = true) (linter, path) =
          let input, close = Compressed.open_input ~compression path in
          let res = { (empty ()) with linter; path; input; close; eof_reached = false } in
          begin try
            (* The invariant is to have the label of the new sequence loaded in it.next
                and an empty buffer *)
            let line = ref "" in
            while line := input_line res.input; res.lines <- res.lines + 1; !line = "" || !line.[0] <> '>' do
              if !line <> "" then
                Exception.raise_malformed __FUNCTION__ res.lines "FASTA" path ~comment:"header expected"
            done;
            (* As in incr(), a nameless record would be indistinguishable from the absence
                of one *)
            if String.length !line = 1 then
              Exception.raise_malformed __FUNCTION__ res.lines "FASTA" path
                ~comment:"header has an empty name";
            res.next <- String.sub !line 1 (String.length !line - 1);
            (* Now that we've got the header, we parse the sequence and the next header *)
            incr res
          with
          | End_of_file ->
            delete res
          | e ->
            (* As in incr() below: the close has to happen on the way out
               however the walk ended, or a corrupt archive reports the
               malformed content it decoded to and not itself *)
            delete res;
            raise e
          end;
          res
        let get it f =
          if it.tag = "" then
            () (* This can also happen at the beginning *)
          else
            f (it.progr, 0, { Base.Read.tag = it.tag; seq = it.seq; qua = "" })
          [@@inline]
        let get_se_pe it f _ = get it f [@@inline]
        let get_and_incr it f =
          let res = get it f in
          incr it;
          res
          [@@inline]
        let get_se_pe_and_incr it f _ = get_and_incr it f [@@inline]
      end
    let iter ?(linter = Sequences.Lint.dnaize ~keep_lowercase:false ~keep_dashes:false)
             ?(compression = true) ?(verbose = false) f path =
      if verbose then
        Printf.eprintf "(%s): Reading FASTA file '%s': Begin\n%!" __FUNCTION__ path;
      let it = Iterator.create ~compression (linter, path) in
      while Iterator.is_empty it |> not do
        Iterator.get_and_incr it f (* This also calls Iterator.delete() *)
      done;
      if verbose then
        Printf.eprintf "(%s): Reading FASTA file '%s': End\n%!" __FUNCTION__ path
    let parallel_iter ?(linter = Sequences.Lint.dnaize ~keep_lowercase:false ~keep_dashes:false)
                      ?(compression = true) ?(buffered_chunks_per_thread = 10)
                      ?(max_memory = 1000000000) ?(verbose = false)
                      path (f:int -> (string * string) list -> 'a) (g:'a -> unit) threads =
      let max_block_bytes = max_memory / (buffered_chunks_per_thread * threads) in
      (* Parallel section *)
      let input, close = Compressed.open_input ~compression path in
      let current = ref "" and seq = Buffer.create 1048576
      and read = ref 0 and seqs = ref 0 and eof_reached = ref false in
      let read_up_to_next_sequence_name () =
        let res = ref "" in
        Buffer.clear seq;
        while not !eof_reached && !res = "" do
          try
            let line = input_line input in
            incr read;
            if line <> "" then begin
              if line.[0] = '>' then begin
                (* A bare '>' is fatal here exactly as it is in Iterator. An empty name would
                    otherwise leave [res] empty, so that the loop kept reading while [seq] -
                    cleared once on entry and not again - accumulated the nameless record's bases
                    on top of the previous record's, handing the caller a single record whose
                    sequence is two concatenated *)
                if String.length line = 1 then
                  Exception.raise_malformed __FUNCTION__ !read "FASTA" path
                    ~comment:"header has an empty name";
                res := String.sub line 1 (String.length line - 1)
              end else
                linter line |> Buffer.add_string seq
            end
          with End_of_file ->
            eof_reached := true
        done;
        current := !res in
      if verbose then
        Printf.teprintf "0 lines read%!\n";
      read_up_to_next_sequence_name ();
      if Buffer.contents seq <> "" then
        Exception.raise_malformed __FUNCTION__ !read "FASTA" path
          ~comment:(Buffer.contents seq |> Printf.sprintf "found contents '%s' before sequence name");
      if not !eof_reached then
        Processes.Parallel.process_stream_chunkwise ~buffered_chunks_per_thread:buffered_chunks_per_thread
          (fun () ->
            (* Read more sequences, up to max_block_bytes. Must be re-entrant.
              As invariant, we assume we have always just read the name of the next sequence *)
            if not !eof_reached then begin
              let bytes = ref 0 and seqs_base = !seqs and chunk = ref [] in
              while not !eof_reached && !bytes < max_block_bytes do (* We read at least one sequence *)
                let current = !current in
                read_up_to_next_sequence_name ();
                let seq = Buffer.contents seq in
                if seq = "" then
                  Exception.raise_malformed __FUNCTION__ !read "FASTA" path
                    ~comment:(Printf.sprintf "sequence '%s' is empty" current);
                incr seqs;
                List.accum chunk (current, seq);
                bytes := !bytes + String.length current + String.length seq
              done;
              if verbose then
                Printf.teprintf "%d %s read%!\n" !read (String.pluralize_int "line" !read);
              seqs_base, !chunk
            end else
              raise End_of_file)
          (fun (seqs_base, chunk) ->
            let res = List.rev chunk |> f seqs_base in
            if verbose then begin
              let seqs = List.length chunk in
              Printf.teprintf "%d more %s processed%!\n" seqs (String.pluralize_int "sequence" seqs)
            end;
            res)
          g threads;
      (* Closed HERE, in the parent, and not where EOF is met: the reader closure above runs
          inside the input child Processes.Parallel forks, while the decompressor was created by
          the parent, so a close from there reaps nothing (waitpid answers ECHILD) and the
          exit-status check close performs would not run at all.
         Reached on every path - an empty or immediately-EOF file skips the parallel section and
          still arrives here - and close is idempotent *)
      close ()
  end

(* At this level we do not care whether the FASTQ is SE, PE or interleaved *)
module FASTQ:
  sig
    (* C++-style iterators *)
    module Iterator: Base.Iterator.Type_t (* Iterator.t is opaque *)
    (* OCaml-style iterator *)
    val iter: string Base.Iterator.t
  end
= struct
    (* We don't constrain the signature here so that the rest of the module can see the type *)
    module Iterator =
      (* Iterator over a single-end non-interleaved FASTQ file *)
      struct
        type t = {
          linter: string -> string;
          path: string;
          input: in_channel;
          close: unit -> unit; (* Closing the input might imply reaping a decompressor *)
          mutable lines: int; (* Number of lines read so far *)
          mutable eof_reached: bool;
          (* *)
          mutable progr: int; (* Sequence progressive (from 0) *)
          mutable read: Base.Read.t
        }
        let empty () = {
          linter = Fun.id;
          path = "";
          input = stdin;
          close = (fun () -> ());
          lines = 0;
          eof_reached = true;
          progr = -1;
          read = Base.Read.empty
        }
        let info it = it.path, it.lines
        let is_empty it = it.eof_reached
        let delete it =
          it.close ();
          it.eof_reached <- true
          [@@inline]
        let create ?(compression = true) (linter, path) =
          let input, close = Compressed.open_input ~compression path in
          { (empty ()) with linter; path; input; close; eof_reached = false }
        let incr it =
          if it.eof_reached then
            ()
          else begin
            try
              let tag = input_line it.input in
              it.progr <- it.progr + 1;
              let seq = input_line it.input |> it.linter in
              let tmp = input_line it.input in
              let qua = input_line it.input in
              it.lines <- it.lines + 4;
              if tag = "" || tag.[0] <> '@' || tmp = "" || tmp.[0] <> '+' then
                Exception.raise_malformed __FUNCTION__ it.lines "FASTQ" it.path;
              (* An empty tag already means that no record is currently in hand - it is what
                  get() tests - so a nameless record would silently vanish *)
              if String.length tag = 1 then
                Exception.raise_malformed __FUNCTION__ it.lines "FASTQ" it.path
                  ~comment:"header has an empty name";
              it.read <- { tag = String.sub tag 1 (String.length tag - 1); seq; qua }
            with
            | End_of_file ->
              (* The close comes FIRST because the test below raises, and a
                 truncated file is exactly what a truncated archive decodes
                 to -- so leaving through that raise skipped the close on the
                 one path where the helper had just exited non-zero of its own
                 accord, which is the status reap() can actually read *)
              delete it;
              if it.lines <> (4 * (it.progr + 1)) then
                (* Last line is truncated *)
                Exception.raise_malformed __FUNCTION__ it.lines "FASTQ" it.path
                  ~comment:"file is truncated"
            | e ->
              delete it;
              raise e
          end
          [@@inline]
        let get it f =
          if it.read.tag = "" then
            () (* This can also happen at the beginning *)
          else
            (* By default, segment ID is zero.
               In case of PE reads we'll manually change this with an adaptor function *)
            f (it.progr, 0, it.read)
          [@@inline]
        let get_se_pe it f _ = get it f [@@inline]
        let get_and_incr it f =
          let res = get it f in
          incr it;
          res
          [@@inline]
        let get_se_pe_and_incr it f _ = get_and_incr it f [@@inline]
      end
    let iter ?(linter = Sequences.Lint.dnaize ~keep_lowercase:false ~keep_dashes:false)
             ?(compression = true) ?(verbose = false) f path =
      if verbose then
        Printf.eprintf "(%s): Reading FASTQ file '%s': Begin\n%!" __FUNCTION__ path;
      let it = Iterator.create ~compression (linter, path) in
      while Iterator.is_empty it |> not do (* This also calls Iterator.delete() *)
        Iterator.get_and_incr it f
      done;
      if verbose then
        Printf.eprintf "(%s): Reading FASTQ file '%s': End\n%!" __FUNCTION__ path
  end

module Tabular:
  sig
    (* C++-style iterators *)
    module Iterator: Base.Iterator.Type_t (* Iterator.t is opaque *)
    (* OCaml-style iterators *)
    val iter: string Base.Iterator.t
    val iter_se_pe: string Base.Iterator.se_pe_t
  end
= struct
    (* We don't constrain the signature here so that the rest of the module can see the type *)
    module Iterator =
      struct
        type t = {
          linter: string -> string;
          path: string;
          input: in_channel;
          close: unit -> unit; (* Closing the input might imply reaping a decompressor *)
          mutable eof_reached: bool;
          (* *)
          mutable progr: int; (* Sequence progressive (from 0) *)
          mutable line: string array
        }
        let empty () = {
          linter = Fun.id;
          path = "";
          input = stdin;
          close = (fun () -> ());
          eof_reached = true;
          progr = -1;
          line = [||]
        }
        let info it = it.path, it.progr + 1
        let is_empty it = it.eof_reached
        let delete it =
          it.close ();
          it.eof_reached <- true
          [@@inline]
        let create ?(compression = true) (linter, path) =
          let input, close = Compressed.open_input ~compression path in
          { (empty ()) with linter; path; input; close; eof_reached = false }
        let incr it =
          if it.eof_reached then
            ()
          else begin
            try
              it.line <- input_line it.input |> String.Split.on_char_as_array '\t';
              it.progr <- it.progr + 1;
              begin match Array.length it.line with
              | 2 | 3 -> (* FASTA or SE FASTQ *)
                it.line.(1) <- it.linter it.line.(1)
              | 6 -> (* PE FASTQ *)
                it.line.(1) <- it.linter it.line.(1);
                it.line.(4) <- it.linter it.line.(4)
              | n ->
                Exception.raise_malformed __FUNCTION__ it.progr "tabular" it.path
                  ~comment:(Printf.sprintf "found %d fields, expected 2, 3, or 6" n)
              end
            with
            | End_of_file ->
              delete it
            | e ->
              (* As in the FASTA and FASTQ readers: close on the way out
                 whatever ended the walk, so that a corrupt archive is reported
                 as one rather than as the malformed content it decoded to *)
              delete it;
              raise e
          end
          [@@inline]
        let get_se_pe it f g =
          if it.line = [||] then
            () (* This can also happen at the beginning *)
          else match Array.length it.line with
          | 2 -> (* FASTA *)
            f (it.progr, 0, { Base.Read.tag = it.line.(0); seq = it.line.(1); qua = "" })
          | 3 -> (* SE FASTQ *)
            f (it.progr, 0, { tag = it.line.(0); seq = it.line.(1); qua = it.line.(2) })
          | 6 -> (* PE FASTQ *)
            g (it.progr, 0, { Base.Read.tag = it.line.(0); seq = it.line.(1); qua = it.line.(2) })
              (it.progr, 1, { Base.Read.tag = it.line.(3); seq = it.line.(4); qua = it.line.(5) })
          | _ -> assert false
          [@@inline]
        let get it f = get_se_pe it f (fun one two -> f one; f two) [@@inline]
        let get_se_pe_and_incr it f g =
          let res = get_se_pe it f g in
          incr it;
          res
          [@@inline]
        let get_and_incr it f = get_se_pe_and_incr it f (fun one two -> f one; f two) [@@inline]
      end
    let iter_se_pe ?(linter = Sequences.Lint.dnaize ~keep_lowercase:false ~keep_dashes:false)
                   ?(compression = true) ?(verbose = false) f g path =
      if verbose then
        Printf.eprintf "(%s): Reading tabular file '%s': Begin\n%!" __FUNCTION__ path;
      let it = Iterator.create ~compression (linter, path) in
      while Iterator.is_empty it |> not do (* This also calls Iterator.delete() *)
        Iterator.get_se_pe_and_incr it f g
      done;
      if verbose then
        Printf.eprintf "(%s): Reading tabular file '%s': End\n%!" __FUNCTION__ path
    let iter ?(linter = Sequences.Lint.dnaize ~keep_lowercase:false ~keep_dashes:false)
             ?(compression = true) ?(verbose = false) f =
      iter_se_pe ~linter ~compression ~verbose f (fun one two -> f one; f two) [@@inline]
  end

(* An abstraction of FAST* and tabular files.
   Note that not only do we provide regular OCaml-like iterators, but also C++-like ones
    allowing to read from the file(s) and process one record at the time *)
module Reads:
  sig
    type t =
      | FASTA of string
      | SingleEndFASTQ of string
      | PairedEndFASTQ of string * string
      | InterleavedFASTQ of string
      | Tabular of string
    module Iterator: (* C++-style iterators *)
      sig
        (* Initialiser type is linter and type *)
        type init_t = Base.linter_t * t
        (* Return type is read ID, segment ID, and (tag, sequence, qualities) *)
        type ret_t = int * int * Base.Read.t
        (* As in Base.Iterator above: everything but the creation, which takes
           the flag enabling transparent decompression *)
        include Iterator_base_t with type init_t := init_t and type ret_t := ret_t
        val create: ?compression:bool -> init_t -> t
      end
    (* OCaml-style iterators *)
    val iter: t Base.Iterator.t
    val iter_se_pe: t Base.Iterator.se_pe_t
    (* A set of reads held in memory, which the iterators above do not provide: they hand each
       read to a function and forget it, whereas a store can be filtered and written back out.
       It is what a tool separating reads into singletons, selected and leftovers works on *)
    module Store:
      sig
        type reads_t := t
        type t
        (* A filter is something that separates reads into (singletons, selected, leftovers) *)
        val singleton: int
        val selected: int
        val unmarked: int
        type filter_t = (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
        val empty: t
        val create: ?keep_names:bool -> ?keep_qualities:bool -> unit -> t
        val length: t -> int
        val add_from_file: ?linter:Base.linter_t -> ?compression:bool -> ?verbose:bool ->
                           t -> reads_t -> unit
        (* Arguments to the function are store, optional filter (can be empty), name of output prefix
            (output reads can be FASTA and/or FASTQ SE and/or FASTQ PE) *)
        val to_fast: ?verbose:bool -> t -> filter_t -> string -> unit
        val to_tabular: ?verbose:bool -> t -> filter_t -> string -> unit
        val seq_length: t -> int
        (* Arguments to the function are read id, segment id, payload *)
        val iter: (Iterator.ret_t -> unit) -> t -> unit
        (* Adds sequences directly (single-end, no name or quality), for an in-memory read set *)
        val add_sequences: t -> string array -> unit
        (* The packed blob, the number of stored segments, one segment's (first base, length) span, and
            the sequence over an arbitrary base range -- for a consumer that reads the packed form *)
        val data: t -> (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
        val num_segments: t -> int
        val segment_span: t -> int -> int * int
        val sub: t -> int -> int -> string
        (* How many segments a template is made of, one for a single-end read and two for a pair,
            so that a consumer of the packed form can tell which segments make up which read. The
            segments are stored template after template *)
        val template_segments: t -> int -> int
      end
  end
= struct
    type t =
      | FASTA of string
      | SingleEndFASTQ of string
      | PairedEndFASTQ of string * string
      | InterleavedFASTQ of string
      | Tabular of string
    module Iterator =
      struct
        type init_t = Base.linter_t * t
        type ret_t = int * int * Base.Read.t
        type t =
          | ItEmpty
          | ItFASTA of FASTA.Iterator.t
          | ItSingleEndFASTQ of FASTQ.Iterator.t
          | ItPairedEndFASTQ of FASTQ.Iterator.t * FASTQ.Iterator.t
          (* Only the second of the two ends is stored in the iterator *)
          | ItInterleavedFASTQ of Base.Read.t ref * FASTQ.Iterator.t
          | ItTabular of Tabular.Iterator.t
        let empty () = ItEmpty
        let is_empty = function
          | ItEmpty -> true
          | ItFASTA it ->
            FASTA.Iterator.is_empty it
          | ItSingleEndFASTQ it ->
            FASTQ.Iterator.is_empty it
          | ItPairedEndFASTQ (it1, it2) ->
            let is_empty1 = FASTQ.Iterator.is_empty it1 and is_empty2 = FASTQ.Iterator.is_empty it2 in
            assert (is_empty1 = is_empty2);
            is_empty1
          | ItInterleavedFASTQ (read, _) ->
            !read.tag = ""
          | ItTabular it ->
            Tabular.Iterator.is_empty it
        let delete = function
          | ItEmpty -> ()
          | ItFASTA it ->
            FASTA.Iterator.delete it
          | ItSingleEndFASTQ it | ItInterleavedFASTQ (_, it) ->
            FASTQ.Iterator.delete it
          | ItPairedEndFASTQ (it1, it2) ->
            FASTQ.Iterator.delete it1;
            FASTQ.Iterator.delete it2
          | ItTabular it ->
            Tabular.Iterator.delete it
        (* The pair an interleaved file holds next: its first end into this iterator's own
           buffer and its second left in the one underneath, which is the state get_se_pe
           below reads.  Reaching that state takes two steps from wherever the file stands,
           so the making of such an iterator and every increment of it both come through
           here; before, the making left the buffer empty, which is what is_empty tests, so
           every interleaved file read as though it held nothing.  The buffer is emptied
           first, since a file that has ended must leave it so *)
        let interleaved_advance read it =
          read := Base.Read.empty;
          FASTQ.Iterator.incr it;
          if not (FASTQ.Iterator.is_empty it) then begin
            FASTQ.Iterator.get_and_incr it (fun (_, _, r) -> read := r);
            if FASTQ.Iterator.is_empty it then begin
              let path, lines = FASTQ.Iterator.info it in
              Exception.raise_malformed __FUNCTION__ lines "FASTQ" path
                ~comment:"interleaved file ends on an end without its mate"
            end
          end
        let create ?(compression = true) (linter, t) =
          match t with
          | FASTA path ->
            ItFASTA (FASTA.Iterator.create ~compression (linter, path))
          | SingleEndFASTQ path ->
            ItSingleEndFASTQ (FASTQ.Iterator.create ~compression (linter, path))
          | PairedEndFASTQ (path1, path2) ->
            ItPairedEndFASTQ (FASTQ.Iterator.create ~compression (linter, path1),
                              FASTQ.Iterator.create ~compression (linter, path2))
          | InterleavedFASTQ path ->
            let read = ref Base.Read.empty
            and it = FASTQ.Iterator.create ~compression (linter, path) in
            interleaved_advance read it;
            ItInterleavedFASTQ (read, it)
          | Tabular path ->
            ItTabular (Tabular.Iterator.create ~compression (linter, path))
        let incr = function
          | ItEmpty -> ()
          | ItFASTA it -> FASTA.Iterator.incr it
          | ItSingleEndFASTQ it -> FASTQ.Iterator.incr it
          | ItPairedEndFASTQ (it1, it2) ->
            FASTQ.Iterator.incr it1;
            FASTQ.Iterator.incr it2;
            if FASTQ.Iterator.is_empty it1 <> FASTQ.Iterator.is_empty it2 then
              let path, lines = FASTQ.Iterator.info it2 in
              Exception.raise_malformed __FUNCTION__ lines "FASTQ" path
                ~comment:"files have a different length"
          | ItInterleavedFASTQ (read, it) ->
            interleaved_advance read it
          | ItTabular it ->
            Tabular.Iterator.incr it
          [@@inline]
        let get_se_pe it f g =
          match it with
          | ItEmpty -> ()
          | ItFASTA it ->
            FASTA.Iterator.get it f
          | ItSingleEndFASTQ it ->
            FASTQ.Iterator.get it f
          | ItPairedEndFASTQ (it1, it2) ->
            let read1 = ref Base.Read.empty in
            FASTQ.Iterator.get it1 (fun (_, _, read) -> read1 := read);
            FASTQ.Iterator.get it2 (fun (progr, _, read2) -> g (progr, 0, !read1) (progr, 1, read2))
          | ItInterleavedFASTQ (read1, it) ->
            let _, lines = FASTQ.Iterator.info it in
            let progr = lines / 8 - 1 in
            FASTQ.Iterator.get it (fun (_, _, read2) -> g (progr, 0, !read1) (progr, 1, read2))
          | ItTabular it ->
            Tabular.Iterator.get_se_pe it f g
          [@@inline]
        let get it f = get_se_pe it f (fun one two -> f one; f two)
        let get_se_pe_and_incr it f g =
          let res = get_se_pe it f g in
          incr it;
          res
          [@@inline]
        let get_and_incr it f = get_se_pe_and_incr it f (fun one two -> f one; f two) [@@inline]
      end
    let iter_se_pe ?(linter = Sequences.Lint.dnaize ~keep_lowercase:false ~keep_dashes:false)
                   ?(compression = true) ?(verbose = false) f g file =
      let what =
        match file with
        | FASTA path ->
          Printf.sprintf "FASTA file '%s'" path
        | SingleEndFASTQ path ->
          Printf.sprintf "single-end FASTQ file '%s'" path
        | PairedEndFASTQ (path1, path2) ->
          Printf.sprintf "paired-end FASTQ files '%s' and '%s'" path1 path2
        | InterleavedFASTQ path ->
          Printf.sprintf "interleaved FASTQ file '%s'" path
        | Tabular path ->
          Printf.sprintf "tabular file '%s'" path in
      if verbose then
        Printf.eprintf "(%s): Reading %s: Begin\n%!" __FUNCTION__ what;
      let it = Iterator.create ~compression (linter, file) in
      while Iterator.is_empty it |> not do
        Iterator.get_se_pe_and_incr it f g (* This also calls Iterator.delete() *)
      done;
      if verbose then
        Printf.eprintf "(%s): Reading %s: End\n%!" __FUNCTION__ what
    let iter ?(linter = Sequences.Lint.dnaize ~keep_lowercase:false ~keep_dashes:false)
             ?(compression = true) ?(verbose = false) f =
      iter_se_pe ~linter ~compression ~verbose f (fun one two -> f one; f two) [@@inline]
    module Store:
      sig
        type reads_t := t
        type t
        (* A filter is something that separates reads into (singletons, selected, leftovers) *)
        val singleton: int
        val selected: int
        val unmarked: int
        type filter_t = (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
        val empty: t
        val create: ?keep_names:bool -> ?keep_qualities:bool -> unit -> t
        val length: t -> int
        val add_from_file: ?linter:Base.linter_t -> ?compression:bool -> ?verbose:bool ->
                           t -> reads_t -> unit
        (* Arguments to the function are store, optional filter (can be empty), name of output prefix
            (output reads can be FASTA and/or FASTQ SE and/or FASTQ PE) *)
        val to_fast: ?verbose:bool -> t -> filter_t -> string -> unit
        val to_tabular: ?verbose:bool -> t -> filter_t -> string -> unit
        val seq_length: t -> int
        (* Arguments to the function are read id, segment id, payload *)
        val iter: (Iterator.ret_t -> unit) -> t -> unit
        (* Adds sequences directly (single-end, no name or quality), for an in-memory read set *)
        val add_sequences: t -> string array -> unit
        (* The packed blob, the number of stored segments, one segment's (first base, length) span, and
            the sequence over an arbitrary base range -- for a consumer that reads the packed form *)
        val data: t -> (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
        val num_segments: t -> int
        val segment_span: t -> int -> int * int
        val sub: t -> int -> int -> string
        (* How many segments a template is made of, one for a single-end read and two for a pair,
            so that a consumer of the packed form can tell which segments make up which read. The
            segments are stored template after template *)
        val template_segments: t -> int -> int
      end
    = struct
        type template_t =
          | SingleEndRead of Base.Read.t
          | PairedEndRead of Base.Read.t * Base.Read.t
        type packed_t = (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
        (* Reads are held two bits per base in one growable off-heap blob, four bases to a byte, every
            segment end to end; `seg_starts` gives each segment's first base, so segment i spans bases
            [seg_starts.(i), seg_starts.(i + 1)), with `n_bases` as the final bound. A base that is not
            ACGT keeps a placeholder in the blob and its real character in the parallel `exc_pos`/`exc_chr`
            arrays, so any read reconstructs faithfully. Qualities and names are kept only when the
            constructor asks: the assembler, which never writes reads back, skips both and stores nothing
            but the packed sequence, which is all its index needs *)
        type t = {
          keep_names: bool;
          keep_quals: bool;
          mutable packed: packed_t;
          mutable n_bases: int;
          seg_starts: int Tools.ArrayStack.t;
          exc_pos: int Tools.ArrayStack.t;
          exc_chr: char Tools.ArrayStack.t;
          qua_starts: int Tools.ArrayStack.t;
          quals: Buffer.t;
          names: string Tools.ArrayStack.t;
          kinds: int Tools.ArrayStack.t (* One entry per template: 0 single-end, 1 paired-end *)
        }
        let singleton = 0
        let selected = 1
        let unmarked = 2
        type filter_t = (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
        let bases = [| 'A'; 'C'; 'G'; 'T' |]
        let code = function
          | 'A' -> 0 | 'C' -> 1 | 'G' -> 2 | 'T' -> 3
          | _ -> -1
        let create ?(keep_names = true) ?(keep_qualities = true) () =
          { keep_names;
            keep_quals = keep_qualities;
            packed = Bigarray.Array1.create Bigarray.Int8_unsigned Bigarray.C_layout 0;
            n_bases = 0;
            seg_starts = Tools.ArrayStack.empty ();
            exc_pos = Tools.ArrayStack.empty ();
            exc_chr = Tools.ArrayStack.empty ();
            qua_starts = Tools.ArrayStack.empty ();
            quals = Buffer.create 16;
            names = Tools.ArrayStack.empty ();
            kinds = Tools.ArrayStack.empty () }
        let empty = create ()
        (* Grows the blob so it can hold at least the requested number of bytes, doubling as it goes *)
        let ensure store n_bytes =
          let cap = Bigarray.Array1.dim store.packed in
          if n_bytes > cap then begin
            let n_cap = max n_bytes (max 16 (cap * 2)) in
            let grown = Bigarray.Array1.create Bigarray.Int8_unsigned Bigarray.C_layout n_cap in
            Bigarray.Array1.fill grown 0;
            if cap > 0 then
              Bigarray.Array1.blit store.packed (Bigarray.Array1.sub grown 0 cap);
            store.packed <- grown
          end
        (* Appends one read as a new segment: its sequence always, its qualities and name only when kept *)
        let add_segment store read =
          let seq = read.Base.Read.seq in
          let l = String.length seq in
          Tools.ArrayStack.push store.seg_starts store.n_bases;
          ensure store ((store.n_bases + l + 3) / 4);
          String.iteri
            (fun j ch ->
              let p = store.n_bases + j in
              let c = code ch in
              let c =
                if c < 0 then begin
                  Tools.ArrayStack.push store.exc_pos p;
                  Tools.ArrayStack.push store.exc_chr ch;
                  0
                end else
                  c in
              let byte = p / 4 and shift = (p land 3) * 2 in
              Bigarray.Array1.set store.packed byte
                (Bigarray.Array1.get store.packed byte lor (c lsl shift)))
            seq;
          store.n_bases <- store.n_bases + l;
          if store.keep_quals then begin
            Tools.ArrayStack.push store.qua_starts (Buffer.length store.quals);
            Buffer.add_string store.quals read.Base.Read.qua
          end;
          if store.keep_names then
            Tools.ArrayStack.push store.names read.Base.Read.tag
        (* The packed blob, for a consumer that reads the packed form directly *)
        let data store = store.packed
        let num_segments store = Tools.ArrayStack.length store.seg_starts
        let template_segments store i =
          if Tools.ArrayStack.get store.kinds i = 0 then 1 else 2
        (* Segment i's (first base, length) span in the packed blob *)
        let segment_span store i =
          let s = Tools.ArrayStack.get store.seg_starts i in
          let e =
            if i + 1 < Tools.ArrayStack.length store.seg_starts then
              Tools.ArrayStack.get store.seg_starts (i + 1)
            else
              store.n_bases in
          s, e - s
        (* The sequence over an arbitrary base range [start, start + len), with the non-ACGT bases in
            that range overlaid from the exceptions *)
        let sub store start len =
          let seq = Bytes.create len in
          for j = 0 to len - 1 do
            let p = start + j in
            let byte = p / 4 and shift = (p land 3) * 2 in
            Bytes.set seq j bases.((Bigarray.Array1.get store.packed byte lsr shift) land 3)
          done;
          let n_exc = Tools.ArrayStack.length store.exc_pos in
          let lo = ref 0 and hi = ref n_exc in
          while !lo < !hi do
            let mid = (!lo + !hi) / 2 in
            if Tools.ArrayStack.get store.exc_pos mid < start then lo := mid + 1 else hi := mid
          done;
          let stop = start + len in
          while !lo < n_exc && Tools.ArrayStack.get store.exc_pos !lo < stop do
            Bytes.set seq (Tools.ArrayStack.get store.exc_pos !lo - start) (Tools.ArrayStack.get store.exc_chr !lo);
            incr lo
          done;
          Bytes.to_string seq
        (* Reconstructs one segment faithfully, with its qualities and name when those were kept *)
        let get_segment store i =
          let n_seg = Tools.ArrayStack.length store.seg_starts in
          let s, len = segment_span store i in
          let seq = sub store s len in
          let qua =
            if store.keep_quals then begin
              let q_s = Tools.ArrayStack.get store.qua_starts i in
              let q_e =
                if i + 1 < n_seg then Tools.ArrayStack.get store.qua_starts (i + 1) else Buffer.length store.quals in
              if q_e > q_s then Buffer.sub store.quals q_s (q_e - q_s) else ""
            end else
              "" in
          { Base.Read.tag = (if store.keep_names then Tools.ArrayStack.get store.names i else "");
            seq;
            qua }
        (* Adds sequences directly as single-end segments (no name or quality), for an in-memory set *)
        let add_sequences store seqs =
          Array.iter
            (fun seq ->
              Tools.ArrayStack.push store.kinds 0;
              add_segment store { Base.Read.tag = ""; seq; qua = "" })
            seqs
        (* Walks templates in insertion order, reconstructing each; the index is the template's, the one
            a filter is aligned to *)
        let iter_templates f store =
          let seg = ref 0 in
          Tools.ArrayStack.riteri
            (fun t_i kind ->
              if kind = 0 then begin
                let read = get_segment store !seg in
                incr seg;
                f t_i (SingleEndRead read)
              end else begin
                let read1 = get_segment store !seg in
                let read2 = get_segment store (!seg + 1) in
                seg := !seg + 2;
                f t_i (PairedEndRead (read1, read2))
              end)
            store.kinds
        let length store = Tools.ArrayStack.length store.kinds
        let seq_length store = store.n_bases
        let iter f store =
          iter_templates
            (fun t_i -> function
              | SingleEndRead segm ->
                f (t_i, 0, segm)
              | PairedEndRead (segm1, segm2) ->
                f (t_i, 0, segm1);
                f (t_i, 1, segm2))
            store
        let add_from_file ?(linter = Sequences.Lint.dnaize ~keep_lowercase:false ~keep_dashes:false)
                          ?(compression = true) ?(verbose = false) store file =
          iter_se_pe ~linter ~compression ~verbose
            (fun (_, _, read) ->
              Tools.ArrayStack.push store.kinds 0;
              add_segment store read)
            (fun (_, _, read1) (_, _, read2) ->
              Tools.ArrayStack.push store.kinds 1;
              add_segment store read1;
              add_segment store read2)
            file;
          if verbose then
            Printf.eprintf "(%s): %d reads in store so far (total length %d)\n%!"
              __FUNCTION__ (length store) (seq_length store)
        let raise_invalid_filter_length __FUNCTION__ num_reads len =
          Exception.raise __FUNCTION__ Algorithm
            (Printf.sprintf
              "Filter length must be zero or the same as the number of reads, %d (found %d)" num_reads len)
        let to_fast ?(verbose = false) store filter prefix =
          let len = length store and f_len = Bigarray.Array1.dim filter in
          (* The filter can be empty *)
          if f_len <> len && f_len <> 0 then
            raise_invalid_filter_length __FUNCTION__ len f_len;
          let print_fastq_record_filtered classification output read =
            Printf.fprintf output "@%d__%s\n%s\n+\n%s\n" classification read.Base.Read.tag read.seq read.qua
          and print_fastq_record output read =
            Printf.fprintf output "@%s\n%s\n+\n%s\n" read.Base.Read.tag read.seq read.qua
          and output0 = open_out (prefix ^ ".fasta")
          and output1 = open_out (prefix ^ "_SE.fastq")
          and output2 = [| open_out (prefix ^ "_PE_1.fastq"); open_out (prefix ^ "_PE_2.fastq") |] in
          if verbose then
            Printf.eprintf "(%s): Writing %d reads...%!" __FUNCTION__ len;
          iter_templates begin
            if f_len <> 0 then
              (fun i -> function
                | SingleEndRead segm ->
                  if segm.qua = "" then
                    Printf.fprintf output0 ">%d__%s\n%s\n" filter.{i} segm.tag segm.seq
                  else
                    print_fastq_record_filtered filter.{i} output1 segm
                | PairedEndRead (segm1, segm2) ->
                  print_fastq_record_filtered filter.{i} output2.(0) segm1;
                  print_fastq_record_filtered filter.{i} output2.(1) segm2)
            else
              (fun _ -> function
                | SingleEndRead segm ->
                  if segm.qua = "" then
                    Printf.fprintf output0 ">%s\n%s\n" segm.tag segm.seq
                  else
                    print_fastq_record output1 segm
                | PairedEndRead (segm1, segm2) ->
                  print_fastq_record output2.(0) segm1;
                  print_fastq_record output2.(1) segm2)
            end store;
          close_out output0;
          close_out output1;
          close_out output2.(0);
          close_out output2.(1);
          if verbose then
            Printf.eprintf " done.\n%!"
        let to_tabular ?(verbose = false) store filter path =
          let len = length store and f_len = Bigarray.Array1.dim filter in
          (* The filter can be empty *)
          if f_len <> len && f_len <> 0 then
            raise_invalid_filter_length __FUNCTION__ len f_len;
          let output = open_out path in
          if verbose then
            Printf.eprintf "(%s): Writing %d reads...%!" __FUNCTION__ len;
          iter_templates begin
            if f_len <> 0 then
              (fun i -> function
                | SingleEndRead segm ->
                  if segm.qua = "" then
                    Printf.fprintf output "%d__%s\t%s\n" filter.{i} segm.tag segm.seq
                  else
                    Printf.fprintf output "%d__%s\t%s\t%s\n" filter.{i} segm.tag segm.seq segm.qua
                | PairedEndRead (segm1, segm2) ->
                  Printf.fprintf output "%d__%s\t%s\t%s\t%d__%s\t%s\t%s\n"
                    filter.{i} segm1.tag segm1.seq segm1.qua filter.{i} segm2.tag segm2.seq segm2.qua)
            else
              (fun _ -> function
                | SingleEndRead segm ->
                  if segm.qua = "" then
                    Printf.fprintf output "%s\t%s\n" segm.tag segm.seq
                  else
                    Printf.fprintf output "%s\t%s\t%s\n" segm.tag segm.seq segm.qua
                | PairedEndRead (segm1, segm2) ->
                  Printf.fprintf output "%s\t%s\t%s\t%s\t%s\t%s\n"
                    segm1.tag segm1.seq segm1.qua segm2.tag segm2.seq segm2.qua)
            end store;
          close_out output;
          if verbose then
            Printf.eprintf " done.\n%!"
      end
  end

(* The GEM mapper's own MAP format, what gem3-mapper writes with -F MAP: one record per read, its
    tag, sequence, optionally qualities, the counts of its placements by number of errors, and then
    the placements themselves -- every one of them, on the read's own line, which is what SAM cannot
    say without a workaround. A placement is contig:strand:position:GIGAR, the GIGAR being GEM's
    own alignment string, and multimaps are comma-separated.
   The reader streams: it holds one field or one placement at a time and never a line, so a read
    landing on a repeat, whose line lists every copy, costs no more memory than any other *)
module Gem:
  sig
    module Gigar:
      sig
        type atom_t =
          | Match of int
          | Mismatch of char (* The reference base *)
          | Trim of int
          | Deletion of int (* '>n+': reference bases the read lacks *)
          | Insertion of int (* '>n-': read bases the reference lacks *)
          | Splice of int (* Reference bases skipped over *)
        (* The reference intervals, as (start, length) pairs in the same 1-based coordinate, that an
            alignment starting at the given position covers. Matches, mismatches and deletions
            consume reference; trims and insertions do not; a splice skips reference and starts a
            new interval *)
        val covered: int -> atom_t list -> (int * int) list
      end
    (* One end of a read as the record carries it: the read itself, or one mate of a pair, with
        its qualities when the mapper was fed FASTQ *)
    type read_t = {
      tag: string;
      sequence: string;
      qualities: string option
    }
    (* One placement of a read *)
    type match_t = {
      contig: string;
      forward: bool;
      position: int; (* 1-based, on the contig *)
      gigar: Gigar.atom_t list
    }
    (* Applies the function to every placement of every read, with the end of the read the
        placement is of and the number of the read's placements the iteration delivers, so that a
        read can be weighed among them. The records carry a qualities column when the mapper was
        fed FASTQ, which the caller must say, as a qualities string can look like anything. With
        strata given, only the placements in the first that many non-empty strata of each read
        are delivered -- its best matches, a stratum being all the placements with the same number
        of errors: the mapper lists the placements in stratum order and counts them per stratum in
        the counters column, so those are the first placements listed, as many as the counters
        say. The path is only for error messages *)
    val iter:
      ?qualities:bool -> ?path:string -> ?strata:int -> (read_t -> placements:int -> match_t -> unit) ->
        in_channel -> unit
    (* The same over a string of whole records, a line each, such as a block of a larger input:
        [line] is the number of its first line in that input, for error messages *)
    val iter_string:
      ?qualities:bool -> ?path:string -> ?strata:int -> ?line:int ->
        (read_t -> placements:int -> match_t -> unit) -> string -> unit
  end
= struct
    module Gigar =
      struct
        type atom_t =
          | Match of int
          | Mismatch of char
          | Trim of int
          | Deletion of int
          | Insertion of int
          | Splice of int
        let covered position atoms =
          let res = ref [] and start = ref position and len = ref 0 in
          List.iter
            (function
              | Match n | Deletion n -> len := !len + n
              | Mismatch _ -> incr len
              | Trim _ | Insertion _ -> ()
              | Splice n ->
                if !len > 0 then
                  List.accum res (!start, !len);
                start := !start + !len + n;
                len := 0)
            atoms;
          if !len > 0 then
            List.accum res (!start, !len);
          List.rev !res
      end
    type read_t = {
      tag: string;
      sequence: string;
      qualities: string option
    }
    type match_t = {
      contig: string;
      forward: bool;
      position: int;
      gigar: Gigar.atom_t list
    }
    let atom_of_lex = function
      | Gem_Lex.Match n -> Gigar.Match n
      | Gem_Lex.Mismatch c -> Gigar.Mismatch c
      | Gem_Lex.Trim n -> Gigar.Trim n
      | Gem_Lex.Deletion n -> Gigar.Deletion n
      | Gem_Lex.Insertion n -> Gigar.Insertion n
      | Gem_Lex.Splice n -> Gigar.Splice n
    (* The counters column: how many placements the read has at each number of errors, from none
        up, ':'-separated. A '+' marks the last stratum the mapper searched completely and separates
        just the same, and 'AxB' stands for the count A repeated B times *)
    let counters_of_string s =
      let res = ref [] in
      List.iter
        (fun token ->
          match String.index_opt token 'x' with
          | None -> List.accum res (int_of_string token)
          | Some i ->
            let count = int_of_string (String.sub token 0 i)
            and times = int_of_string (String.sub token (i + 1) (String.length token - i - 1)) in
            for _ = 1 to times do
              List.accum res count
            done)
        (String.split_on_char ':' (String.map (function '+' -> ':' | c -> c) s));
      List.rev !res
    (* How many placements the first strata non-empty strata hold *)
    let kept_in strata counters =
      let res = ref 0 and left = ref strata in
      List.iter
        (fun n ->
          if n > 0 && !left > 0 then begin
            res := !res + n;
            decr left
          end)
        counters;
      !res
    (* What an alignment string is followed by *)
    type follows_t =
      | Mate (* The read's other mate, of the same placement *)
      | Placement (* The read's next placement *)
      | Done
    let iter_lexbuf ?(qualities = false) ?(path = "-") ?strata f lexbuf =
      let malformed comment =
        Exception.raise_malformed __FUNCTION__ lexbuf.Lexing.lex_curr_p.Lexing.pos_lnum "GEM MAP" path
          ~comment in
      (* One or three colons introduce a score, which is skipped and what follows it classified in
          turn; two colons say the other mate follows, a comma the next placement *)
      let rec after = function
        | Gem_Lex.Colons 2 -> Mate
        | Gem_Lex.Comma -> Placement
        | Gem_Lex.Colons (1 | 3) ->
          Gem_Lex.score lexbuf;
          begin match Gem_Lex.gigar lexbuf with
          | Gem_Lex.Sep sep -> after sep
          | Gem_Lex.Atom _ -> malformed "expected a separator after a score"
          end
        | Gem_Lex.Colons _ -> malformed "unexpected run of colons after an alignment string"
        | Gem_Lex.Eol | Gem_Lex.Eof -> Done in
      let rec records () =
        match Gem_Lex.tag lexbuf with
        | None -> ()
        | Some tag ->
          let sequence = Gem_Lex.field lexbuf in
          let quals =
            if qualities then begin
              let quals = Gem_Lex.field lexbuf in
              if String.length quals <> String.length sequence then
                malformed "the qualities and the read differ in length -- is the input without qualities?";
              Some quals
            end else
              None in
          (* The ends of the read: one, or the two mates of a pair, which the record joins with a
              space in the read and in the qualities alike *)
          let ends =
            let sequences = String.split_on_char ' ' sequence in
            let qualities =
              match quals with
              | None -> List.map (fun _ -> None) sequences
              | Some quals -> String.split_on_char ' ' quals |> List.map Option.some in
            if List.length qualities <> List.length sequences then
              malformed "the qualities and the read differ in their mates";
            List.map2 (fun sequence qualities -> { tag; sequence; qualities }) sequences qualities
              |> Array.of_list in
          let counters = Gem_Lex.field lexbuf in
          String.iter
            (function
              | '0' .. '9' | ':' | '+' | 'x' | '!' | '-' -> ()
              | _ -> malformed "the counters column is malformed -- does the input carry qualities?")
            counters;
          begin match Gem_Lex.maps lexbuf with
          | Gem_Lex.Unmapped -> ()
          | Gem_Lex.Mapped ->
            (* The placements delivered are the first listed, as many as the counters say -- a
                placement of a pair, both mates of it, counting once *)
            let counters =
              try
                counters_of_string counters
              with Failure _ ->
                malformed "the counters column cannot be read as counts per stratum" in
            let placements =
              match strata with
              | None -> List.fold_left (+) 0 counters
              | Some strata -> kept_in strata counters in
            if placements = 0 then
              malformed "the counters announce no placement, yet the read has some";
            let seen = ref 0 in
            (* One end of a placement, the mate saying which end of the read it is *)
            let rec next mate =
              let contig = Gem_Lex.name lexbuf in
              let forward = Gem_Lex.strand lexbuf in
              let position = Gem_Lex.position lexbuf in
              let atoms = ref [] in
              let rec alignment () =
                match Gem_Lex.gigar lexbuf with
                | Gem_Lex.Atom atom ->
                  List.accum atoms (atom_of_lex atom);
                  alignment ()
                | Gem_Lex.Sep sep -> sep in
              let sep = alignment () in
              if mate >= Array.length ends then
                malformed "a placement has more ends than the read has mates";
              if !seen < placements then
                f ends.(mate) ~placements { contig; forward; position; gigar = List.rev !atoms };
              match after sep with
              | Mate -> next (mate + 1)
              | Placement ->
                incr seen;
                next 0
              | Done -> () in
            next 0
          end;
          records () in
      try
        records ()
      with Gem_Lex.Error what ->
        malformed what
    let iter ?qualities ?path ?strata f ic =
      Lexing.from_channel ic |> iter_lexbuf ?qualities ?path ?strata f
    let iter_string ?qualities ?path ?strata ?(line = 1) f s =
      let lexbuf = Lexing.from_string s in
      Lexing.set_position lexbuf { lexbuf.Lexing.lex_curr_p with Lexing.pos_lnum = line };
      iter_lexbuf ?qualities ?path ?strata f lexbuf
  end

