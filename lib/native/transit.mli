module Json : sig
  include Transit_core.Backend with type edn = Melange_edn_native.any

  type writer
  (** Stateful native writer. A writer owns the Transit string cache for one
      output document and is not thread-safe. *)

  val make_writer : ?mode:mode -> unit -> writer

  val write_fragment : writer -> Buffer.t -> value -> unit
  (** Write one value without adding a root quote wrapper or document
      delimiters. Callers own the surrounding JSON structure. Use one writer
      across all fragments of a document so cache references stay valid. *)
end
