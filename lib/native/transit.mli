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

  val write_tag : writer -> Buffer.t -> string -> unit
  (** Write a Transit tag with write-cache handling. [tag] is the same
      unprefixed tag used by the [Tagged] constructor. *)

  val write_map_key : writer -> Buffer.t -> value -> unit
  (** Write a normal-mode map key with Transit map-key caching. Use this
      instead of [write_fragment] when callers assemble map entries manually;
      value fragments cannot represent that key context. The key must be
      stringable. Compound keys belong in Transit complex-map representation,
      whose entries are ordinary value fragments. *)
end
