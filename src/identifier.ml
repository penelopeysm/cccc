open! Core

include
  (val String_id.make
         ~module_name:"Identifier"
         ~include_default_validation:true
         ~caller_identity:
           (Bin_prot.Shape.Uuid.of_string "01BD916A-58A5-484B-B00D-BB265CFD220D")
         ())
