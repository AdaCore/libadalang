procedure Slices is
   Buffer : String (1 .. 200);
   First : Positive := 1;
   Last : Natural := 3;

   --  Use the slice bounds instead of the declared buffer bounds

   Slice_Length : Integer := Buffer (2 .. 4)'Length;
   --% node.f_default_expr.p_eval_as_int

   Null_Length : Integer := Buffer (4 .. 2)'Length;
   --% node.f_default_expr.p_eval_as_int

   Dynamic_Length : Integer := Buffer (First .. Last)'Length;
   --% node.f_default_expr.p_eval_as_int

   --  A subtype mark supplies its declared bounds
   subtype Index_Subtype is Positive range 2 .. 4;
   Subtype_Length : Integer := Buffer (Index_Subtype)'Length;
   --% node.f_default_expr.p_eval_as_int

   --  A subtype indication supplies its explicit constraint
   Subtype_Last : Integer := Buffer (Positive range 2 .. 4)'Last;
   --% node.f_default_expr.p_eval_as_int

   --  The range attribute can select a dimension of another array
   Other : array (1 .. 2, 5 .. 7) of Integer;
   Range_First : Integer := Buffer (Other'Range (2))'First;
   --% node.f_default_expr.p_eval_as_int
begin
   null;
end Slices;
