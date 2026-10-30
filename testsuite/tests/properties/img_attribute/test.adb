procedure Test is
   X : Integer := 12;

   --  Img references a shared parameterless function returning String
   Image : String := X'Img;
   --% attr = node.f_default_expr
   --% attr.p_is_call
   --% decl = attr.p_referenced_decl()
   --% attr.p_called_subp_spec == decl.p_subp_spec_or_null()
   --% attr.p_is_prefix_call
   --% attr.p_call_params

   --  Indexing the result does not consume function actuals
   Initial : Character := X'Img (1);
   --% node.f_default_expr.p_is_call
   --% node.f_default_expr.f_name.p_is_call
   --% node.f_default_expr.f_name.p_call_params

   --  A subprogram renaming names the function without calling it
   function Render return String renames False'Img;
   --% node.f_renames.f_renamed_object.p_is_call
   --% node.f_renames.f_renamed_object.p_referenced_decl() == decl

   generic
      with function Op return String is X'Img;
      --% node.find(lal.AttributeRef).p_is_call
   package G is
   end G;

   --  A generic subprogram actual is also a reference rather than a call
   package Instance is new G (X'Img);
   --% node.f_params[0].f_r_expr.p_is_call

   generic
      Value : String;
   package H is
   end H;

   --  A generic object actual invokes the function to obtain its value
   package Object_Instance is new H (X'Img);
   --% node.f_params[0].f_r_expr.p_is_call
begin
   null;
end Test;
