procedure Test is
   type Unconstrained_Arr is array (Positive range <>) of Integer;
   type Constrained_Arr is array (1 .. 128) of Integer;

   U_OK : Unconstrained_Arr (1 .. 128) := (others => 0);
   U_NOK : Unconstrained_Arr := (1 .. 128 => 0);
   C_OK : Constrained_Arr := (others => 0);

   A : constant := U_OK'Length;
   --% node.f_expr.p_is_static_expr()
   --% node.f_expr.p_eval_as_int

   B : Integer := U_NOK'Length;
   --% node.f_default_expr.p_is_static_expr()

   C : constant := C_OK'Length;
   --% node.f_expr.p_is_static_expr()
   --% node.f_expr.p_eval_as_int

   D : constant := Constrained_Arr'Length;
   --% node.f_expr.p_is_static_expr()
   --% node.f_expr.p_eval_as_int

   type Constrained_Arr_Acc is access all Constrained_Arr;

   CA_NOK : Constrained_Arr_Acc := new Constrained_Arr'(others => 0);

   E : Integer := CA_NOK'Length;
   --% node.f_default_expr.p_is_static_expr()

   First : Positive := 1;
   Last : Natural := 3;

   --  A slice is not a static expression
   Dynamic_Slice_Length : Integer := U_OK (First .. Last)'Length;
   --% node.f_default_expr.p_is_static_expr()

   --  A slice is not static, even when bounds are
   Literal_Slice_Length : Integer := U_OK (1 .. 3)'Length;
   --% node.f_default_expr.p_is_static_expr()
begin
   null;
end Test;
