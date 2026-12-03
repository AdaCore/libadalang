package Arrays is
   type Matrix is array (2 .. 4, 10 .. 15) of Integer;
   type Color is (Red, Green, Blue);
   type Cube is array
     (Integer range <>, Color range <>, Integer range <>) of Integer;
   subtype Bounded is Cube (5 .. 7, Green .. Blue, -4 .. -1);
   subtype Alias is Bounded;
   type Derived is new Cube (8 .. 9, Red .. Green, 20 .. 25);
   subtype Null_Cube is Cube (1 .. 2, Blue .. Green, 3 .. 4);

   Obj : Cube (5 .. 7, Green .. Blue, -4 .. -1) :=
     (others => (others => (others => 0)));
   Two : constant := 2;
   D : Integer := 2;

   --  Expected: 2
   Default_First : constant Integer := Matrix'First;
   --% node.f_default_expr.p_eval_as_int

   --  Expected: 10
   Type_First : constant Integer := Matrix'First (Two);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: 15
   Type_Last : constant Integer := Matrix'Last (2);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: 6
   Type_Length : constant Integer := Matrix'Length (2);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: -4
   Subtype_First : constant Integer := Bounded'First (Two + 1);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: -1
   Alias_Last : constant Integer := Alias'Last (3);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: 4
   Object_Length : constant Integer := Obj'Length (3);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: 1 (Green's position)
   Enum_First : constant Color := Bounded'First (2);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: 2
   Enum_Length : constant Integer := Bounded'Length (2);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: 25
   Derived_Last : constant Integer := Derived'Last (3);
   --% node.f_default_expr.p_eval_as_int

   --  Expected: 0
   Null_Length : constant Integer := Null_Cube'Length (2);
   --% node.f_default_expr.p_eval_as_int

   --  Evaluating a variable initializer does not make the dimension static
   --  Expected: Property_Error (nonstatic dimension).
   Nonstatic : constant Integer := Matrix'First (D);
   --% node.f_default_expr.p_eval_as_int

   --  Dimensions must be positive
   --  Expected: Property_Error (negative dimension).
   Negative : constant Integer := Matrix'First (-1);
   --% node.f_default_expr.p_eval_as_int

   --  An oversized dimension must produce a controlled evaluation error
   --  Expected: Property_Error (dimension exceeds integer range).
   Huge : constant Integer := Matrix'Length (2 ** 100);
   --% node.f_default_expr.p_eval_as_int
end Arrays;
