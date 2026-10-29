procedure Named_Loop is
   type Vector is array (1 .. 3) of Integer;
   type Matrix is array (1 .. 3, 1 .. 3) of Integer;
   A : Vector := (others => 0);
   M : Matrix := (others => (others => 0));
   X : Integer := 0;
begin
   Outer : for I in A'Range loop
      pragma Loop_Invariant (X'Loop_Entry (Outer) = X);
      pragma Test_Statement;

      Inner : for J in A'Range loop
         --  The explicit name may refer to an outer loop
         pragma Assert (X'Loop_Entry (Outer) = X);
         pragma Test_Statement;

         --  A following suffix indexes the saved array value
         pragma Assert (A'Loop_Entry (Inner) (I) = A (I));
         pragma Test_Statement;

         pragma Assert (M'Loop_Entry (Outer) (I, J) = M (I, J));
         pragma Test_Statement;
      end loop Inner;

      declare
         Outer : Integer := 1;
      begin
         --  This object hides the loop name, so the suffix is an index
         pragma Assert (A'Loop_Entry (Outer) = A (Outer));
         pragma Test_Statement;
      end;
   end loop Outer;
end Named_Loop;
