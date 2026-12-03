procedure Entity_Operand is
   package P is
      type T is new Integer;
      procedure Action (Value : T) is null;
   end P;

   X : Integer := 1;
begin
   pragma Assert (Container_Checks'Enabled (X));
   pragma Test_Statement;

   pragma Assert (Container_Checks'Enabled (P.T));
   pragma Test_Statement;

   --  The subprogram is named, not called with missing actual parameters
   pragma Assert (Container_Checks'Enabled (P.Action));
   pragma Test_Statement;

   pragma Assert (Container_Checks'Enabled (P));
   pragma Test_Statement;

   --  The operand must resolve even though the check-name prefix does not
   pragma Assert (Container_Checks'Enabled (Missing_Entity));
   pragma Test_Statement (Expect_Fail => True);
end Entity_Operand;
