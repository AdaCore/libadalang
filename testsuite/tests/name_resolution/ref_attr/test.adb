with System;

procedure Test is
   type Count is new Integer;
   Value : Count := 1;

   First : System.Address := System.Address'Ref (Value);
   pragma Test_Statement;

   function Convert (Value : Integer) return System.Address
     renames System.Address'Ref;
   pragma Test_Statement;

   generic
      with function Op (Value : Integer) return System.Address;
   package Conversions is
      function Convert (Value : Integer) return System.Address renames Op;
   end Conversions;

   package Instance is new Conversions (System.Address'Ref);
   pragma Test_Statement;

   Third : System.Address := Instance.Convert (3);
   pragma Test_Statement;

   --  Ref takes an integer, not an address
   Bad : System.Address := System.Address'Ref (System.Null_Address);
   pragma Test_Statement (Expect_Fail => True);
begin
   null;
end Test;
