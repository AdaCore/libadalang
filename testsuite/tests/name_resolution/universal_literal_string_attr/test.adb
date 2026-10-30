procedure Test is
   Int_Number : constant := 123;
   Real_Number : constant := -1.25;

   Int_Literal : constant String := Int_Number'Universal_Literal_String;
   pragma Test_Statement;

   Real_Literal : constant String := Real_Number'Universal_Literal_String;
   pragma Test_Statement;
begin
   null;
end Test;
