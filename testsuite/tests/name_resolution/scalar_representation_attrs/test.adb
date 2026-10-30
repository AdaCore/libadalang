with System;

procedure Test is
   type Count is new Integer;
   type Rec is record
      Field : Integer;
   end record;

   X : Integer := 0;
   R : Rec := (Field => 0);

   procedure Imported (Value : Count);
   pragma Import (C, Imported);

   Emax : constant Integer := Float'Emax;
   pragma Test_Statement;

   Safe_Emax : constant Count := Float'Safe_Emax;
   pragma Test_Statement;

   Machine_Size : constant Count := Count'Machine_Size;
   pragma Test_Statement;

   Wide_Width : constant Integer := Character'Wide_Width;
   pragma Test_Statement;

   Wide_Wide_Width : constant Count := Character'Wide_Wide_Width;
   pragma Test_Statement;

   Bit : constant Count := X'Bit;
   pragma Test_Statement;

   Bit_Position : constant Count := R.Field'Bit_Position;
   pragma Test_Statement;

   Atomic_Always_Lock_Free : constant Boolean :=
     Integer'Atomic_Always_Lock_Free;
   pragma Test_Statement;

   Unsigned_Base_Range : constant Boolean := Integer'Unsigned_Base_Range;
   pragma Test_Statement;

   Pool_Address : constant System.Address := X'Pool_Address;
   pragma Test_Statement;
begin
   Imported (Count'Null_Parameter);
   pragma Test_Statement;
end Test;
