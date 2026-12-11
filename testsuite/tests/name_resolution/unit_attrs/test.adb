with Ada.Streams;

procedure Test (Value : Integer) is
   Package_Elaborated : constant Boolean := Ada.Streams'Elaborated;
   pragma Test_Statement;

   --  A library subprogram prefix must not be resolved as a call
   Procedure_Elaborated : constant Boolean := Test'Elaborated;
   pragma Test_Statement;

   Partition_ID : constant Integer := Test'Partition_ID;
   pragma Test_Statement;
begin
   null;
end Test;
