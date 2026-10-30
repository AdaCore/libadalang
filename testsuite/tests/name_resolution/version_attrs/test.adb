with Ada.Streams;

procedure Test is
   function Fun (X : Integer) return Integer is (X);
   procedure Proc (X : Integer) is null;

   Compiler_Version : constant String := Standard'Compiler_Version;
   pragma Test_Statement;

   Package_Version : constant String := Ada.Streams'Version;
   pragma Test_Statement;

   Package_Body_Version : constant String := Ada.Streams'Body_Version;
   pragma Test_Statement;

   --  Subprogram prefixes denote entities even when they require parameters
   Function_Version : constant String := Fun'Version;
   pragma Test_Statement;

   Procedure_Body_Version : constant String := Proc'Body_Version;
   pragma Test_Statement;
begin
   null;
end Test;
