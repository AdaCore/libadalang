procedure Profiles is
   X : Integer := 12;

   function Image return String renames X'Img;
   pragma Test_Statement;

   generic
      with function Op return String;
   package Images is
      function Get return String renames Op;
   end Images;

   package Instance is new Images (X'Img);
   pragma Test_Statement;

   S : constant String := Instance.Get;
   pragma Test_Statement;

   C : constant Character := X'Img (1);
   pragma Test_Statement;

   Slice : constant String := X'Img (1 .. 2);
   pragma Test_Statement;

begin
   null;
end Profiles;
