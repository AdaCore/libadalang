if Has_Valid_Context
  and then (Check_Configuration
              (First_Parameter, Second_Parameter, Third_Parameter)
            or else Use_Default_Configuration)
then
   null;
end if;
