procedure Example is
begin
   Result := First_Long_Operand
     + Second_Long_Operand * (Third_Long_Operand - Fourth_Long_Operand)
       ** Exponent;
   if (Is_Ready_For_Processing and then Has_Sufficient_Resources
       and then Is_Primary_Source)
     and then Has_Valid_Context
   then
      null;
   end if;
   if Enabled
     and then (Check_Configuration
                 (First_Parameter, Second_Parameter, Third_Parameter)
               = Expected_Configuration_Value)
   then
      null;
   end if;
end Example;
