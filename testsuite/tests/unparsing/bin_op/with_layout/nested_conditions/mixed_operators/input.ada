if Has_Valid_Context
  and (Is_Ready_For_Processing and Has_Sufficient_Resources
       and (Is_Primary_Source or Is_Secondary_Source))
  and (Use_Default_Configuration xor Use_Alternate_Configuration)
then
   null;
end if;
