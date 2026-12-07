return Header_Text & Current_Item_Description & Separator_Text & End_Of_Message_Text;

return not Has_Entry (First_Argument_With_A_Long_Name, Second_Argument_With_A_Long_Name);

return Settings.Active_Profile.Default_Connection_Options.Preferred_Network_Interface;

return Current_State in Waiting_For_Initial_Confirmation | Waiting_For_Final_Confirmation | Ready_To_Accept_Requests;

return Current_State not in Waiting_For_Initial_Confirmation | Waiting_For_Final_Confirmation | Timed_Out_Before_Confirmation;

return Result_Record'(First_Field => Original_Field_Value, Second_Field => Updated_Field_Value);

return Data'Length (Number_Of_Row_Dimensions_Before_Transformation + Extra_Dimensions);

return -- Use the original dimensions.
  Original_Array_With_A_Name_That_Exceeds_The_Available_Width_Of_The_Line'Length -- Row count
    (Row_Dimension);
