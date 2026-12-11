procedure Example is
begin
if Enabled
-- Explain the nested condition
and then (Is_Ready_For_Processing and then Has_Sufficient_Resources and then Is_Primary_Source) then null; end if;
if Enabled and then -- Explain the nested condition
(Is_Ready_For_Processing and then Has_Sufficient_Resources and then Is_Primary_Source) then null; end if;
if Enabled and then (-- Explain the first check
Is_Ready_For_Processing and then Has_Sufficient_Resources and then Is_Primary_Source) then null; end if;
end Example;
