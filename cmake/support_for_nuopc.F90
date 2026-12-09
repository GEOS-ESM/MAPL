! Everything from ESMF that the NUOPC bridge (nuopc/) uses at compile time.
program main
   use ESMF
   use NUOPC, only: NUOPC_CompDerive, NUOPC_CompSpecialize, NUOPC_CompGet
   use NUOPC, only: NUOPC_CompAttributeSet, NUOPC_GetStateMemberLists
   use NUOPC, only: NUOPC_SetTimestamp, NUOPC_IsAtTime
   use NUOPC, only: NUOPC_Advertise, NUOPC_Realize
   use NUOPC_Model, only: NUOPC_ModelGet
   use NUOPC_Model, only: label_Advertise, label_ModifyAdvertised
   use NUOPC_Model, only: label_RealizeProvided, label_SetClock
   use NUOPC_Model, only: label_DataInitialize, label_CheckImport
   use NUOPC_Model, only: label_Advance, label_Finalize
   implicit none
end program main
