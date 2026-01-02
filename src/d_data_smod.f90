Submodule ( d_data_mod ) d_data_smod
!
  Implicit None
!
Contains
!
  Module Procedure Generate_Data
    DD%D = CD%get_D() * MD%get_Flux(CD)
  End Procedure Generate_Data
!
  Module Procedure get_Mean_element
     Call DD%D%get_Mean(energy,particle,organ,gender,val)
  End Procedure get_Mean_element
!
  Module Procedure get_STD_element
     Call DD%D%get_STD (energy,particle,organ,gender,val)
  End Procedure get_STD_element
!
  Module Procedure get_Mean_array
     Call DD%D%get_Mean(val)
  End Procedure get_Mean_array
!
  Module Procedure get_STD_array
     Call DD%D%get_STD (val)
  End Procedure get_STD_array
!
  Module Procedure get_Reduce_Energy
     val = DD%D%Sum_Reduce_43 ( .true.,  .false., .false., .false. )
  End Procedure get_Reduce_Energy
!
  Module Procedure get_Reduce_Particle
     val = DD%D%Sum_Reduce_43 ( .false., .true.,  .false., .false. )
  End Procedure get_Reduce_Particle
!
  Module Procedure get_Reduce_Organ
     val = DD%D%Sum_Reduce_43 ( .false., .false., .true.,  .false. )
  End Procedure get_Reduce_Organ
!
  Module Procedure get_Reduce_Gender
     val = DD%D%Sum_Reduce_43 ( .false., .false., .false., .true.  )
  End Procedure get_Reduce_Gender
!
  Module Procedure get_Reduce_EP
     val = DD%D%Sum_Reduce_42 ( .true.,  .true.,  .false., .false. )
  End Procedure get_Reduce_EP
!
  Module Procedure get_Reduce_EPO
     val = DD%D%Sum_Reduce_41 ( .true.,  .true.,  .true.,  .false. )
  End Procedure get_Reduce_EPO
!
End Submodule d_data_smod
