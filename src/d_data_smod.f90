Submodule ( d_data_mod ) d_data_smod
!
  Implicit None
!
Contains
!
  Module Procedure Generate_Data
     Use coeff_data_mod
     Use mcnp_data_mod
     Type ( Coeff_Data ) :: CD
     Type ( MCNP_Data )  :: MD
     Success = .false.
     Call CD%Get_Coeff_Data ( DIR,                 debug )
     Call MD%Get_MCNP_Data  ( FILE, CD, Tally_Num, debug )
     DD%D = CD%get_D() * MD%get_Flux(CD)
     DD%D_set = .true.
     Success = DD%D_set
  End Procedure Generate_Data
!
  Module Procedure get_Mean_element
     If ( DD%D_set ) Then
        Call DD%D%get_Mean(energy,particle,organ,gender,val)
     Else
        Write ( *, '(a)' ) 'get_Mean_element: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Mean_element - Abort!"
     End If
  End Procedure get_Mean_element
!
  Module Procedure get_STD_element
     If ( DD%D_set ) Then
        Call DD%D%get_STD (energy,particle,organ,gender,val)
     Else
        Write ( *, '(a)' ) 'get_STD_element: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_STD_element - Abort!"
     End If
  End Procedure get_STD_element
!
  Module Procedure get_Mean_array
     If ( DD%D_set ) Then
        Call DD%D%get_Mean(val)
     Else
        Write ( *, '(a)' ) 'get_Mean_array: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Mean_array - Abort!"
     End If
  End Procedure get_Mean_array
!
  Module Procedure get_STD_array
     If ( DD%D_set ) Then
        Call DD%D%get_STD (val)
     Else
        Write ( *, '(a)' ) 'get_STD_array: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_STD_array - Abort!"
     End If
  End Procedure get_STD_array
!
  Module Procedure get_Reduce_Energy
     If ( DD%D_set ) Then
        val = DD%D%Sum_Reduce_43 ( .true.,  .false., .false., .false. )
     Else
        Write ( *, '(a)' ) 'get_Reduce_Energy: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Reduce_Energy - Abort!"
     End If
  End Procedure get_Reduce_Energy
!
  Module Procedure get_Reduce_Particle
     If ( DD%D_set ) Then
        val = DD%D%Sum_Reduce_43 ( .false., .true.,  .false., .false. )
     Else
        Write ( *, '(a)' ) 'get_Reduce_Particle: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Reduce_Particle - Abort!"
     End If
  End Procedure get_Reduce_Particle
!
  Module Procedure get_Reduce_Organ
     If ( DD%D_set ) Then
        val = DD%D%Sum_Reduce_43 ( .false., .false., .true.,  .false. )
     Else
        Write ( *, '(a)' ) 'get_Reduce_Organ: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Reduce_Organ - Abort!"
     End If
  End Procedure get_Reduce_Organ
!
  Module Procedure get_Reduce_Gender
     If ( DD%D_set ) Then
        val = DD%D%Sum_Reduce_43 ( .false., .false., .false., .true.  )
     Else
        Write ( *, '(a)' ) 'get_Reduce_Gender: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Reduce_Gender - Abort!"
     End If
  End Procedure get_Reduce_Gender
!
  Module Procedure get_Reduce_EP
     If ( DD%D_set ) Then
        val = DD%D%Sum_Reduce_42 ( .true.,  .true.,  .false., .false. )
     Else
        Write ( *, '(a)' ) 'get_Reduce_EP: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Reduce_EP - Abort!"
     End If
  End Procedure get_Reduce_EP
!
  Module Procedure get_Reduce_EPO
     If ( DD%D_set ) Then
        val = DD%D%Sum_Reduce_41 ( .true.,  .true.,  .true.,  .false. )
     Else
        Write ( *, '(a)' ) 'get_Reduce_EPO: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Reduce_EPO - Abort!"
     End If
  End Procedure get_Reduce_EPO
!
  Module Procedure get_Number_Energies
     Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: val
     If ( DD%D_set ) Then
        val = DD%get_Mean()
        num = Size ( val, dim=1 )
     Else
        Write ( *, '(a)' ) 'get_Number_Energies: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Number_Energies - Abort!"
     End If
  End Procedure get_Number_Energies
!
  Module Procedure get_Number_Particles
     Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: val
     If ( DD%D_set ) Then
        val = DD%get_Mean()
        num = Size ( val, dim=2 )
     Else
        Write ( *, '(a)' ) 'get_Number_Particles: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Number_Particles - Abort!"
     End If
  End Procedure get_Number_Particles
!
  Module Procedure get_Number_Organs
     Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: val
     If ( DD%D_set ) Then
        val = DD%get_Mean()
        num = Size ( val, dim=3 )
     Else
        Write ( *, '(a)' ) 'get_Number_Organs: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Number_Organs - Abort!"
     End If
  End Procedure get_Number_Organs
!
  Module Procedure get_Number_Genders
     Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: val
     If ( DD%D_set ) Then
        val = DD%get_Mean()
        num = Size ( val, dim=4 )
     Else
        Write ( *, '(a)' ) 'get_Number_Genders: DD%D has not be set, Please call Generate_Data() first'
        Error Stop "get_Number_Genders - Abort!"
     End If
  End Procedure get_Number_Genders
!
End Submodule d_data_smod
