Module d_data_mod
!
! Units for D - pGy
!
  Use kind_parameters_mod
  Use coeff_data_mod
  Use mcnp_data_mod
  Use statistical_math_data_mod
!
  Implicit None
!
  Private
  Public D_Data
!
  Type D_Data
     Private
     Type ( Statistical_Math_Data_4 ) :: D
  Contains
    Procedure, Public  :: Generate_Data
    Procedure, Private ::             get_Mean_Element, get_Mean_array
    Generic,   Public  :: get_Mean => get_Mean_Element, get_Mean_array
    Procedure, Private ::             get_STD_Element,  get_STD_array
    Generic,   Public  :: get_STD  => get_STD_Element,  get_STD_array
    Procedure, Public  :: get_Reduce_Energy
    Procedure, Public  :: get_Reduce_Particle
    Procedure, Public  :: get_Reduce_Organ
    Procedure, Public  :: get_Reduce_Gender
    Procedure, Public  :: get_Reduce_EP
    Procedure, Public  :: get_Reduce_EPO
  End Type D_Data
!
  Interface
!
     Module Subroutine Generate_Data ( DD, CD, MD )
       Implicit None
       Class ( D_Data ),    Intent(inout) :: DD
       Type ( Coeff_Data ), Intent(inout) :: CD
       Type ( MCNP_Data ),  Intent(inout) :: MD
     End Subroutine Generate_Data
!
     Module Function get_Mean_element ( DD, energy, particle, organ, gender ) Result ( val )
       Implicit None
       Class ( D_Data ),    Intent(in) :: DD
       Integer(KIND=ikind), Intent(in) :: energy, particle, organ, gender
       Real(KIND=rkind)                :: val
     End Function get_Mean_element
!
     Module Function get_Mean_array ( DD ) Result ( val )
       Implicit None
       Class ( D_Data ),                      Intent(in) :: DD
       Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: val
     End Function get_Mean_array
!
     Module Function get_STD_element ( DD, energy, particle, organ, gender ) Result ( val )
       Implicit None
       Class ( D_Data ),    Intent(in) :: DD
       Integer(KIND=ikind), Intent(in) :: energy, particle, organ, gender
       Real(KIND=rkind)                :: val
     End Function get_STD_element
!
     Module Function get_STD_array ( DD ) Result ( val )
       Implicit None
       Class ( D_Data ),                      Intent(in) :: DD
       Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: val
     End Function get_STD_array
!
     Module Function get_Reduce_Energy ( DD ) Result ( val )
       Implicit None
       Class ( D_Data ),     Intent(in) :: DD
       Type ( Statistical_Math_Data_3 ) :: val
     End Function get_Reduce_Energy
!
     Module Function get_Reduce_Particle ( DD ) Result ( val )
       Implicit None
       Class ( D_Data ),     Intent(in) :: DD
       Type ( Statistical_Math_Data_3 ) :: val
     End Function get_Reduce_Particle
!
     Module Function get_Reduce_Organ ( DD ) Result ( val )
       Implicit None
       Class ( D_Data ),     Intent(in) :: DD
       Type ( Statistical_Math_Data_3 ) :: val
     End Function get_Reduce_Organ
!
     Module Function get_Reduce_Gender ( DD ) Result ( val )
       Implicit None
       Class ( D_Data ),     Intent(in) :: DD
       Type ( Statistical_Math_Data_3 ) :: val
     End Function get_Reduce_Gender
!
     Module Function get_Reduce_EP ( DD ) Result ( val )
       Implicit None
       Class ( D_Data ),     Intent(in) :: DD
       Type ( Statistical_Math_Data_2 ) :: val
     End Function get_Reduce_EP
!
     Module Function get_Reduce_EPO ( DD ) Result ( val )
       Implicit None
       Class ( D_Data ),     Intent(in) :: DD
       Type ( Statistical_Math_Data_1 ) :: val
     End Function get_Reduce_EPO
!
  End Interface
!
End Module d_data_mod
