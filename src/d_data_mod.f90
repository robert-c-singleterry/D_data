Module d_data_mod
!
! Units for D - pGy
!
  Use kind_parameters_mod
  Use statistical_math_data_mod
  Use coeff_data_mod
  Use mcnp_data_mod
!
  Implicit None
!
  Private
  Public D_Data
!
  Type D_Data
!
     Private
!
     Type ( Coeff_Data ), Public      :: CD
     Type ( MCNP_Data ),  Public      :: MD
     Type ( Statistical_Math_Data_4 ) :: D
     Logical                          :: D_set = .false.
!
  Contains
!
    Procedure, Public  :: Generate_Data
!
    Procedure, Private ::             get_Mean_Element, get_Mean_array
    Generic,   Public  :: get_Mean => get_Mean_Element, get_Mean_array
    Procedure, Private ::             get_STD_Element,  get_STD_array
    Generic,   Public  :: get_STD  => get_STD_Element,  get_STD_array
!
    Procedure, Public  :: get_Reduce_Energy
    Procedure, Public  :: get_Reduce_Particle
    Procedure, Public  :: get_Reduce_Organ
    Procedure, Public  :: get_Reduce_Gender
    Procedure, Public  :: get_Reduce_EP
    Procedure, Public  :: get_Reduce_EPO
!
    Procedure, Public  :: get_Number_Energies
    Procedure, Public  :: get_Number_Particles
    Procedure, Public  :: get_Number_Organs
    Procedure, Public  :: get_Number_Genders
!
  End Type D_Data
!
  Interface
!
!****************************************************************************************************
! Generate the D data
!****************************************************************************************************
!
     Module Function Generate_Data ( DD, DIR, FILE, Tally_Num, debug ) Result ( Success )
       Implicit None
       Class ( D_Data ),    Intent(inout) :: DD
       Character(LEN=*),    Intent(in)    :: DIR, FILE
       Integer(KIND=ikind), Intent(in)    :: Tally_Num
       Logical,             Intent(in)    :: debug
       Logical                            :: Success
     End Function Generate_Data
!
!****************************************************************************************************
! Get the mean
!****************************************************************************************************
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
!****************************************************************************************************
! Get the standard deviation
!****************************************************************************************************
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
!****************************************************************************************************
! Get the reduced values
!****************************************************************************************************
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
!****************************************************************************************************
! Get the number of dimensions of D
!****************************************************************************************************
!
     Module Function get_Number_Energies ( DD ) Result ( num )
       Implicit None
       Class ( D_Data ), Intent(in) :: DD
       Integer(KIND=ikind)          :: num
     End Function get_Number_Energies
!
     Module Function get_Number_Particles ( DD ) Result ( num )
       Implicit None
       Class ( D_Data ), Intent(in) :: DD
       Integer(KIND=ikind)          :: num
     End Function get_Number_Particles
!
     Module Function get_Number_Organs ( DD ) Result ( num )
       Implicit None
       Class ( D_Data ), Intent(in) :: DD
       Integer(KIND=ikind)          :: num
     End Function get_Number_Organs
!
     Module Function get_Number_Genders ( DD ) Result ( num )
       Implicit None
       Class ( D_Data ), Intent(in) :: DD
       Integer(KIND=ikind)          :: num
     End Function get_Number_Genders
!
  End Interface
!
End Module d_data_mod
