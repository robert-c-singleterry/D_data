# Description

This project reads in output from MCNP6 (mctal file format in flux = particles/cm^2/MeV) and the Sato Coefficients for Dose (pGy/flux) with a mean and a standard deviation value for each energy, particle, organ, and gender.  There are sum reduce functions over energy, particle, organ, and gender along withthese combinations: energy/particle and energy/particle/organ.

# Objects Created

Objects created
- D_Data

Public functions
- get_Mean ( energy, particle, organ, gender )
   * energy   - ikind: the index of the energy
   * particle - ikind: the index of the particle
   * organ    - ikind: the index of the organ
   * gender   - ikind: the index of the gender
   * Results  - rkind: the value of the dose in pGy
- get_Mean ( )
   * Results  - rkind,alloc,dimen(:,:,:,:): the values of the dose in pGy
- get_STD ( energy, particle, organ, gender )
   * energy   - ikind: the index of the energy
   * particle - ikind: the index of the particle
   * organ    - ikind: the index of the organ
   * gender   - ikind: the index of the gender
   * Results  - rkind: the value of the dose's standard deviation in pGy
- get_STD ( )
   * Results  - rkind,alloc,dimen(:,:,:,:): the values of the dose's standard deviation in pGy
- get_Reduce_Energy ( )
   * Result - (statisatical_math_data_3): the sum reduction of the doses over energies
- get_Reduce_Particle ( )
   * Result - (statisatical_math_data_3): the sum reduction of the doses over particles
- get_Reduce_Organ ( )
   * Result - (statisatical_math_data_3): the sum reduction of the doses over organs
- get_Reduce_Gender ( )
   * Result - (statisatical_math_data_3): the sum reduction of the doses over genders
- get_Reduce_EP ( )
   * Result - (statisatical_math_data_2): the sum reduction of the doses over energy and particles
- get_Reduce_EPO ( )
   * Result - (statisatical_math_data_1): the sum reduction of the doses over energy, particles, and organs

Public subroutines
- Generate_D_Data ( CD, MD )
   * CD - type(Coeff_Data): the Sato coefficient data
   * MD - type(MCNP_Data): the MCNP6 flux (F4) data

Public data
- none

# Use

```fortran
Use kind_parameters_mod
Use coeff_data_mod
Use mcnp_data_mod
Use d_data_mod
!
Integer(KIND=ikind) :: energy, particle, organ, gender
Real(KIND=rkind)    :: mean, std
Character(LEN=1024) :: DIR, FILE
Logical             :: debug = .false.
!
Type ( Coeff_Data ) :: CD
Type ( MCNP_Data )  :: MD
Type ( D_Data )     :: DD
!
! set/get file names of the mctal file and the coefficient directory
!
Call MD%Get_MCNP_Data ( FILE, 0_ikind, debug )
Call CD%Get_Coeff_Data ( DIR, debug )
Call DD%Generate_D_Data ( CD, MD )
!
energy   = 1_ikind
particle = 1_ikind
organ    = 1_ikind
gender   = 1_ikind
mean = DD%get_Mean(energy,particle,organ,gender)
std  = DD%get_STD (energy,particle,organ,gender)
```

# Called Objects

- kind_parameters_mod
- coeff_data_mod
- mcnp_data_mod
- statistical_math_data_mod

# Testing

- Two GCR and one SPE data sets are used for testing.  Intermediate output files are created for specific values.  No other testing is used.

# Left to do

1. add cla_mod to test.f90
2. creating accessors that make all indexes optional and Sum_Reduce() them if not there
