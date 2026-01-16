# Description

This project reads in output from MCNP6 (mctal file format in flux = particles/cm^2/MeV - F4 tallies) and the Sato Coefficients for Dose (pGy/flux) with a mean and a standard deviation value for each energy, particle, organ, and gender.  There are sum reduce functions over energy, particle, organ, and gender along with these combinations: energy/particle and energy/particle/organ.  There are accessors that get the dimension numbers for each dimension.

# Objects Created

Objects created
- D_Data

Public functions
- Generate_Data ( DIR, FILE, Tally_Num, debug )
   * DIR      - char(len=*): the directory where the sato coefficient data exists
   * FILE     - char(len=*): the MCTAL file name
   * Tally_Num - ikind: The starting tally number for the tallies of interest in the MCTAL file
   * debug     - logical: debug output flag
   * Results   - logical: .true. if sucessful, .false. if not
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
- get_Number_Energies ( )
   * Results - ikind: The number of energies in that dimension
- get_Number_Particles ( )
   * Results - ikind: The number of particles in that dimension
- get_Number_Organs ( )
   * Results - ikind: The number of Organs in that dimension
- get_Number_Genders ( )
   * Results - ikind: The number of Genders in that dimension

Public subroutines
- none

Public data
- none

# Use

```fortran
Use kind_parameters_mod
Use d_data_mod
!
Integer(KIND=ikind) :: energy, particle, organ, gender, tally_num
Real(KIND=rkind)    :: mean, std
Character(LEN=1024) :: DIR, FILE
Logical             :: Success, debug = .false.
!
Type ( D_Data )     :: DD
!
! Get the directory name of where the spreadsheets (csv) for each isotope is (Sato data)
! Get MCNP mctal file name ( FILE )
! Get the base tally number to get data from ( 0 means tally numbers < 1000, 1000 means tally numbers between 1000 and 2000, etc )
!
Success = DD%Generate_D_Data ( DIR, FILE. tally_num, debug )
!
If ( Success ) Then
!
   energy   = DD%get_Number_Energies  ()
   particle = DD%get_Number_Particles ()
   organ    = DD%get_Number_Organs    ()
   gender   = DD%get_Number_Genders   ()
!
   mean = DD%get_Mean ( energy, particle, organ, gender )
   std  = DD%get_STD  ( energy, particle, organ, gender )
!
End If
```

# Called Objects

- kind_parameters_mod
- coeff_data_mod
- mcnp_data_mod
- statistical_math_data_mod

# Testing

- Two GCR and one SPE data sets are used for testing.  Intermediate output files are created for specific values.  No other testing is used.

# Left to do

- none