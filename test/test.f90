Program test
!
  Use kind_parameters_mod
  Use d_data_mod
!
  Use command_line_argument_data_mod
  Use statistical_math_data_mod
  Use coeff_data_mod
  Use mcnp_data_mod
!
  Implicit None
!
  Integer(KIND=ikind)                               :: ind, bc, energy, gender, organ, particle, LU
  Real(KIND=rkind)                                  :: mr1, sr1, mr2, sr2
  Real(KIND=rkind),              Dimension(2,3)     :: expt_1, expt_2
  Real(KIND=rkind), Allocatable, Dimension(:,:)     :: A2M, A2S, B2M, B2S
  Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: A4M, A4S, B4M, B4S, C4M, C4S, D4M, D4S, Mean, Std
  Character(LEN=1024)                               :: DIR, FILE, cp
  Logical                                           :: debug = .true., Success, Error
!
  Type ( Statistical_Math_Data_4 )                  :: C, D
  Type ( Statistical_Math_Data_3 )                  :: T, Y
  Type ( Statistical_Math_Data_2 )                  :: B
  Type ( Statistical_Math_Data_1 )                  :: S, X
!
  Type ( Command_Line_Argument_Data )               :: CLAD
  Type ( Coeff_Data )                               :: CD
  Type ( MCNP_Data )                                :: MD
  Type ( D_Data )                                   :: DD
!
! GCR expected data
!
  expt_1 (1,1)  = 0.0_rkind
  expt_1 (2,1)  = 0.0_rkind
  expt_2 (1,1)  = 3.564643390000000E-006_rkind
  expt_2 (2,1)  = 3.736870315245512E-006_rkind
!
! SPE expected data
!
  expt_1 (1,2)  = 0.0_rkind
  expt_1 (2,2)  = 0.0_rkind
  expt_2 (1,2)  = 4.44744881_rkind
  expt_2 (2,2)  = 3.45686275826072_rkind
!
! GCR00 expected data
!
  expt_1 (1,3)  = 0.0_rkind
  expt_1 (2,3)  = 0.0_rkind
  expt_2 (1,3)  = 3.564643390000000E-006_rkind
  expt_2 (2,3)  = 3.736870315245512E-006_rkind
!
! Get coeff directory
!
  Error = CLAD%Command_Line_Argument ( 1, DIR )
!
! Get MCTAL file
!
  Error = CLAD%Command_Line_Argument ( 2, FILE )
  ind = index ( trim(FILE), '.m' )
  bc = 0_ikind
  If ( FILE(ind-3_ikind:ind-1_ikind) .eq. 'gcr' ) bc = 1_ikind
  If ( FILE(ind-3_ikind:ind-1_ikind) .eq. 'spe' ) bc = 2_ikind
  If ( FILE(ind-3_ikind:ind-1_ikind) .eq. 'r00' ) bc = 3_ikind
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Read Coeff Data (MeV,[pSv|pGy|pGy]*cm^2)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call CD%Get_Coeff_Data ( DIR, debug )
  C = CD%get_D()
  Call C%get_Mean ( C4M )
  Call C%get_STD  ( C4S )
!
! Tests for Get_Coeff_Data and get_D
!
  If ( Any ( absolute ( CD%get_D_Mean(), C4M ) ) ) Error Stop "Get_Coeff_Data and get_D Mean failed"
  If ( Any ( absolute ( CD%get_D_STD (), C4S ) ) ) Error Stop "Get_Coeff_Data and get_D STD failed"
!
  If ( debug ) Then
     Open ( newunit=LU, file='CD_D_EPOG.dat', status='replace' )
     Do gender = 1, CD%get_Number_Genders()
        Do organ = 1, CD%get_Number_Organs()
           Write (LU,1)
           Do particle = 1, CD%get_Number_Particles()
              Do energy = 1, CD%get_Number_Energies(particle)
                 Write (LU,2) CD%get_Gender_Name(gender), CD%get_Organ_Name(organ,gender), CD%get_Particle_Name(particle), CD%get_Energy(energy,particle),                                                           &
                                     CD%get_D_Mean(energy,particle,organ,gender), C4M(energy,particle,organ,gender),                 CD%get_D_STD(energy,particle,organ,gender), C4S(energy,particle,organ,gender),  &
                      .not. absolute(CD%get_D_Mean(energy,particle,organ,gender), C4M(energy,particle,organ,gender)), .not. absolute(CD%get_D_STD(energy,particle,organ,gender), C4S(energy,particle,organ,gender))
              End Do
              T = CD%get_D_Reduce_E()
              Call T%get_mean(particle,organ,gender,mr1)
              Call T%get_std (particle,organ,gender,sr1)
              Y = C%Sum_Reduce_43(.true.,.false.,.false.,.false.)
              Call Y%get_mean(particle,organ,gender,mr2)
              Call Y%get_std (particle,organ,gender,sr2)
              Write (LU,3) CD%get_Gender_Name(gender), CD%get_Organ_Name(organ,gender), CD%get_Particle_Name(particle), 'Total', mr1, mr2, sr1, sr2
           End Do
           Write (LU,*)
        End Do
        Write (LU,*)
     End Do
     Close ( unit=LU )
  End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Read MCTAL file (MeV,particles/cm^2)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call MD%Get_MCNP_Data ( FILE, CD, 0_ikind, debug )
  B = MD%get_Flux(CD)
  Call B%get_Mean ( B2M )
  Call B%get_STD  ( B2S )
!
! Tests for Get_MCNP_Data and get_Flux
!
  If ( Any ( absolute ( MD%get_Flux_Mean(), B2M ) ) ) Error Stop "Get_MCNP_Data and get_Flux Mean failed"
  If ( Any ( absolute ( MD%get_Flux_STD (), B2S ) ) ) Error Stop "Get_MCNP_Data and get_Flux STD failed"
!
  If ( debug ) Then
     Open ( newunit=LU, file='MD_Flux_EP.dat', status='replace' )
     Do particle = 1, MD%get_Number_Particles()
        Write (LU,7)
        Do energy = 1, MD%get_Number_Energies(particle)
           Write (LU,8) MD%get_ZAID(particle), MD%get_Energy(energy,particle),                                                                                    &
                               MD%get_Flux_mean(energy,particle), B2M(energy,particle),                 MD%get_Flux_std (energy,particle), B2S(energy,particle),  &
                .not. absolute(MD%get_Flux_mean(energy,particle), B2M(energy,particle)), .not. absolute(MD%get_Flux_std (energy,particle), B2S(energy,particle))
        End Do
        S = MD%get_Flux_Reduce_Energy()
        Call S%get_mean(particle,mr1)
        Call S%get_std (particle,sr1)
        X = B%Sum_Reduce_21(.true.,.false.)
        Call X%get_mean(particle,mr2)
        Call X%get_std (particle,sr2)
        Write (LU,9) MD%get_ZAID(particle), 'Total', mr1, mr2, sr1, sr2
     End Do
     Close ( unit=LU )
  End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Test dimensional values
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( bc .eq. 2_ikind ) Then
     If ( MD%get_Number_Particles() .ne. 6                         ) Error Stop "Coefficients and MCNP number of particles are not equal"
  Else
     If ( MD%get_Number_Particles() .ne. CD%get_Number_Particles() ) Error Stop "Coefficients and MCNP number of particles are not equal"
  End If
  Do particle = 1, MD%get_Number_Particles()
     Write ( cp, '(i7)' ) particle
     If ( MD%get_Number_Energies(particle) .ne. CD%get_Number_Energies(particle) ) Error Stop "Coefficients and MCNP number of energies are not equal for particle " // trim(cp) // ' or ' // CD%get_Particle_Name(particle)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Generate Dose data (pGy)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Success = DD%Generate_Data ( DIR, FILE, 0_ikind, debug )
  If ( .not. Success ) Error Stop "DD%Generate_Data failed"
  D = CD%get_D() * MD%get_Flux(CD)
  Call D%get_Mean ( D4M )
  Call D%get_STD  ( D4S )
!
! Tests for Get_Coeff_Data and get_D
!
  If ( Any ( absolute ( DD%get_Mean(), D4M ) ) ) Error Stop "Generate_Data and get_D*get_Flux Mean failed"
  If ( Any ( absolute ( DD%get_STD (), D4S ) ) ) Error Stop "Generate_Data and get_D*get_Flux STD failed"
!
  If ( debug ) Then
     Open ( newunit=LU, file='DD_D_EPOG.dat', status='replace' )
     Do gender = 1, CD%get_Number_Genders()
        Do organ = 1, CD%get_Number_Organs()
           Write (LU,4)
           Do particle = 1, MD%get_Number_Particles()
              Do energy = 1, CD%get_Number_Energies(particle)
                 Write (LU,2) CD%get_Gender_Name(gender), CD%get_Organ_Name(organ,gender), CD%get_Particle_Name(particle), MD%get_Energy(energy,particle),                                                        &
                                     DD%get_Mean(energy,particle,organ,gender), D4M(energy,particle,organ,gender),                 DD%get_STD (energy,particle,organ,gender), D4S(energy,particle,organ,gender),  &
                      .not. absolute(DD%get_Mean(energy,particle,organ,gender), D4M(energy,particle,organ,gender)), .not. absolute(DD%get_STD (energy,particle,organ,gender), D4S(energy,particle,organ,gender))
              End Do
              T = DD%get_Reduce_Energy ()
              Call T%get_mean(particle,organ,gender,mr1)
              Call T%get_std (particle,organ,gender,sr1)
              Y = D%Sum_Reduce_43(.true.,.false.,.false.,.false.)
              Call Y%get_mean(particle,organ,gender,mr2)
              Call Y%get_std (particle,organ,gender,sr2)
              Write (LU,3) CD%get_Gender_Name(gender), CD%get_Organ_Name(organ,gender), CD%get_Particle_Name(particle), 'Total', mr1, sr1, mr2, sr2
           End Do
           Write (LU,*)
        End Do
        Write (LU,*)
     End Do
     Close ( unit=LU )
  End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Test dimensional values
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( DD%get_Number_Energies()  .ne. Size ( D4M, dim=1 ) ) Error Stop "DD number of energies are not equal to test value"
!  If ( bc .eq. 2_ikind ) Then
!     If ( DD%get_Number_Particles() .ne. 6                         ) Error Stop "DD number of particles are not equal to test value"
!  Else
  If ( DD%get_Number_Particles() .ne. Size ( D4M, dim=2 ) ) Error Stop "DD number of particles are not equal to test value"
!  End If
  If ( DD%get_Number_Organs()    .ne. Size ( D4M, dim=3 ) ) Error Stop "DD number of energies are not equal to test value"
  If ( DD%get_Number_Genders()   .ne. Size ( D4M, dim=4 ) ) Error Stop "DD number of energies are not equal to test value"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Single value tests in DD%D
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( absolute ( DD%get_Mean(1,1,1,1), expt_1(1,bc) ) ) Error Stop "D_mean(1,1,1,1) failed"
  If ( absolute ( DD%get_STD (1,1,1,1), expt_1(2,bc) ) ) Error Stop "D_std (1,1,1,1) failed"
!
  If ( absolute ( DD%get_Mean(6,1,1,1), expt_2(1,bc) ) ) Error Stop "D_mean(6,1,1,1) failed"
  If ( absolute ( DD%get_STD (6,1,1,1), expt_2(2,bc) ) ) Error Stop "D_std (6,1,1,1) failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate DD%D by hand
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Get the MCNP fluxes EP
!
  A2M = MD%get_Flux_Mean()
  A2S = MD%get_Flux_STD ()
!
! Tests for A2M/S to B2M/S
!
  If ( Any ( absolute ( B2M, A2M ) ) ) Error Stop "B2M to A2M failed"
  If ( Any ( absolute ( B2S, A2S ) ) ) Error Stop "B2S to A2S failed"
!
! Get the Sato Coeffs
!
  B4M = CD%get_D_Mean()
  B4S = CD%get_D_STD ()
!
! Tests for C4M/S to B4M/S
!
  If ( Any ( absolute ( C4M, B4M ) ) ) Error Stop "C4M to B4M failed"
  If ( Any ( absolute ( C4S, B4S ) ) ) Error Stop "C4S to B4S failed"
!
! Convert the 2D A2M/S arrays to 4D A4M/S arrays
!
  Allocate ( A4M ( Size(A2M,dim=1), Size(A2M,dim=2), CD%get_Number_Organs(), CD%get_Number_Genders() ) )
  Allocate ( A4S ( Size(A2S,dim=1), Size(A2S,dim=2), CD%get_Number_Organs(), CD%get_Number_Genders() ) )
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        A4M(:,:,organ,gender) = A2M(:,:)
        A4S(:,:,organ,gender) = A2S(:,:)
     End Do
  End Do
!
! Do the statistical_math_4 calculations
!
  Mean = B4M * A4M
  Where ( A4M .ne. 0.0_rkind  .and.  B4M .ne. 0.0_rkind )
     Std = Mean * SQRT ( (A4S/A4M)**2 + (B4S/B4M)**2 )
  Else Where
     Std = 0.0_rkind
  End Where
!
! Tests for calcualted D
!
  If ( Any ( absolute ( DD%get_Mean(), Mean ) ) ) Error Stop "Calculated D_mean failed"
  If ( Any ( absolute ( DD%get_STD (), Std  ) ) ) Error Stop "Calculated D_std failed"
!
  If ( debug ) Then
     Open ( newunit=LU, file='Compare_EPOG.dat', status='replace' )
     Do gender = 1, CD%get_Number_Genders()
        Do organ = 1, CD%get_Number_Organs()
           Write (LU,5)
           Do particle = 1, MD%get_Number_Particles()
              Do energy = 1, CD%get_Number_Energies(particle)
                 Write (LU,2) CD%get_Gender_Name(gender), CD%get_Organ_Name(organ,gender), CD%get_Particle_Name(particle), MD%get_Energy(energy,particle),                                                         &
                                     Mean(energy,particle,organ,gender), DD%get_Mean(energy,particle,organ,gender),                 Std(energy,particle,organ,gender), DD%get_STD (energy,particle,organ,gender),  &
                      .not. absolute(Mean(energy,particle,organ,gender), DD%get_Mean(energy,particle,organ,gender)), .not. absolute(Std(energy,particle,organ,gender), DD%get_STD (energy,particle,organ,gender))
              End Do
              Write (LU,*)
           End Do
           Write (LU,*)
        End Do
        Write (LU,*)
     End Do
     Close ( unit=LU )
  End If
!
! Everything passed
!
  Print *, 'Test passed.'
!
!           123456 12345678901234567890 1234 12345678901234 12345678901234 12345678901234 12345678901234 12345678901234 1 1
1 Format ( 'Gender Sato Organ Name      Part Energy          Coefficient M  get_D Coeff M  Coefficient S  get_D Coeff S Compare' )
4 Format ( 'Gender Sato Organ Name      Part Energy             D Mean      get_D*get_F M    D Std Dev    get_D*get_F S Compare' )
5 Format ( 'Gender Sato Organ Name      Part Energy         Cal D mean        D mean       Cal D Std Dev     D Std Dev  Compare' )
2 Format ( a6, 1x, a20, 1x,          a4, 1x, 1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   L1, 1x, L1 )
3 Format ( a6, 1x, a20, 1x,          a4, 1x, a14,     1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7                   )
!           12345 12345678901234 12345678901234 12345678901234 12345678901234 12345678901234 1 1
7 Format ( 'Part   Energy         Flux Mean     get_Flux Mean   Flux Std Dev   get_Flux STD  Compare' )
8 Format ( i5, 1x, 1pe14.7, 1x,  1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7,       L1, 1x, L1 )
9 Format ( i5, 1x, a14,     1x,  1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7                   )
!
Contains
!
  elemental function absolute ( val, expect ) result ( failed )
!
    implicit none
!
    real(KIND=rkind), Intent(in) :: val, expect
    logical                      :: failed
    real(KIND=rkind)             :: re, tol
!
    tol = 1.0e-7
!
    if ( expect .ne. 0.0_rkind ) Then
       re = abs(val-expect)/expect
    else
       re = abs(val-expect)
    end if
!
    if ( re .le. tol ) then
       failed = .false.
    else
       failed = .true.
    end If
!
 end function absolute
!
End Program test
