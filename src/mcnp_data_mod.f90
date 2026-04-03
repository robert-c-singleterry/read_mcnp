Module mcnp_data_mod
!
!****************************************************************************************************
! Units:
!  energies - MeV
!  Flux - particles/cm^2
!****************************************************************************************************
!
  Use kind_parameters_mod
  Use statistical_math_data_mod
  Use mctal_data_mod
!
  Implicit None
!
  Private
  Public MCNP_Data
!
!****************************************************************************************************
! The MCNP_Data user type
!****************************************************************************************************
!
  Type MCNP_Data
!
     Private
!
     Integer(KIND=ikind)                              :: Number_Particles
     Integer(KIND=ikind), Allocatable, Dimension(:)   :: Number_Energies, ZAID        !                           1:CD%get_Number_Particles()
     Real(KIND=rkind),    Allocatable, Dimension(:,:) :: Energy                       ! 1:CD%get_Number_Energy(), 1:CD%get_Number_Particles()
     Type ( Statistical_Math_Data_2 )                 :: Flux                         ! 1:CD%get_Number_Energy(), 1:CD%get_Number_Particles()
     Logical                                          :: GCR
!
  Contains
!
    Procedure, Public  :: Get_MCNP_Data
!
    Procedure, Private :: Convert
    Procedure, Private :: Determine_Particle_Data
    Procedure, Private :: Determine_Heavy_Ion_Index
    Procedure, Private :: Determine_Heavy_Ion_Name
    Procedure, Private :: Ends_in_4
!
    Procedure, Public  :: get_Number_Particles
    Procedure, Public  :: get_Flux_Reduce_Particle
    Procedure, Public  :: get_Flux_Reduce_Energy
    Procedure, Public  :: get_Flux_Reduce
    Procedure, Private ::                        get_Number_Energies_element, get_Number_Energies_array
    Generic,   Public  :: get_Number_Energies => get_Number_Energies_element, get_Number_Energies_array
    Procedure, Private ::                        get_ZAID_element,            get_ZAID_array
    Generic,   Public  :: get_ZAID            => get_ZAID_element,            get_ZAID_array
    Procedure, Private ::                        get_Energy_element,          get_Energy_array
    Generic,   Public  :: get_Energy          => get_Energy_element,          get_Energy_array
    Procedure, Private ::                        get_Flux_Mean_element,       get_Flux_Mean_array
    Generic,   Public  :: get_Flux_Mean       => get_Flux_Mean_element,       get_Flux_Mean_array
    Procedure, Private ::                        get_Flux_STD_element,        get_Flux_STD_array
    Generic,   Public  :: get_Flux_STD        => get_Flux_STD_element,        get_Flux_STD_array
!
    Procedure, Public  :: get_Flux
!
  End Type MCNP_Data
!
!****************************************************************************************************
! 
!****************************************************************************************************
!
  Type Particle_Data
     Integer(KIND=ikind) :: Index, ZAID
     Character(LEN=128)  :: Name
  End Type Particle_Data
!
  Interface
!
!****************************************************************************************************
! Major routine to call
!****************************************************************************************************
!
     Module Subroutine Get_MCNP_Data ( MC, FILE, tally_bin, debug )
       Implicit None
       Class ( MCNP_Data ), Intent(out) :: MC
       Character(Len=*),    Intent(in)  :: FILE
       Integer(KIND=ikind), Intent(in)  :: tally_bin
       Logical, Optional,   Intent(in)  :: debug
     End Subroutine Get_MCNP_Data
!
!****************************************************************************************************
! Private routines
!****************************************************************************************************
!
     Module Subroutine Convert ( MC, RMD, tally_bin, debug )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Type ( MCTAL_Data ), Intent(in)    :: RMD
       Integer(KIND=ikind), Intent(in)    :: tally_bin
       Logical,             Intent(in)    :: debug
     End Subroutine Convert
!
     Module Function Determine_Particle_Data ( MC, List, ZAID ) Result ( PD )
       Implicit None
       Class ( MCNP_Data ),               Intent(inout) :: MC
       Integer(KIND=ikind), Dimension(:), Intent(in)    :: List
       Integer(KIND=ikind),               Intent(in)    :: ZAID
       Type ( Particle_Data )                           :: PD
     End Function Determine_Particle_Data
!
     Module Function Determine_Heavy_Ion_Index ( MC, ZAID ) Result ( Ion )
       Implicit None
       Class ( MCNP_Data ),               Intent(inout) :: MC
       Integer(KIND=ikind),               Intent(in)    :: ZAID
       Integer(KIND=ikind)                              :: Ion
     End Function Determine_Heavy_Ion_Index
!
     Module Function Determine_Heavy_Ion_Name ( MC, ZAID ) Result ( Ion )
       Implicit None
       Class ( MCNP_Data ),               Intent(inout) :: MC
       Integer(KIND=ikind),               Intent(in)    :: ZAID
       Character(LEN=4)                                 :: Ion
     End Function Determine_Heavy_Ion_Name
!
     Module Function Ends_in_4 ( MC, number ) Result ( T )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Integer(KIND=ikind), Intent(in)    :: number
       Logical                            :: T
     End Function Ends_in_4
!
!****************************************************************************************************
! Get index accessors
!****************************************************************************************************
!
     Module Function get_Number_Particles ( MC ) Result ( num )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Integer(KIND=ikind)                :: num
     End Function get_Number_Particles
!
     Module Function get_Number_Energies_element ( MC, indx ) Result ( num )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Integer(KIND=ikind), Intent(in)    :: indx
       Integer(KIND=ikind)                :: num
     End Function get_Number_Energies_element
!
     Module Function get_Number_Energies_array ( MC ) Result ( num )
       Implicit None
       Class ( MCNP_Data ),             Intent(inout) :: MC
       Integer(KIND=ikind), Allocatable, Dimension(:) :: num
     End Function get_Number_Energies_array
!
     Module Function get_ZAID_element ( MC, indx ) Result ( zaid )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Integer(KIND=ikind), Intent(in)    :: indx
       Integer(KIND=ikind)                :: zaid
     End Function get_ZAID_element
!
     Module Function get_ZAID_array ( MC ) Result ( zaid )
       Implicit None
       Class ( MCNP_Data ),             Intent(inout) :: MC
       Integer(KIND=ikind), Allocatable, Dimension(:) :: zaid
     End Function get_ZAID_array
!
!****************************************************************************************************
! Get energy accessors
!****************************************************************************************************
!
     Module Function get_Energy_element ( MC, E_indx, P_indx ) Result ( energy )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Integer(KIND=ikind), Intent(in)    :: E_indx, P_indx
       Real(KIND=rkind)                   :: energy
     End Function get_Energy_element
!
     Module Function get_Energy_array ( MC ) Result ( energy )
       Implicit None
       Class ( MCNP_Data ),            Intent(inout) :: MC
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: energy
     End Function get_Energy_array
!
!****************************************************************************************************
! Get flux accessors
!****************************************************************************************************
!
     Module Function get_Flux_Mean_element ( MC, E_indx, P_indx ) Result ( mean )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Integer(KIND=ikind), Intent(in)    :: E_indx, P_indx
       Real(KIND=rkind)                   :: mean
     End Function get_Flux_Mean_element
!
     Module Function get_Flux_Mean_array ( MC ) Result ( mean )
       Implicit None
       Class ( MCNP_Data ),            Intent(inout) :: MC
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: mean
     End Function get_Flux_Mean_array
!
     Module Function get_Flux_STD_element ( MC, E_indx, P_indx ) Result ( std )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Integer(KIND=ikind), Intent(in)    :: E_indx, P_indx
       Real(KIND=rkind)                   :: std
     End Function get_Flux_STD_element
!
     Module Function get_Flux_STD_array ( MC ) Result ( std )
       Implicit None
       Class ( MCNP_Data ),            Intent(inout) :: MC
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: std
     End Function get_Flux_STD_array
!
     Module Function get_Flux ( MC ) Result ( data )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Type ( Statistical_Math_Data_2 )   :: data
     End Function get_Flux
!
!****************************************************************************************************
! Get reduced flux accessors
!****************************************************************************************************
!
     Module Function get_Flux_Reduce_Particle ( MC ) Result ( data )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Type ( Statistical_Math_Data_1 )   :: data
     End Function get_Flux_Reduce_Particle
!
     Module Function get_Flux_Reduce_Energy ( MC ) Result ( data )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Type ( Statistical_Math_Data_1 )   :: data
     End Function get_Flux_Reduce_Energy
!
     Module Function get_Flux_Reduce ( MC ) Result ( data )
       Implicit None
       Class ( MCNP_Data ), Intent(inout) :: MC
       Type ( Statistical_Math_Data_0 )   :: data
     End Function get_Flux_Reduce
!
  End Interface
!
End Module mcnp_data_mod
