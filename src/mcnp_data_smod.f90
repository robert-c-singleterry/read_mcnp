Submodule ( mcnp_data_mod ) mcnp_data_smod
!
  Implicit None
!
Contains
!    
!************************************************************
! Subroutine to read MCTAL file
!************************************************************
!
  Module Procedure Get_MCNP_Data
!
    Use mctal_data_mod
!
    Integer(KIND=ikind) :: LU
    Type ( MCTAL_Data ) :: RMD
!
    Open ( newunit=LU, file=FILE, status='old' )
    Call RMD%Read_MCTAL ( LU, debug )
    Close ( unit=LU )
!
    Call MC%Convert ( RMD, tally_bin, debug )
!
    Call RMD%Deal_MCTAL ( )
!
  End Procedure Get_MCNP_Data
!
!************************************************************
! Subroutine to convert MCTAL data to statistical data format
!************************************************************
!
  Module Procedure Convert
!
     Use coeff_data_mod
!
    Integer(KIND=ikind)    :: tally, energy, zaid, zaid_first=1_ikind, zaid_last=0_ikind
    Real(KIND=rkind)       :: std
    Logical                :: Found, Each_Found
    Type ( Particle_Data ) :: PD
    Type ( Coeff_Data )    :: CD
!
    Call MC%Flux%set_mean ( constant=0.0_rkind, mean_shape=[CD%get_MAX_Number_Energies(),CD%get_Number_Particles()] )
    Call MC%Flux%set_std  ( constant=0.0_rkind )
    Allocate ( MC%Number_Energies (                                 1:CD%get_Number_Particles() ), source=0_ikind   )
    Allocate ( MC%ZAID            (                                 1:CD%get_Number_Particles() ), source=0_ikind   )
    Allocate ( MC%Energy          ( 1:CD%get_MAX_Number_Energies(), 1:CD%get_Number_Particles() ), source=0.0_rkind )
!
    Found = .false.
!
    Do tally = 1, RMD%ntal
!
       Each_Found = .false.
       If ( debug ) Then
          Write ( *, '(a,i7)', advance='no' ) 'Checking Tally number: ', RMD%tallynum(tally)
       End If
!
       If ( RMD%tallynum(tally) / 1000_ikind  .eq.  tally_bin / 1000_ikind ) Then
!
          If ( MC%Ends_in_4 ( RMD%tallynum(tally) ) ) Then
!
             Found = .true.
             Each_Found = .true.
!
             If ( RMD%Ubnum(tally) .eq. 1_ikind ) Then
!
                MC%GCR = .false.
                MC%number_particles = 6_ikind
!
                PD = MC%Determine_Particle_Data ( RMD%particles(tally,:), 0_ikind )
                MC%zaid(PD%Index) = PD%ZAID
                If ( debug ) Then
                   Write ( *, '(5x,a,i5,a,i5,1x,a15,1x,i5.5)' ) 'Converting Tally ', RMD%tallynum(tally), '                to index,zaid,name: ', PD%Index, PD%Name, PD%ZAID
                End If
                If ( RMD%tenergy(tally) ) Then
                   MC%number_energies(PD%Index) = RMD%Ebnum(tally) - 1_ikind
                Else
                   MC%number_energies(PD%Index) = RMD%Ebnum(tally)
                End If
                Do energy = 1, MC%number_energies(PD%Index)
                   Call MC%Flux%set_mean ( energy, PD%Index, RMD%tal(tally,energy,1,1,1,1,1) )
                   std = RMD%err(tally,energy,1,1,1,1,1) * RMD%tal(tally,energy,1,1,1,1,1)
                   Call MC%Flux%set_std  ( energy, PD%Index, std )
                   MC%Energy(energy,PD%Index) = RMD%energy(tally,energy)
                End Do
!
             Else
!
                MC%GCR = .true.
                MC%number_particles = CD%get_Number_Particles()
!
                If ( RMD%tuser(tally) ) Then
                   zaid_last = RMD%Ubnum(tally) - 1_ikind
                Else
                   zaid_last = RMD%Ubnum(tally)
                End If
                Do zaid = zaid_first, zaid_last
                   PD = MC%Determine_Particle_Data ( RMD%particles(tally,:), int(RMD%user(tally,zaid)) )
                   MC%zaid(PD%Index) = PD%ZAID
                   If ( debug ) Then
                      If ( zaid .eq. zaid_first ) Then
                         Write ( *, '( 5x,a,i5,a,i5,a,i5,1x,a15,1x,i5.5)' ) 'Converting Tally ', RMD%tallynum(tally), ' user bin ', zaid, ' to index,zaid,name: ', PD%Index, PD%Name, PD%ZAID
                      Else
                         Write ( *, '(35x,a,i5,a,i5,a,i5,1x,a15,1x,i5.5)' ) 'Converting Tally ', RMD%tallynum(tally), ' user bin ', zaid, ' to index,zaid,name: ', PD%Index, PD%Name, PD%ZAID
                      End If
                   End If
                   If ( RMD%tenergy(tally) ) Then
                      MC%number_energies(PD%Index) = RMD%Ebnum(tally) - 1_ikind
                   Else
                      MC%number_energies(PD%Index) = RMD%Ebnum(tally)
                   End If
                   Do energy = 1, MC%number_energies(PD%Index)
                      Call MC%Flux%set_mean ( energy, PD%Index, RMD%tal(tally,energy,1,1,1,zaid,1) )
                      std = RMD%err(tally,energy,1,1,1,zaid,1) * RMD%tal(tally,energy,1,1,1,zaid,1)
                      Call MC%Flux%set_std  ( energy, PD%Index, std )
                      MC%Energy(energy,PD%Index) = RMD%energy(tally,energy)
                   End Do
                End Do
!
             End If
!
          Else
!
             If ( debug ) Then
                Write ( *, * )
             End If
!
          End If
!
       Else
!
          If ( debug ) Then
             Write ( *, * )
          End If
!
       End If
!
    End Do
!
    If ( .not. Found ) Then
       Write ( *, '(a,i7,a)' ) 'Tally base ', tally_bin*1000_ikind, ' not found'
       Error Stop "Program Terminated"
    End If
!
  End Procedure Convert
!
!************************************************************
! Particle data             zzaaa
!   particles = 1: neutrons 00001
!   particles = 2: protons  01001
!   particles = 3: deutrons 01002
!   particles = 4: tritons  01003
!   particles = 5: helions  02003
!   particles = 6: alphas   04002
!   particles = 7-32: heavy ions from paper
!************************************************************
!       
  Module Procedure Determine_Particle_Data
    If ( List(1_ikind)  .eq. 1_ikind ) Then
       PD%Name = "Neutron"
       PD%Index = 1_ikind
       PD%ZAID = 00001
    End If
    If ( List(9_ikind)  .eq. 1_ikind ) Then
       PD%Name = "Proton"
       PD%Index = 2_ikind
       PD%ZAID = 01001
    End If
    If ( List(31_ikind) .eq. 1_ikind ) Then
       PD%Name = "Deuteron"
       PD%Index = 3_ikind
       PD%ZAID = 01002
    End If
    If ( List(32_ikind) .eq. 1_ikind ) Then
       PD%Name = "Triton"
       PD%Index = 4_ikind
       PD%ZAID = 01003
    End If
    If ( List(33_ikind) .eq. 1_ikind ) Then
       PD%Name = "Helion"
       PD%Index = 5_ikind
       PD%ZAID = 02003
    End If
    If ( List(34_ikind) .eq. 1_ikind ) Then
       PD%Name = "Alpha"
       PD%Index = 6_ikind
       PD%ZAID = 02004
    End If
    If ( List(37_ikind) .eq. 1_ikind ) Then
       PD%Name = "Heavy_Ion_" // trim ( MC%Determine_Heavy_Ion_Name ( ZAID ) )
       PD%Index = MC%Determine_Heavy_Ion_Index ( ZAID )
       PD%ZAID = ZAID
    End If
  End Procedure Determine_Particle_Data
!
!************************************************************
! Function to convert ZAID to Heavy Ion index
! !!! Only supports Ions from Reference article !!!
!
! Input:
! ZAID - ZAID # from tally
! 
! Output:
! Ion  - Index of Heavy Ion
!************************************************************
!
  Module Procedure Determine_Heavy_Ion_Index
    Ion = ( ZAID / 1000_ikind ) + 4_ikind
  End Procedure Determine_Heavy_Ion_Index
!
!************************************************************
! Function to convert ZAID to Heavy Ion name
! !!! Only supports Ions from Reference article !!!
!
! Input:
! ZAID - ZAID # from tally
! 
! Output:
! Ion  - Name of Heavy Ion
!************************************************************
!
  Module Procedure Determine_Heavy_Ion_Name
    Select Case (ZAID)
    Case (03007_ikind) 
       Ion = "Li07"
    Case (04009_ikind)
       Ion = "Be09"
    Case (05011_ikind)
       Ion = "B_11"
    Case (06012_ikind)
       Ion = "C_12"
    Case (07014_ikind)
       Ion = "N_14"
    Case (08016_ikind)
       Ion = "O_16"
    Case (09019_ikind)
       Ion = "F_19"
    Case (10020_ikind)
       Ion = "Ne20"
    Case (11023_ikind)
       Ion = "Na23"
    Case (12024_ikind)
       Ion = "Mg24"
    Case (13027_ikind)
       Ion = "Al27"
    Case (14028_ikind)
       Ion = "Si28"
    Case (15031_ikind)
       Ion = "P_31"
    Case (16032_ikind)
       Ion = "S_32"
    Case (17035_ikind)
       Ion = "Cl35"
    Case (18040_ikind)
       Ion = "Ar40"
    Case (19039_ikind)
       Ion = "K_39"
    Case (20040_ikind)
       Ion = "Ca40"
    Case (21045_ikind)
       Ion = "Sc45"
    Case (22048_ikind)
       Ion = "Ti48"
    Case (23051_ikind)
       Ion = "V_51"
    Case (24052_ikind)
       Ion = "Cr52"
    Case (25055_ikind)
       Ion = "Mn55"
    Case (26056_ikind)
       Ion = "Fe56"
    Case (27059_ikind)
       Ion = "Co59"
    Case (28059_ikind)
       Ion = "Ni59"
    Case (03000_ikind)
       Ion = "Li00"
    Case (04000_ikind)
       Ion = "Be00"
    Case (05000_ikind)
       Ion = "B_00"
    Case (06000_ikind)
       Ion = "C_00"
    Case (07000_ikind)
       Ion = "N_00"
    Case (08000_ikind)
       Ion = "O_00"
    Case (09000_ikind)
       Ion = "F_00"
    Case (10000_ikind)
       Ion = "Ne00"
    Case (11000_ikind)
       Ion = "Na00"
    Case (12000_ikind)
       Ion = "Mg00"
    Case (13000_ikind)
       Ion = "Al00"
    Case (14000_ikind)
       Ion = "Si00"
    Case (15000_ikind)
       Ion = "P_00"
    Case (16000_ikind)
       Ion = "S_00"
    Case (17000_ikind)
       Ion = "Cl00"
    Case (18000_ikind)
       Ion = "Ar00"
    Case (19000_ikind)
       Ion = "K_00"
    Case (20000_ikind)
       Ion = "Ca00"
    Case (21000_ikind)
       Ion = "Sc00"
    Case (22000_ikind)
       Ion = "Ti00"
    Case (23000_ikind)
       Ion = "V_00"
    Case (24000_ikind)
       Ion = "Cr00"
    Case (25000_ikind)
       Ion = "Mn00"
    Case (26000_ikind)
       Ion = "Fe00"
    Case (27000_ikind)
       Ion = "Co00"
    Case (28000_ikind)
       Ion = "Ni00"
    Case Default
       Ion = "ERROR"
       Error Stop "Improper Ion found. Stopping execution."
    End Select
  End Procedure Determine_Heavy_Ion_Name
!
!************************************************************
! See if tally ends in a 4
!************************************************************
!
  Module Procedure Ends_in_4
    T = .false.
    If ( mod ( number-4_ikind, 10_ikind ) .eq. 0_ikind ) Then
       T = .true.
    End If
  End Procedure Ends_in_4
!
!************************************************************
! End of module
!************************************************************
!
End Submodule mcnp_data_smod
