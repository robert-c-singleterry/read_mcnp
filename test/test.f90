Program test
!
  Use kind_parameters_mod
  Use coeff_data_mod
  Use statistical_math_data_mod
  Use mcnp_data_mod
!
  Implicit None
!
  Integer(KIND=ikind)              :: ind, bc, energy, particle, LU
  Real(KIND=rkind)                 :: mean_r, std_r, mean, std
  Character(LEN=1024)              :: FILE
  Logical                          :: debug=.true.
  Type ( Statistical_Math_Data_1 ) :: P, E
  Type ( MCNP_Data )               :: MC
  Type ( Coeff_Data )              :: CD
!
  Call GET_COMMAND_ARGUMENT ( 1, FILE )
  bc = 0_ikind
  ind = index ( trim(FILE), '.m' )
  If ( FILE(ind-3:ind-1) .eq. 'gcr' ) bc = 1_ikind
  If ( FILE(ind-3:ind-1) .eq. 'spe' ) bc = 2_ikind
  If ( FILE(ind-3:ind-1) .eq. 'r00' ) bc = 3_ikind
!
  If ( len_trim(FILE ) .eq. 0 ) Then
!
     Write (*,*) 'Please re-run and input MCTAL file filename as first and only argument'
!
  Else
!
     Call MC%Get_MCNP_Data ( FILE, CD, 0_ikind, debug )
!
     If ( debug ) Then
        Open ( newunit=LU, file='M_EP.dat', status='replace' )
        Do particle = 1, MC%get_Number_Particles()
           Write (LU,7)
           E = MC%get_Flux_Reduce_Energy ( )
           Do energy = 1, MC%get_Number_Energies(particle)
              Call E%get_mean(energy,mean_r)
              Call E%get_std (energy,std_r )
              Write (LU,8) MC%get_ZAID(particle), MC%get_Energy(energy,particle), MC%get_Flux_Mean(energy,particle), MC%get_Flux_STD(energy,particle), mean_r, std_r
           End Do
           P = MC%get_Flux_Reduce_Particle ( )
           Call P%get_mean(particle,mean_r)
           Call P%get_std (particle,std_r )
           Write (LU,9) MC%get_ZAID(particle), 'Total', mean_r, std_r
        End Do
        Close ( unit=LU )
     End If
!
     If ( bc .eq. 1_ikind ) Then
!
        If ( MC%get_Number_Particles()                         .ne. CD%get_Number_Particles()                                                   ) Error Stop "Number of particles failed"
        If ( MC%get_Number_Energies(1)                         .ne. 71_ikind                                                                    ) Error Stop "First particle, number of energies failed"
        If ( MC%get_Number_Energies(MC%get_Number_Particles()) .ne. 24_ikind                                                                    ) Error Stop "Last particle, number of energies failed"
!
        If ( absolute ( MC%get_Energy(1,1),                                                                              1.0e-9_rkind         ) ) Error Stop "First particle, First energy, value failed"
        If ( absolute ( MC%get_Energy(MC%get_Number_Energies(MC%get_Number_Particles()),MC%get_Number_Particles()),      1.0e5_rkind          ) ) Error Stop "Last particle, last energy, value failed"
!
        If ( absolute ( MC%get_Flux_Mean(6,1),                                                                           3.04931e-6_rkind     ) ) Error Stop "First particle, sixth energy, mean failed"
        If ( absolute ( MC%get_Flux_STD(6,1),                                                                            3.021561279e-6_rkind ) ) Error Stop "First particle, sixth energy, std failed"
        If ( absolute ( MC%get_Flux_Mean(MC%get_Number_Energies(MC%get_Number_Particles()),MC%get_Number_Particles()-2), 1.07755e1_rkind      ) ) Error Stop "Third to last particle, last energy, mean failed"
        If ( absolute ( MC%get_Flux_STD (MC%get_Number_Energies(MC%get_Number_Particles()),MC%get_Number_Particles()-2), 2.58612e-2_rkind     ) ) Error Stop "Third to last particle, last energy, std failed"
!
     Else If ( bc .eq. 2_ikind ) Then
!
        If ( MC%get_Number_Particles()                         .ne. 6_ikind                                                                     ) Error Stop "Number of particles failed"
        If ( MC%get_Number_Energies(1)                         .ne. 71_ikind                                                                    ) Error Stop "First particle, number of energies failed"
        If ( MC%get_Number_Energies(MC%get_Number_Particles()) .ne. 24_ikind                                                                    ) Error Stop "Last particle, number of energies failed"
!
        If ( absolute ( MC%get_Energy(1,1),                                                                              1.0e-9_rkind         ) ) Error Stop "First particle, First energy, value failed"
        If ( absolute ( MC%get_Energy(MC%get_Number_Energies(MC%get_Number_Particles()),MC%get_Number_Particles()),      1.0e5_rkind          ) ) Error Stop "Last particle, last energy, value failed"
!
        If ( absolute ( MC%get_Flux_Mean(6,1),                                                                           3.80449_rkind        ) ) Error Stop "First particle, sixth energy, mean failed"
        If ( absolute ( MC%get_Flux_STD(6,1),                                                                            2.655153571_rkind    ) ) Error Stop "First particle, sixth energy, std failed"
        If ( absolute ( MC%get_Flux_Mean(MC%get_Number_Energies(MC%get_Number_Particles()-6),MC%get_Number_Particles()), 5.39736e-05_rkind    ) ) Error Stop "Last particle, sixth to last energy, mean failed"
        If ( absolute ( MC%get_Flux_STD (MC%get_Number_Energies(MC%get_Number_Particles()-6),MC%get_Number_Particles()), 3.196316592e-5_rkind ) ) Error Stop "Last particle, sixth to last energy, std failed"
!
     Else If ( bc .eq. 3_ikind ) Then
!
        If ( MC%get_Number_Particles()                         .ne. CD%get_Number_Particles()                                                   ) Error Stop "Number of particles failed"
        If ( MC%get_Number_Energies(1)                         .ne. 71_ikind                                                                    ) Error Stop "First particle, number of energies failed"
        If ( MC%get_Number_Energies(MC%get_Number_Particles()) .ne. 24_ikind                                                                    ) Error Stop "Last particle, number of energies failed"
!
        If ( absolute ( MC%get_Energy(1,1),                                                                              1.0e-9_rkind         ) ) Error Stop "First particle, First energy, value failed"
        If ( absolute ( MC%get_Energy(MC%get_Number_Energies(MC%get_Number_Particles()),MC%get_Number_Particles()),      1.0e5_rkind          ) ) Error Stop "Last particle, last energy, value failed"
!
        If ( absolute ( MC%get_Flux_Mean(6,1),                                                                           3.04931e-6_rkind     ) ) Error Stop "First particle, sixth energy, mean failed"
        If ( absolute ( MC%get_Flux_STD(6,1),                                                                            3.021561279e-6_rkind ) ) Error Stop "First particle, sixth energy, std failed"
        If ( absolute ( MC%get_Flux_Mean(MC%get_Number_Energies(MC%get_Number_Particles()),MC%get_Number_Particles()-2), 1.07754e1_rkind      ) ) Error Stop "Third to last particle, last energy, mean failed"
        If ( absolute ( MC%get_Flux_STD (MC%get_Number_Energies(MC%get_Number_Particles()),MC%get_Number_Particles()-2), 2.586096e-2_rkind    ) ) Error Stop "Third to last particle, last energy, std failed"
!
     Else
!
        Error Stop "File name failed"
!
     End if
!
     Print *, 'Test passed.'
!
  End If
!           12345 12345678901234 12345678901234 12345678901234 12345678901234 12345678901234
7 Format ( 'Part  Energy         Flux Mean      Flux Std Dev   SumE Mean      SumE STD      ' )
8 Format ( i5.5, 5 ( 1x, 1pe14.7 ) )
9 Format ( i5.5, 1x, a14,     1x, 1pe14.7, 1x, 1pe14.7 )
!
Contains
!
  function absolute ( val, expect ) result ( failed )
!
    implicit none
!
    real(KIND=rkind), Intent(in) :: val, expect
    logical                      :: failed
    real(KIND=rkind)             :: re, tol=1.0e-7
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
       print *, 'val   : ', val
       print *, 'expect: ', expect
       if ( expect .ne. 0.0_rkind ) Then
          print *, 'tol   : ', abs(val-expect)/expect
       else
          print *, 'tol   : ', abs(val-expect)
       end if
    end If
!
 end function absolute
!
End Program test
