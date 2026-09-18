Submodule ( mcnp_data_mod ) mcnp_accessor_smod
!
  Implicit None
!
Contains
!
!************************************************************
! MC%Number_Particles
!************************************************************
!
  Module Procedure get_Number_Particles
    num = MC%Number_Particles
  End Procedure get_Number_Particles
!
!************************************************************
! MC%Number_Energies(indx)
!************************************************************
!
  Module Procedure get_Number_Energies_element
    num = MC%Number_Energies(indx)
  End Procedure get_Number_Energies_element
!
!************************************************************
! MC%Number_Energies
!************************************************************
!
  Module Procedure get_Number_Energies_array
    num = MC%Number_Energies
  End Procedure get_Number_Energies_array
!
!************************************************************
! MC%ZAID(indx)
!************************************************************
!
  Module Procedure get_ZAID_element
    zaid = MC%ZAID(indx)
  End Procedure get_ZAID_element
!
!************************************************************
! MC%ZAID
!************************************************************
!
  Module Procedure get_ZAID_array
    zaid = MC%ZAID
  End Procedure get_ZAID_array
!
!************************************************************
! MC%Energy(E_indx,P_indx)
!************************************************************
!
  Module Procedure get_Energy_element
    energy = MC%Energy(E_indx,P_indx)
  End Procedure get_Energy_element
!
!************************************************************
! MC%Energy
!************************************************************
!
  Module Procedure get_Energy_array
    energy = MC%Energy
  End Procedure get_Energy_array
!
!************************************************************
! MC%Flux%get_Mean(E_indx,P_indx,mean)
!************************************************************
!
  Module Procedure get_Flux_Mean_element
    Call MC%Flux%get_Mean(E_indx,P_indx,mean)
  End Procedure get_Flux_Mean_element
!
!************************************************************
! MC%Flux%get_Mean(mean)
!************************************************************
!
  Module Procedure get_Flux_Mean_array
    Call MC%Flux%get_Mean(mean)
  End Procedure get_Flux_Mean_array
!
!************************************************************
! MC%Flux%get_STD(E_indx,P_indx,std)
!************************************************************
!
  Module Procedure get_Flux_STD_element
    Call MC%Flux%get_STD(E_indx,P_indx,std)
  End Procedure get_Flux_STD_element
!
!************************************************************
! MC%Flux%get_STD(std)
!************************************************************
!
  Module Procedure get_Flux_STD_array
    Call MC%Flux%get_STD(std)
  End Procedure get_Flux_STD_array
!
!************************************************************
! MC%Flux%get_Mean(mean)
! MC%Flux%get_STD (std )
! MC%Flux%set_Mean(mean)
! MC%Flux%set_STD (std )
!************************************************************
!
  Module Procedure get_Flux
     Use coeff_data_mod
     Integer(KIND=ikind),           Dimension(2)   :: mean_shape
     Real(KIND=rkind), Allocatable, Dimension(:,:) :: mean, std
     Type ( Coeff_Data )                           :: CD
     Allocate ( mean ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles() ) )
     Allocate ( std  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles() ) )
     mean_shape =    [ CD%get_MAX_Number_Energies(), CD%get_Number_Particles() ]
     Call MC%Flux%get_mean ( mean )
     Call MC%Flux%get_std  ( std  )
     Call data%set_mean ( mean, mean_shape=mean_shape )
     Call data%set_std  ( std                         )
     Deallocate ( mean, std )
  End Procedure get_Flux
!
!************************************************************
! MC%Flux%Sum_Reduce_21(T,F)
!************************************************************
!
  Module Procedure get_Flux_Reduce_Particle
     data = MC%Flux%Sum_Reduce_21 ( .true., .false. )
  End Procedure get_Flux_Reduce_Particle
!
!************************************************************
! MC%Flux%Sum_Reduce_21(F,T)
!************************************************************
!
  Module Procedure get_Flux_Reduce_Energy
     data = MC%Flux%Sum_Reduce_21 ( .false., .true. )
  End Procedure get_Flux_Reduce_Energy
!
!************************************************************
! MC%Flux%Sum_Reduce_20(T,T)
!************************************************************
!
  Module Procedure get_Flux_Reduce
     data = MC%Flux%Sum_Reduce_20 ( .true., .true. )
  End Procedure get_Flux_Reduce
!
!************************************************************
! End of Submodule
!************************************************************
!
End Submodule mcnp_accessor_smod
