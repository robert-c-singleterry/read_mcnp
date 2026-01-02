# Description

This project reads MCNP flux tallies (F4) from and MCTAL file and makes them ready for use by Sato's dose and dose equivalent human phantom data (see coeff_data project) to generate Dose, Dose Equivalent, Effective Dose Equivalent, and Gray Equivalent results.  Statistical math is used to take care of the uncertainties in Sato's and MCNP's data; therefore, the MCNP data is packaged in a `(Statistical_Math_2)` format.

Sato's paper only tracked 32 particles:
 1. neutrons
 2. protons
 3. deutrons
 4. tritons
 5. helions
 6. alphas
 7. Li-7
 8. Be-9
 9. B-11
10. C-12
11. N-14
12. O-16
13. F-19
14. Ne-20
15. Na-23
16. Mg-24
17. Al-27
18. Si-28
19. P-31
20. S-32
21. Cl-35
22. Ar-40
23. K-39
24. Ca-40
25. Sc-45
26. Ti-48
27. V-51
28. Cr-52
29. Mn-55
30. Fe-56
31. Co-59
32. Ni-59

Currently, only these particles are in the MCNP output with a FT# RES card. The number of MCNP energy bins per particle is a function of Sato's data as no interpolations are performed.

All data and papers are in the coeff_data project.

# Object Created

Objected created
- MCNP_Data

Public functions
- get_Number_Particles ( )
   * Result - ikind: the number opf particles
- get_Number_Energies ( indx )
   * indx   - ikind: the index of the particle
   * Result - ikind: the number of energies for the particle
- get_Number_Energies ( )
   * Result - ikind,alloc,dimen(:): the number of energies for all particles
- get_ZAID ( indx )
   * indx   - ikind: the index of the particle
   * Result - ikind: the ZAID of the particle
- get_ZAID ( )
   * Result - ikind: the ZAID for all the particles
- get_Energy ( E_indx, P_indx )
   * E_indx - ikind: the index of the energy
   * P_indx - ikind: the index of the particle
   * Result - rkind: the energy of the indexes
- get_Energy ( )
   * Result - rkind,alloc,dimen(:,:): all energies for each energy and particle index
- get_Flux_Mean ( E_indx, P_indx )
   * E_indx - ikind: the index of the energy
   * P_indx - ikind: the index of the particle
   * Result - rkind: the mean of the flux
- get_Flux_Mean ( )
   * Result - rkind,alloc,dimen(:,:): all flux means
- get_Flux_STD ( E_indx, P_indx )
   * E_indx - ikind: the index of the energy
   * P_indx - ikind: the index of the particle
   * Result - rkind: the standard deviation of the flux
- get_Flux_STD ( )
   * Result - rkind,alloc,dimen(:,:): all flux standard deviation
- get_Flux_Reduce_Particle ( )
   * Result - statistical_math_1: the mean and standard deviation reduced along particle
- get_Flux_Reduce_Energy ( )
   * Result - statistical_math_1: the mean and standard deviation reduced along energy
- get_Flux_Reduce ( )
   * Result - statistical_math_1: the mean and standard deviation reduced along particle and energy

Public subroutines
- Get_MCNP_Data ( FILE, CD, tally_bin, debug )
   * FILE      - Char(*): the MCTAL file name
   * CD        - Coeff_Data: the structure that contains all the parameters and functions necessary to match the Sato coefficient data
   * tally_bin - ikind: the starting MCNP tally number of the data wanted
   * debug     - logical, Optional: a flag to control debug output

Public data
- none

# Use

```fortran
Use kind_parameters_mod
Use coeff_data_mod
Use mcnp_data_mod
!
Type ( MCNP_Data )  :: MC
Type ( Coeff_Data ) :: CD
!
! get the MCTAL file name
!
! the F4 tallies are 0/1000 with
!   tallies = 14, 24, 34, 44, 54, 64, and 74
!
Call MC%Get_MCNP_Data ( FILE, CD, 0_ikind, .true. )
```

# Called Objects

- kind_parameters_mod
- statistical_math_data_mod
- coeff_data_mod
- mctal_data_mod

# Testing

No extra testing is needed.  For this testing, the tally_bin in `Get_MCNP_Data` is not needed and is set to 0.

# Left to do

1. make the number of standard deviations in Sato's and MCNP's data an input parameter
2. add all isotopes of an element together for a better MCNP flux
3. have test.f90 use the cla project instead of `GET_COMMAND_ARGUMENT`
