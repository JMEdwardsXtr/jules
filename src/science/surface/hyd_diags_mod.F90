! *****************************COPYRIGHT*******************************
! (C) Crown copyright Met Office. All rights reserved.
! For further details please refer to the file COPYRIGHT.txt
! which you should have received as part of this distribution.
! *****************************COPYRIGHT*******************************
!  ---------------------------------------------------------------------
!  Structure containing hydrological diagnostics.
!  This permits easier addition of new hydrological
!  diagnostics without additional passing of arguments
!  though the boundary layer tree.
!  It also does not require the addition
!  of extra subroutine arguments when adding a new diagnostic.

!  Code Owner: Please refer to ModuleLeaders.txt
!  This file belongs in section: Surface

!- ----------------------------------------------------------------------

MODULE hyd_diags_mod

USE um_types, ONLY: real_jlslsm

IMPLICIT NONE
SAVE

TYPE :: strnewhyddiag

  ! Need to create a flag and a pointer.
  ! In general initialise the flag to .FALSE. and use code elsewhere to reset
  ! this if required.
  ! Ordered by UM stash code

  ! =========================================================================
  ! Snow Diagnostics

  LOGICAL :: l_snow_mass_grnd_surft          = .FALSE.
  LOGICAL :: l_snow_frzmass_grnd_surft       = .FALSE.
  LOGICAL :: l_snow_liqmass_grnd_surft       = .FALSE.
  LOGICAL :: l_snow_enthl_grnd_surft         = .FALSE.
  LOGICAL :: l_snow_sa_grnd_surft            = .FALSE.
  LOGICAL :: l_snow_mass_lyr_surft           = .FALSE.
  LOGICAL :: l_snow_frzmass_lyr_surft        = .FALSE.
  LOGICAL :: l_snow_liqmass_lyr_surft        = .FALSE.
  LOGICAL :: l_snow_enthl_lyr_surft          = .FALSE.
  LOGICAL :: l_snow_sa_lyr_surft             = .FALSE.
  LOGICAL :: l_snow_thick_lyr_surft          = .FALSE.
  LOGICAL :: l_snow_cover_surft              = .FALSE.
  LOGICAL :: l_snow_enthl_0_surft            = .FALSE.
  LOGICAL :: l_surf_snow_t_htf_flux          = .FALSE.


  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_mass_grnd_surft(:, :)
  !                    500      Snow mass on ground on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_frzmass_grnd_surft(:, :)
  !                    501      Frozen snow mass on ground on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_liqmass_grnd_surft(:, :)
  !                    502      Liquid snow mass on ground on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_enthl_grnd_surft(:, :)
  !                    503      Snow enthalpy on ground on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_sa_grnd_surft(:, :)
  !                    504      Snow surface area on ground on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_mass_lyr_surft(:, :, :)
  !                    505      Snow mass in layers on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_frzmass_lyr_surft(:, :, :)
  !                    506      Frozen snow mass in layers on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_liqmass_lyr_surft(:, :, :)
  !                    507      Liquid snow mass in layers on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_enthl_lyr_surft(:, :, :)
  !                    508      Snow enthalpy in layers on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_sa_lyr_surft(:, :, :)
  !                    509      Snow surface area in layers on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_thick_lyr_surft(:, :, :)
  !                    510      Snow surface area in layers on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_cover_surft(:, :)
  !                    511      Snow cover on each surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: snow_enthl_0_surft(:, :)
  !                    512      Snow enthalpy in 0-layer scheme on each
  !                             surface tile
  REAL(KIND=real_jlslsm), ALLOCATABLE :: surf_snow_t_htf_flux(:, :)
  !                    513      Heat flux into the top of the snowpack on
  !                             each surface tile
  ! =========================================================================


END TYPE strnewhyddiag

TYPE (Strnewhyddiag) :: hyd_diag

CHARACTER(LEN=*), PARAMETER, PRIVATE :: ModuleName = 'HYD_DIAGS_MOD'
! ----------------------------------------------------------------------
#if defined(UM_JULES)
CONTAINS

! allocation of variables for the implicit part of hydrology code
! ordered by UM stash code
SUBROUTINE alloc_hyd(hyd_diag, land_pts)

USE atm_fields_bounds_mod, ONLY: udims, vdims, pdims, tdims
USE jules_snow_mod, ONLY: nsmax
USE model_domain_mod, ONLY: model_type, mt_single_column, mt_lfric
USE nlsizes_namelist_mod, ONLY: ntiles
USE stash_array_mod, ONLY: sf
USE yomhook, ONLY: lhook, dr_hook
USE parkind1, ONLY: jprb, jpim

IMPLICIT NONE

TYPE (strnewhyddiag), INTENT(IN OUT) :: hyd_diag
INTEGER, INTENT(IN) :: land_pts

INTEGER :: i,j

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

CHARACTER(LEN=*), PARAMETER :: RoutineName='ALLOC_HYD'

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)


! --------------------------------------------------------------------
! Extra snow diagnostics.
! --------------------------------------------------------------------

hyd_diag%l_snow_mass_grnd_surft          = sf(500,8)
hyd_diag%l_snow_frzmass_grnd_surft       = sf(501,8)
hyd_diag%l_snow_liqmass_grnd_surft       = sf(502,8)
hyd_diag%l_snow_enthl_grnd_surft         = sf(503,8)
hyd_diag%l_snow_sa_grnd_surft            = sf(504,8)
hyd_diag%l_snow_mass_lyr_surft           = sf(505,8)
hyd_diag%l_snow_frzmass_lyr_surft        = sf(506,8)
hyd_diag%l_snow_liqmass_lyr_surft        = sf(507,8)
hyd_diag%l_snow_enthl_lyr_surft          = sf(508,8)
hyd_diag%l_snow_sa_lyr_surft             = sf(509,8)
hyd_diag%l_snow_thick_lyr_surft          = sf(510,8)
hyd_diag%l_snow_cover_surft              = sf(511,8)
hyd_diag%l_snow_enthl_0_surft            = sf(512,8)
hyd_diag%l_surf_snow_t_htf_flux          = sf(513,8)

IF (hyd_diag%l_snow_mass_grnd_surft ) THEN
  ALLOCATE(hyd_diag%snow_mass_grnd_surft(land_pts,ntiles))
ELSE
  ALLOCATE(hyd_diag%snow_mass_grnd_surft(1,1))
END IF

IF (hyd_diag%l_snow_frzmass_grnd_surft ) THEN
  ALLOCATE(hyd_diag%snow_frzmass_grnd_surft(land_pts,ntiles))
ELSE
  ALLOCATE(hyd_diag%snow_frzmass_grnd_surft(1,1))
END IF

IF (hyd_diag%l_snow_liqmass_grnd_surft ) THEN
  ALLOCATE(hyd_diag%snow_liqmass_grnd_surft(land_pts,ntiles))
ELSE
  ALLOCATE(hyd_diag%snow_liqmass_grnd_surft(1,1))
END IF

IF (hyd_diag%l_snow_enthl_grnd_surft ) THEN
  ALLOCATE(hyd_diag%snow_enthl_grnd_surft(land_pts,ntiles))
ELSE
  ALLOCATE(hyd_diag%snow_enthl_grnd_surft(1,1))
END IF

IF (hyd_diag%l_snow_sa_grnd_surft ) THEN
  ALLOCATE(hyd_diag%snow_sa_grnd_surft(land_pts,ntiles))
ELSE
  ALLOCATE(hyd_diag%snow_sa_grnd_surft(1,1))
END IF

IF (hyd_diag%l_snow_mass_lyr_surft ) THEN
  ALLOCATE(hyd_diag%snow_mass_lyr_surft(land_pts,ntiles,nsmax))
ELSE
  ALLOCATE(hyd_diag%snow_mass_lyr_surft(1,1,1))
END IF

IF (hyd_diag%l_snow_frzmass_lyr_surft ) THEN
  ALLOCATE(hyd_diag%snow_frzmass_lyr_surft(land_pts,ntiles,nsmax))
ELSE
  ALLOCATE(hyd_diag%snow_frzmass_lyr_surft(1,1,1))
END IF

IF (hyd_diag%l_snow_liqmass_lyr_surft ) THEN
  ALLOCATE(hyd_diag%snow_liqmass_lyr_surft(land_pts,ntiles,nsmax))
ELSE
  ALLOCATE(hyd_diag%snow_liqmass_lyr_surft(1,1,1))
END IF

IF (hyd_diag%l_snow_enthl_lyr_surft ) THEN
  ALLOCATE(hyd_diag%snow_enthl_lyr_surft(land_pts,ntiles,nsmax))
ELSE
  ALLOCATE(hyd_diag%snow_enthl_lyr_surft(1,1,1))
END IF

IF (hyd_diag%l_snow_sa_lyr_surft ) THEN
  ALLOCATE(hyd_diag%snow_sa_lyr_surft(land_pts,ntiles,nsmax))
ELSE
  ALLOCATE(hyd_diag%snow_sa_lyr_surft(1,1,1))
END IF

IF (hyd_diag%l_snow_thick_lyr_surft ) THEN
  ALLOCATE(hyd_diag%snow_thick_lyr_surft(land_pts,ntiles,nsmax))
ELSE
  ALLOCATE(hyd_diag%snow_thick_lyr_surft(1,1,1))
END IF

IF (hyd_diag%l_snow_cover_surft ) THEN
  ALLOCATE(hyd_diag%snow_cover_surft(land_pts,ntiles))
ELSE
  ALLOCATE(hyd_diag%snow_cover_surft(1,1))
END IF

IF (hyd_diag%l_snow_enthl_0_surft ) THEN
  ALLOCATE(hyd_diag%snow_enthl_0_surft(land_pts,ntiles))
ELSE
  ALLOCATE(hyd_diag%snow_enthl_0_surft(1,1))
END IF

IF (hyd_diag%l_surf_snow_t_htf_flux ) THEN
  ALLOCATE(hyd_diag%surf_snow_t_htf_flux(land_pts,ntiles))
ELSE
  ALLOCATE(hyd_diag%surf_snow_t_htf_flux(1,1))
END IF

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_out,zhook_handle)
RETURN

END SUBROUTINE alloc_hyd

! deallocation of variables from implicit part of surface code
! in reverse order from which they were allocated
SUBROUTINE dealloc_hyd(hyd_diag)

IMPLICIT NONE

TYPE (strnewhyddiag), INTENT(IN OUT) :: hyd_diag

DEALLOCATE(hyd_diag%surf_snow_t_htf_flux)
DEALLOCATE(hyd_diag%snow_enthl_0_surft)
DEALLOCATE(hyd_diag%snow_cover_surft)
DEALLOCATE(hyd_diag%snow_thick_lyr_surft)
DEALLOCATE(hyd_diag%snow_sa_lyr_surft)
DEALLOCATE(hyd_diag%snow_enthl_lyr_surft)
DEALLOCATE(hyd_diag%snow_liqmass_lyr_surft)
DEALLOCATE(hyd_diag%snow_frzmass_lyr_surft)
DEALLOCATE(hyd_diag%snow_mass_lyr_surft)
DEALLOCATE(hyd_diag%snow_sa_grnd_surft)
DEALLOCATE(hyd_diag%snow_enthl_grnd_surft)
DEALLOCATE(hyd_diag%snow_liqmass_grnd_surft)
DEALLOCATE(hyd_diag%snow_frzmass_grnd_surft)
DEALLOCATE(hyd_diag%snow_mass_grnd_surft)

RETURN

END SUBROUTINE dealloc_hyd
#endif

END MODULE hyd_diags_mod
