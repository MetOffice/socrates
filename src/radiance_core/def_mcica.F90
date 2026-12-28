! *****************************COPYRIGHT*******************************
! (C) Crown copyright Met Office. All rights reserved.
! For further details please refer to the file COPYRIGHT.txt
! which you should have received as part of this distribution.
! *****************************COPYRIGHT*******************************
!
! Module to declare a structure for MCICA data.
!
! Description:
!   This module contains the declaration of the structure
!   used to store MCICA data in the radiation code, and serial
!   routines to pack it into plain integer and real arrays and unpack
!   it again (see pack_spectrum in def_spectrum).
!
! CAUTION - A new component of StrMcica must be added to
!           deallocate_mcica_data and the walker mcica_pack_walk.
!
!------------------------------------------------------------------------------
MODULE def_mcica

USE realtype_rd, ONLY: RealK

IMPLICIT NONE

CHARACTER(LEN=*), PARAMETER, PRIVATE :: ModuleName = 'DEF_MCICA'

INTEGER, PARAMETER :: ip_mcica_full_sampling = 0
! Each k-term "sees" every sub-column
INTEGER, PARAMETER :: ip_mcica_single_sampling = 1
! Each k-term "sees" a single sub-column
INTEGER, PARAMETER :: ip_mcica_optimal_sampling = 2
! Each k-term "sees" an optimal number of sub-columns

INTEGER, PARAMETER, PRIVATE :: ip_mcica_pack_version = 1
! Version of the packed McICA layout: increase it whenever
! mcica_pack_walk changes

PRIVATE :: mcica_pack_walk

TYPE StrMcica
  INTEGER :: n_subcol_gen = 0
!   Number of sub-columns to generate
  INTEGER :: n_subcol_req_single = 0
!   Number of cloudy sub-columns required for single sampling
  INTEGER :: n_subcol_req_optimal = 0
!   Number of cloudy sub-columns required for optimal sampling
  INTEGER :: ipph = 0
!   Plane-parallel homogeneous flag

  INTEGER, ALLOCATABLE :: lw_subcol_reorder_single(:)
!   LW order of sub-columns (for single sampling)
  INTEGER, ALLOCATABLE :: lw_subcol_reorder_optimal(:)
!   LW order of sub-columns (for optimal sampling)
  INTEGER, ALLOCATABLE :: sw_subcol_k(:, :)
!   Number of subcolumns for each k_term in each band.
  INTEGER, ALLOCATABLE :: lw_subcol_k(:, :)
!   Number of subcolumns for each k_term in each band.

  INTEGER :: n1 = 0
  INTEGER :: n2 = 0
!   Dimensions of xcw array:
!     Cumulative probability (n1)
!     Relative standard deviation (n2)
  REAL (RealK), ALLOCATABLE :: xcw(:, :)
!   Distribution of normalised condensate amount as a function of
!   cumulative probability and relative standard deviation.
END TYPE StrMcica


CONTAINS
!------------------------------------------------------------------------------
SUBROUTINE read_mcica_data(mcica_data, filename, sp_sw, sp_lw)

USE def_spectrum, ONLY: StrSpecData
USE yomhook, ONLY: lhook, dr_hook
USE parkind1, ONLY: jprb, jpim
USE ereport_mod, ONLY : ereport

IMPLICIT NONE

TYPE (StrMcica), INTENT(INOUT) :: mcica_data
CHARACTER (LEN=*),  INTENT(IN) :: filename
TYPE (StrSpecData), INTENT(IN), OPTIONAL :: sp_sw
TYPE (StrSpecData), INTENT(IN), OPTIONAL :: sp_lw

! Local variables
CHARACTER (LEN=*), PARAMETER :: RoutineName = 'READ_MCICA_DATA'
INTEGER, PARAMETER :: iu_mcd = 80
INTEGER            :: icode
CHARACTER (LEN=80) :: cmessage
CHARACTER (LEN=80) :: line
INTEGER            :: band, k, subcol

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle


IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

OPEN(UNIT=iu_mcd, FILE=filename, IOSTAT=icode, STATUS='OLD')
IF (icode /= 0) THEN
  cmessage='McICA data file could not be opened.'
  CALL ereport(RoutineName, icode, cmessage)
END IF

DO
  ! Read header until data block is found
  READ(iu_mcd, '(a80)', IOSTAT=icode) line
  IF (line(1:5) == '*DATA') EXIT
  IF (icode /= 0) THEN
    cmessage = 'No *DATA block present in McICA data file'
    CALL ereport(RoutineName, icode, cmessage)
  END IF
END DO

DO
  ! Read variables from data block
  READ(iu_mcd, '(a80)', IOSTAT=icode) line
  IF (line(1:4) == '*END') EXIT

  SELECT CASE (line)

  CASE ('tot_subcol_gen','n_subcol_gen')
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%n_subcol_gen
  CASE ('subcol_need_single','n_subcol_req_single')
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%n_subcol_req_single
  CASE ('subcol_need_optimal','n_subcol_req_optimal')
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%n_subcol_req_optimal
  CASE ('ipph')
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%ipph

  CASE ('lw_subcol_reorder_single')
    ALLOCATE(mcica_data%lw_subcol_reorder_single( &
      mcica_data%n_subcol_req_single), STAT=icode)
    IF (icode /= 0) THEN
      cmessage = 'Cannot allocate array: lw_subcol_reorder_single'
      CALL ereport(RoutineName, icode, cmessage)
    END IF
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%lw_subcol_reorder_single

  CASE ('lw_subcol_reorder_optimal')
    ALLOCATE(mcica_data%lw_subcol_reorder_optimal( &
      mcica_data%n_subcol_req_optimal), STAT=icode)
    IF (icode /= 0) THEN
      cmessage = 'Cannot allocate array: lw_subcol_reorder_optimal'
      CALL ereport(RoutineName, icode, cmessage)
    END IF
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%lw_subcol_reorder_optimal

  CASE ('sw_subcol_k')
    IF (PRESENT(sp_sw)) THEN
      ALLOCATE(mcica_data%sw_subcol_k(sp_sw%dim%nd_band, &
                                      sp_sw%dim%nd_k_term), STAT=icode)
      IF (icode /= 0) THEN
        cmessage = 'Cannot allocate array: sw_subcol_k'
        CALL ereport(RoutineName, icode, cmessage)
      END IF
      mcica_data%sw_subcol_k=1
      DO
        READ(iu_mcd, '(3i4)', IOSTAT=icode) band, k, subcol
        IF (band == -99) EXIT
        mcica_data%sw_subcol_k(band, k)=subcol
        IF (icode /= 0) THEN
          cmessage = 'Error reading data for sw_subcol_k'
          CALL ereport(RoutineName, icode, cmessage)
        END IF
      END DO
    END IF

  CASE ('lw_subcol_k')
    IF (PRESENT(sp_lw)) THEN
      ALLOCATE(mcica_data%lw_subcol_k(sp_lw%dim%nd_band, &
                                      sp_lw%dim%nd_k_term), STAT=icode)
      IF (icode /= 0) THEN
        cmessage = 'Cannot allocate array: lw_subcol_k'
        CALL ereport(RoutineName, icode, cmessage)
      END IF
      mcica_data%lw_subcol_k=1
      DO
        READ(iu_mcd, '(3i4)', IOSTAT=icode) band, k, subcol
        IF (band == -99) EXIT
        mcica_data%lw_subcol_k(band, k)=subcol
        IF (icode /= 0) THEN
          cmessage = 'Error reading data for lw_subcol_k'
          CALL ereport(RoutineName, icode, cmessage)
        END IF
      END DO
    END IF

  CASE ('n1')
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%n1
  CASE ('n2')
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%n2
  CASE ('xcw')
    ALLOCATE(mcica_data%xcw(mcica_data%n1, mcica_data%n2), STAT=icode)
    IF (icode /= 0) THEN
      cmessage = 'Cannot allocate array: xcw'
      CALL ereport(RoutineName, icode, cmessage)
    END IF
    READ(iu_mcd, *, IOSTAT=icode) mcica_data%xcw

  END SELECT

  IF (icode /= 0) THEN
    cmessage = 'Error reading data from McICA data file'
    CALL ereport(RoutineName, icode, cmessage)
  END IF
END DO

CLOSE(iu_mcd)

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_out,zhook_handle)

END SUBROUTINE read_mcica_data
!------------------------------------------------------------------------------
SUBROUTINE deallocate_mcica_data(mcica_data)

IMPLICIT NONE

TYPE (StrMcica), INTENT(INOUT) :: mcica_data

IF (ALLOCATED(mcica_data%xcw)) &
   DEALLOCATE(mcica_data%xcw)
IF (ALLOCATED(mcica_data%lw_subcol_k)) &
   DEALLOCATE(mcica_data%lw_subcol_k)
IF (ALLOCATED(mcica_data%sw_subcol_k)) &
   DEALLOCATE(mcica_data%sw_subcol_k)
IF (ALLOCATED(mcica_data%lw_subcol_reorder_optimal)) &
   DEALLOCATE(mcica_data%lw_subcol_reorder_optimal)
IF (ALLOCATED(mcica_data%lw_subcol_reorder_single)) &
   DEALLOCATE(mcica_data%lw_subcol_reorder_single)

END SUBROUTINE deallocate_mcica_data
!------------------------------------------------------------------------------
SUBROUTINE pack_mcica_data(mcica_data, mcica_int, mcica_real)

! Pack McICA data into plain integer and real arrays (serial).

USE def_spectrum, ONLY: StrSpecPack, spec_pack_begin, spec_pack_end, &
                        ip_spec_pack_count, ip_spec_pack_fill
USE yomhook, ONLY: lhook, dr_hook
USE parkind1, ONLY: jprb, jpim

IMPLICIT NONE

TYPE (StrMcica), INTENT(INOUT) :: mcica_data
!   McICA data to pack (not changed)
INTEGER, ALLOCATABLE, INTENT(OUT) :: mcica_int(:)
!   Packed integers
REAL (RealK), ALLOCATABLE, INTENT(OUT) :: mcica_real(:)
!   Packed reals

TYPE (StrSpecPack) :: pb
CHARACTER (LEN=*), PARAMETER :: RoutineName = 'PACK_MCICA_DATA'

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName, zhook_in, zhook_handle)

! First pass: count the sizes of the packed arrays.
CALL spec_pack_begin(pb, ip_spec_pack_count)
CALL mcica_pack_walk(pb, mcica_data)
ALLOCATE(pb%ints(pb%n_int))
ALLOCATE(pb%reals(pb%n_real))
ALLOCATE(pb%logs(0))

! Second pass: fill them.
CALL spec_pack_begin(pb, ip_spec_pack_fill)
CALL mcica_pack_walk(pb, mcica_data)
CALL spec_pack_end(pb, RoutineName)

CALL MOVE_ALLOC(pb%ints, mcica_int)
CALL MOVE_ALLOC(pb%reals, mcica_real)

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName, zhook_out, zhook_handle)

END SUBROUTINE pack_mcica_data
!------------------------------------------------------------------------------
SUBROUTINE unpack_mcica_data(mcica_data, mcica_int, mcica_real)

! Rebuild McICA data from the arrays made by pack_mcica_data.
! Any existing contents of mcica_data are replaced.

USE def_spectrum, ONLY: StrSpecPack, spec_pack_begin, spec_pack_end, &
                        ip_spec_pack_unpack
USE ereport_mod, ONLY: ereport
USE errormessagelength_mod, ONLY: errormessagelength
USE rad_pcf, ONLY: i_err_fatal
USE yomhook, ONLY: lhook, dr_hook
USE parkind1, ONLY: jprb, jpim

IMPLICIT NONE

TYPE (StrMcica), INTENT(INOUT) :: mcica_data
!   McICA data to fill
INTEGER, INTENT(IN) :: mcica_int(:)
!   Packed integers
REAL (RealK), INTENT(IN) :: mcica_real(:)
!   Packed reals

TYPE (StrSpecPack) :: pb
INTEGER :: ierr
CHARACTER (LEN=errormessagelength) :: cmessage
CHARACTER (LEN=*), PARAMETER :: RoutineName = 'UNPACK_MCICA_DATA'

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName, zhook_in, zhook_handle)

! Check the header before touching mcica_data.
IF (SIZE(mcica_int) < 1) THEN
  ierr = i_err_fatal
  cmessage = 'Packed McICA data has no integers: check that the ' // &
    'full arrays from pack_mcica_data (get_mcica) were passed on.'
  CALL ereport(ModuleName//':'//RoutineName, ierr, cmessage)
END IF
IF (mcica_int(1) /= ip_mcica_pack_version) THEN
  ierr = i_err_fatal
  WRITE(cmessage, '(2(A,I0),A)') 'Packed McICA data has layout ' // &
    'version ', mcica_int(1), ', this SOCRATES expects ', &
    ip_mcica_pack_version, ': pack and unpack with the same SOCRATES ' // &
    'version.'
  CALL ereport(ModuleName//':'//RoutineName, ierr, cmessage)
END IF

CALL deallocate_mcica_data(mcica_data)

ALLOCATE(pb%ints(SIZE(mcica_int)))
ALLOCATE(pb%reals(SIZE(mcica_real)))
ALLOCATE(pb%logs(0))
pb%ints = mcica_int
pb%reals = mcica_real

CALL spec_pack_begin(pb, ip_spec_pack_unpack)
CALL mcica_pack_walk(pb, mcica_data)
CALL spec_pack_end(pb, RoutineName)

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName, zhook_out, zhook_handle)

END SUBROUTINE unpack_mcica_data
!------------------------------------------------------------------------------
SUBROUTINE mcica_pack_walk(pb, mcica_data)

! Visit every component of the McICA data in a fixed order, counting,
! packing or unpacking it according to pb%i_mode. Every component of
! StrMcica must appear here exactly once.

USE def_spectrum, ONLY: StrSpecPack, spec_pack_field

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
TYPE (StrMcica), INTENT(INOUT) :: mcica_data
!   McICA data to pack or fill

INTEGER :: i_version

! Header (checked by unpack_mcica_data before the walk)
i_version = ip_mcica_pack_version
CALL spec_pack_field(pb, i_version)

CALL spec_pack_field(pb, mcica_data%n_subcol_gen)
CALL spec_pack_field(pb, mcica_data%n_subcol_req_single)
CALL spec_pack_field(pb, mcica_data%n_subcol_req_optimal)
CALL spec_pack_field(pb, mcica_data%ipph)
CALL spec_pack_field(pb, mcica_data%n1)
CALL spec_pack_field(pb, mcica_data%n2)
CALL spec_pack_field(pb, mcica_data%lw_subcol_reorder_single)
CALL spec_pack_field(pb, mcica_data%lw_subcol_reorder_optimal)
CALL spec_pack_field(pb, mcica_data%sw_subcol_k)
CALL spec_pack_field(pb, mcica_data%lw_subcol_k)
CALL spec_pack_field(pb, mcica_data%xcw)

END SUBROUTINE mcica_pack_walk
!------------------------------------------------------------------------------

END MODULE def_mcica
