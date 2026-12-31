! *****************************COPYRIGHT*******************************
! (C) Crown copyright Met Office. All rights reserved.
! For further details please refer to the file COPYRIGHT.txt
! which you should have received as part of this distribution.
! *****************************COPYRIGHT*******************************
!
! Module to declare a structure of spectral data.
!
! Description:
!   This module contains the heirarchical declaration of structures
!   of spectral data, and serial routines to pack a spectrum into
!   plain integer, real and logical arrays and unpack it again (so that
!   a host model can read a spectral file on one process and send the
!   data to the others with its own communication library).
!
!------------------------------------------------------------------------------
! CAUTION - A new component of StrSpecData (or of its sub-types) must be
!           added to allocate_spectrum, deallocate_spectrum and the
!           pack/unpack walker spec_pack_walk below. The packed layout
!           is self-describing (allocation status and bounds of each
!           array are stored), so host models that use pack_spectrum /
!           unpack_spectrum need no changes. The UM's own broadcast in
!           setup_spectra_mod must be updated by hand until it adopts
!           these routines.
!------------------------------------------------------------------------------
MODULE def_spectrum

USE realtype_rd, ONLY: RealK

IMPLICIT NONE

CHARACTER (LEN=*), PARAMETER, PRIVATE :: ModuleName = 'DEF_SPECTRUM'

INTEGER, PARAMETER :: n_dim = 42
!   Number of dimensions in StrSpecDim
INTEGER, PARAMETER :: n_int = 19
!   Number of (non-allocatable) integers
INTEGER, PARAMETER :: n_real = 1
!   Number of (non-allocatable) reals
INTEGER, PARAMETER :: n_log = 1
!   Number of (non-allocatable) logicals

TYPE StrSpecDim
  INTEGER :: nd_alloc_int = n_int
!   Size allocated for all integers
  INTEGER :: nd_alloc_real = n_real
!   Size allocated for all reals
  INTEGER :: nd_alloc_log = n_log
!   Size allocated for all logicals
  INTEGER :: nd_type = 0
!   Size allocated for spectral blocks
  INTEGER :: nd_band = 0
!   Size allocated for spectral bands
  INTEGER :: nd_exclude = 0
!   Size allocated for excluded bands
  INTEGER :: nd_k_term = 0
!   Size allocated for k-terms
  INTEGER :: nd_species = 0
!   Size allocated for gaseous species
  INTEGER :: nd_scale_variable = 0
!   Size allocated for scaling variables
  INTEGER :: nd_continuum = 0
!   Size allocated for continua
  INTEGER :: nd_drop_type = 0
!   Size allocated for drop types
  INTEGER :: nd_ice_type = 0
!   Size allocated for ice crystal types
  INTEGER :: nd_aerosol_species = 0
!   Size allocated for aerosol species
  INTEGER :: nd_aerosol_mr = 0
!   Size allocated for aerosol mixing ratios
  INTEGER :: nd_thermal_coeff = 0
!   Size allocated for thermal coefficients
  INTEGER :: nd_cloud_parameter = 0
!   Size allocated for cloud parameters
  INTEGER :: nd_humidity = 0
!   Size allocated for humidities
  INTEGER :: nd_aod_wavel = 0
!   Number of wavelengths for aerosol optical depths
  INTEGER :: nd_phase_term = 0
!   Size allocated for terms in the phase function
  INTEGER :: nd_tmp = 0
!   Number of reference temperatures for k-terms
  INTEGER :: nd_pre = 0
!   Number of reference pressures for k-terms
  INTEGER :: nd_mix = 0
!   Number of eta for mixture absorbing species
  INTEGER :: nd_band_mix_gas = 0
!   Number of bands where mixed species exist
  INTEGER :: nd_sub_band_k = 0
!   Size allocated for spectral sub-bands for each major gas k-term
  INTEGER :: nd_k_sub_band = 0
!   Size allocated for minor gas k-terms for each spectral sub-band
  INTEGER :: nd_k_term_map = 0
!   Size allocated for k-terms in the weight_k_major array
  INTEGER :: nd_sub_band_gas = 0
!   Size allocated for spectral sub-bands in each band
  INTEGER :: nd_sub_band = 0
!   Size allocated for total spectral sub-bands
  INTEGER :: nd_var_band = 0
!   Size allocated for varying spectral sub-bands
  INTEGER :: nd_times = 0
!   Size allocated for times (for spectral variability)
  INTEGER :: nd_var_band_times = 0
!   Size allocated for times for specifying varying sub-bands
  INTEGER :: nd_sub_band_times = 0
!   Size allocated for times for specifying all sub-bands
  INTEGER :: nd_cont = 0
!   Size allocated for generalised continua
  INTEGER :: nd_t_lookup_cont = 0
!   Number of temperatures in generalised continuum look-up tables
  INTEGER :: nd_k_term_cont = 0
!   Size allocated for continuum k-terms
  INTEGER :: nd_k_term_cont_ses = 0
!   Size allocated for Sun-Edwards-Slingo continuum k-terms
  INTEGER :: nd_species_sb = 0
!   Size allocated for gaseous species with self-broadening
  INTEGER :: nd_gas_frac = 0
!   Size allocated for gas fractions (for self-broadening)
  INTEGER :: nd_pathway = 0
!   Number of reaction pathways for photolysis rates
  INTEGER :: nd_t_lookup_photol = 0
!   Number of temperatures in quantum yield look-up tables
  INTEGER :: nd_wl_lookup_photol = 0
!   Number of wavelengths in quantum yield look-up tables
  INTEGER :: nd_t_lookup_gas = 0
!   Number of temperatures in gas k-term look-up tables
END TYPE StrSPecDim


TYPE StrSpecBasic
  LOGICAL, ALLOCATABLE      :: l_present(:)
!   Blocks of spectral data in the file
  INTEGER                   :: n_band = 0
!   Number of spectral bands used
  REAL (RealK), ALLOCATABLE :: wavelength_long(:)
!   Lower wavelength limits for the band
  REAL (RealK), ALLOCATABLE :: wavelength_short(:)
!   Higher wavelengths limits for the band
  INTEGER, ALLOCATABLE      :: n_band_exclude(:)
!   Number of exclusions from each band
  INTEGER, ALLOCATABLE      :: index_exclude(:, :)
!   List of excluded bands within each region
END TYPE StrSpecBasic


TYPE StrSpecSolar
  REAL (RealK), ALLOCATABLE :: solar_flux_band(:)
!   Fraction of the solar spectrum in each band
  REAL (RealK), ALLOCATABLE :: solar_flux_band_ses(:, :)
!   Fraction of the solar spectrum for each k-term
  REAL (RealK), ALLOCATABLE :: weight_blue(:)
!   Fraction of the surface flux designated as "blue" in each band
END TYPE StrSpecSolar


TYPE StrSpecRayleigh
  INTEGER :: i_rayleigh_scheme = 0
!   Type of Rayleigh scattering
  REAL (RealK), ALLOCATABLE :: rayleigh_coeff(:)
!   Rayleigh scattering coefficients in each band for total gas
  INTEGER :: n_gas_rayleigh = 0
!   Total number of Rayleigh scattering gases
  INTEGER, ALLOCATABLE      :: index_rayleigh(:)
!   Index of gases for which Rayleigh scattering coefficients are tabulated
  REAL (RealK), ALLOCATABLE :: rayleigh_coeff_gas(:, :)
!   Rayleigh scattering coefficients for each gas in each band
END TYPE StrSpecRayleigh


TYPE StrSpecGasLookup
  INTEGER :: nd_k_term = 0
!   Size allocated for k-terms in P-T look-up table
  INTEGER :: nd_k_term_sb = 0
!   Size allocated for k-terms in self-broadening look-up table
  INTEGER :: nd_k_term_t = 0
!   Size allocated for k-terms in temperature look-up tables
  REAL (RealK), ALLOCATABLE :: k(:, :, :)
!   Absorption coefficients for P-T look-up table
  REAL (RealK), ALLOCATABLE :: k_sb(:, :, :, :)
!   Absorption coefficients for self-broadening look-up table
  REAL (RealK), ALLOCATABLE :: k_t(:, :)
!   Absorption coefficients for temperature look-up tables
END TYPE StrSpecGasLookup


TYPE StrSpecGasSubBand
  INTEGER :: nd_sub_band = 0
!   Size allocated for spectral sub-bands
  INTEGER, ALLOCATABLE      :: k(:)
!   Gas k-term associated with each sub-band
  REAL (RealK), ALLOCATABLE :: w(:)
!   Sub-band weights
  REAL (RealK), ALLOCATABLE :: wavelength(:, :)
!   Wavelength limits for sub-bands
END TYPE StrSpecGasSubBand


TYPE StrSpecGas
  INTEGER  :: n_absorb = 0
!   Total number of gaseous absorbers
  INTEGER  :: n_absorb_sb = 0
!   Number of gaseous absorbers with self-broadening
  INTEGER  :: n_gas_frac = 0
!   Number of gas fractions in look-up table
  INTEGER, ALLOCATABLE      :: n_band_absorb(:)
!   Number of gaseous absorbers in each band
  INTEGER, ALLOCATABLE      :: index_absorb(:, :)
!   Number of gaseous absorbers
  INTEGER, ALLOCATABLE      :: index_sb(:)
!   Index of gases in self-broadening arrays
  INTEGER, ALLOCATABLE      :: type_absorb(:)
!   Actual types of each gas in the spectral file
  INTEGER, ALLOCATABLE      :: n_mix_gas(:)
!   Number of mixed gases in a band
  INTEGER, ALLOCATABLE      :: index_mix_gas(:, :)
!   Index of mixed absorbers in each band
  INTEGER, ALLOCATABLE      :: num_mix(:)
!   Number of binary parameter for interpolation of absorption
!   coefficient for mixture of two species
  INTEGER, ALLOCATABLE      :: mix_gas_band(:)
!   Sequence band number (not real band number) of mixed species
  INTEGER, ALLOCATABLE      :: num_ref_p(:, :)
!   Number of reference pressures
  INTEGER, ALLOCATABLE      :: num_ref_t(:, :)
!   Number of reference temperatures
  INTEGER, ALLOCATABLE      :: i_band_k(:, :)
!   Number of k-terms in each band for each gas
  INTEGER, ALLOCATABLE      :: i_band_k_ses(:)
!   Number of k-terms in band for each gas
  INTEGER, ALLOCATABLE      :: i_scale_k(:, :)
!   Type of scaling applied to each k-term
  INTEGER, ALLOCATABLE      :: i_scale_fnc(:, :)
!   Type of scaling function
  INTEGER, ALLOCATABLE      :: i_scat(:, :, :)
!   Method of scattering treatment for each k-term
  INTEGER, ALLOCATABLE      :: i_overlap(:)
!   Method of gas overlap treatment for each band

  LOGICAL, ALLOCATABLE      :: l_self_broadening(:)
!   Flag for self-broadening of gaseous absorbers

  REAL (RealK), ALLOCATABLE :: k(:, :, :)
!   Absorption coefficients of k-terms
  REAL (RealK), ALLOCATABLE :: w(:, :, :)
!   Weights for k-terms
  REAL (RealK), ALLOCATABLE :: scale(:, :, :, :)
!   Scaling parameters for each absorber and term
  REAL (RealK), ALLOCATABLE :: p_ref(:, :)
!   Reference pressures for scaling functions
  REAL (RealK), ALLOCATABLE :: t_ref(:, :)
!   Reference temperatures for scaling functions

  REAL (RealK), ALLOCATABLE :: p_lookup(:)
  REAL (RealK), ALLOCATABLE :: t_lookup(:, :)
  REAL (RealK), ALLOCATABLE :: gf_lookup(:)
  REAL (RealK), ALLOCATABLE :: w_ses(:, :)
  REAL (RealK), ALLOCATABLE :: k_mix_gas(:, :, :, :, :)
!   Absorption coefficients for mixture species
  REAL (RealK), ALLOCATABLE :: f_mix(:)
!   Mixing ratio of mixed absorber amount

  TYPE (StrSpecGasLookup), ALLOCATABLE :: lookup(:, :)
!   Absorption coefficients for look-up tables

  INTEGER, ALLOCATABLE :: n_t_lookup_gas(:)
  REAL (RealK), ALLOCATABLE :: t_lookup_gas(:, :)
!   Temperature lookup tables

  LOGICAL, ALLOCATABLE      :: l_doppler(:)
!   Flag for Doppler broadening for each species
  REAL (RealK), ALLOCATABLE :: doppler_cor(:)
!   Doppler correction terms

  INTEGER, ALLOCATABLE      :: n_sub_band_gas(:, :)
!   Number of sub-bands to map gas k-terms to wavelength

  TYPE (StrSpecGasSubBand), ALLOCATABLE :: sub_band(:, :)
!   Weights and wavelength limits for gas sub-bands
END TYPE StrSpecGas


TYPE StrSpecPlanck
  INTEGER                   :: n_deg_fit = 0
!   Degree of the fit to the Planckian function
  REAL (RealK), ALLOCATABLE :: thermal_coeff(:, :)
!   Coefficients in polynomial fit to source function
  REAL (RealK), ALLOCATABLE :: theta_planck_tbl(:)
!   Temperatures at which the band-integrated Planck function
!   has been evaluated.
  REAL (RealK)              :: t_ref_planck
!   Reference temperature for the Plackian function
  LOGICAL                   :: l_planck_tbl = .FALSE.
!   Flag for using a look-up table instead of a polynomial
END TYPE StrSpecPlanck


TYPE StrSpecCont
  INTEGER, ALLOCATABLE      :: n_band_continuum(:)
!   Number of continua in each band
  INTEGER, ALLOCATABLE      :: index_continuum(:, :)
!   List of continua in each band
  INTEGER                   :: index_water = 0
!   Index of water vapour of continua in each band
  INTEGER, ALLOCATABLE      :: i_scale_fnc_cont(:, :)
!   Types of scaling functions for continua

  REAL (RealK), ALLOCATABLE :: k_cont(:, :)
!   Absorption coefficients for continuum absorption
  REAL (RealK), ALLOCATABLE :: scale_cont(:, :, :)
!   Reference temperature for the Plackian function
  REAL (RealK), ALLOCATABLE :: p_ref_cont(:, :)
!   Reference pressures for continuum scaling functions
  REAL (RealK), ALLOCATABLE :: t_ref_cont(:, :)
!   Reference temperatures for continuum scaling functions
  REAL (RealK), ALLOCATABLE :: k_cont_ses(:, :, :, :)
  REAL (RealK), ALLOCATABLE :: k_h2oc(:, :, :, :)
!   Absorption coefficient for water vapour continuum
END TYPE StrSpecCont


TYPE StrSpecContGen
  INTEGER                   :: n_cont = 0
!   Number of continua
  INTEGER, ALLOCATABLE      :: n_band_cont(:)
!   Number of active continua in each band
  INTEGER, ALLOCATABLE      :: index_cont(:, :)
!   Indices of active continua in each band
  INTEGER, ALLOCATABLE      :: index_cont_gas_1(:)
!   Indices of first gas in continuum gas pair
  INTEGER, ALLOCATABLE      :: index_cont_gas_2(:)
!   Indices of second gas in continuum gas pair
  INTEGER, ALLOCATABLE      :: i_band_k_cont(:, :)
!   Number of continuum k-terms for each continuum
  INTEGER, ALLOCATABLE      :: i_cont_overlap_band(:, :)
!   Continuum overlap assumption for each continuum in each band
  INTEGER, ALLOCATABLE      :: i_scat_cont(:, :, :)
!   Method of scattering treatment for each continuum k-term
  LOGICAL, ALLOCATABLE      :: l_cont_major(:)
!   Flag for continuum being the major absorber in each band

  REAL (RealK), ALLOCATABLE :: k_cont(:, :, :)
!   Absorption coefficients of k-terms at tau = 1
  REAL (RealK), ALLOCATABLE :: w_cont(:, :, :)
!   Weights of continuum k-terms
  INTEGER                   :: n_t_lookup_cont = 0
!   Number of temperatures in look-up table
  REAL (RealK), ALLOCATABLE :: t_lookup_cont(:)
!   Temperatures in continuum look-up table
  REAL (RealK), ALLOCATABLE :: k_lookup_cont(:, :, :, :)
!   Continuum k-coefficient look-up table
END TYPE StrSpecContGen


TYPE StrSpecDrop
  LOGICAL, ALLOCATABLE      :: l_drop_type(:)
!   Flags for types of droplets present
  INTEGER, ALLOCATABLE      :: i_drop_parm(:)
!   Form of parametrization for each type of droplet
  INTEGER, ALLOCATABLE      :: n_phf(:)
!   Number of moments of the phase fuction fitted (N. B. This
!   array is not set for parametrizations which are implicitly
!   restricted to the asymmetry.)

  REAL (RealK), ALLOCATABLE :: parm_list(:, :, :)
!   Parameters used to fit the optical properties of droplets
  REAL (RealK), ALLOCATABLE :: parm_min_dim(:)
!   Minimum dimension permissible in the parametrization
  REAL (RealK), ALLOCATABLE :: parm_max_dim(:)
!   Maximum dimension permissible in the parametrization
END TYPE StrSpecDrop


TYPE StrSpecAerosol
  LOGICAL, ALLOCATABLE      :: l_aero_spec(:)
!   Flags for species of aerosol present

  INTEGER                   :: n_aerosol = 0
!   Number of aerosol species present in spectral file
  INTEGER                   :: n_aerosol_mr = 0
!   Number of aerosol species present in mixing ratio array
  INTEGER, ALLOCATABLE      :: type_aerosol(:)
!   Actual types of aerosols in the spectral file
  INTEGER, ALLOCATABLE      :: i_aerosol_parm(:)
!   Parametrization scheme used for each aerosol
  INTEGER, ALLOCATABLE      :: n_aerosol_phf_term(:)
!   Number of terms in the phase function
  INTEGER, ALLOCATABLE      :: nhumidity(:)
!   Number of values of humidity

  REAL (RealK), ALLOCATABLE :: abs(:, :, :)
!   Absortption by aerosols
  REAL (RealK), ALLOCATABLE :: scat(:, :, :)
!   Scattering by aerosols
  REAL (RealK), ALLOCATABLE :: phf_fnc(:, :, :, :)
!   Phase functions of aerosols
  REAL (RealK), ALLOCATABLE :: humidities(:, :)
!   Humdities of each component

! Fields for aerosol optical depth:
  INTEGER                   :: n_aod_wavel = 0
!   Number of wavelengths
  INTEGER, ALLOCATABLE      :: i_aod_type(:)
!   Relationship between aerosol component and type
  REAL (RealK), ALLOCATABLE :: aod_wavel(:)
!   Wavelengths for the aod
  REAL (RealK), ALLOCATABLE :: aod_abs(:, :, :)
!   Monochromatic specific absorption coefficient
  REAL (RealK), ALLOCATABLE :: aod_scat(:, :, :)
!   Monochromatic specific scattering coefficient
END TYPE StrSpecAerosol


TYPE StrSpecIce
  LOGICAL, ALLOCATABLE      :: l_ice_type(:)
!   Flags for types of ice crystals present
  INTEGER, ALLOCATABLE      :: i_ice_parm(:)
!   Form of parametrization for each type of ice crystal
  INTEGER, ALLOCATABLE      :: n_phf(:)
!   Number of moments of the phase fuction fitted

  REAL (RealK), ALLOCATABLE :: parm_list(:, :, :)
!   Parameters used to fit the optical properties of ice crystals
  REAL (RealK), ALLOCATABLE :: parm_min_dim(:)
!   Minimum dimension permissible in the parametrization
  REAL (RealK), ALLOCATABLE :: parm_max_dim(:)
!   Maximum dimension permissible in the parametrization
END TYPE StrSpecIce


TYPE StrSpecVar
  INTEGER                   :: n_sub_band = 0
!   Number of sub-bands used
  INTEGER                   :: n_var_band = 0
!   Number of varying-bands used
  INTEGER                   :: n_times = 0
!   Number of times at which the solar spectrum is given
  INTEGER                   :: n_repeat_times = 0
!   Number of times over which to periodically repeat data into the future
  INTEGER                   :: n_rayleigh_coeff = 0
!   Number of Rayleigh coefficients that vary
  INTEGER, ALLOCATABLE      :: index_sub_band(:, :)
!   Index of k-terms associated with each sub-band
  INTEGER, ALLOCATABLE      :: var_band_map(:)
!   Index of varying-band associated with each sub-band
  REAL (RealK), ALLOCATABLE :: var_band_fraction(:)
!   Fraction of varying-band associated with each sub-band
  REAL (RealK), ALLOCATABLE :: wavelength_sub_band(:, :)
!   Wavelength limits for the sub-band
  REAL (RealK), ALLOCATABLE :: weight_uv_index(:)
!   Weight of contribution to UV-index for each sub-band

  INTEGER, ALLOCATABLE      :: time(:, :)
!   Times: year, month, day of month, seconds in day
  REAL (RealK), ALLOCATABLE :: total_solar_flux(:)
!   Total solar flux in Wm-2 at 1 AU for each time
  REAL (RealK), ALLOCATABLE :: solar_flux_var_band(:, :)
!   Fraction of the solar spectrum in each varying-band for each time
  REAL (RealK), ALLOCATABLE :: solar_flux_sub_band(:, :)
!   Fraction of the solar spectrum in each sub-band for each time
  REAL (RealK), ALLOCATABLE :: rayleigh_coeff(:, :)
!   Rayleigh scattering coefficients in each sub-band for each time
END TYPE StrSpecVar


TYPE StrSpecPhotol
  LOGICAL, ALLOCATABLE      :: l_thermalise(:)
!   Indicates whether energy used for photolysis is immediately thermalised
  INTEGER                   :: n_pathway = 0
!   Number of reaction pathways for photolysis rates
  INTEGER, ALLOCATABLE      :: pathway_absorber(:)
!   Absorber index for each reaction pathway
  INTEGER, ALLOCATABLE      :: pathway_products(:)
!   Photolysis products
  INTEGER, ALLOCATABLE      :: n_t_lookup_photol(:)
!   Number of temperatures in lookup table for each pathway
  INTEGER, ALLOCATABLE      :: n_wl_lookup_photol(:)
!   Number of wavelengths in lookup table for each pathway
  INTEGER, ALLOCATABLE      :: qy_sub(:, :)
!   Mapping from sub-bands to the lookup table for each pathway
  REAL (RealK), ALLOCATABLE :: t_lookup_photol(:, :)
!   Look-up temperatures for each pathway
  REAL (RealK), ALLOCATABLE :: wl_lookup_photol(:, :)
!   Look-up wavelengths for each pathway
  REAL (RealK), ALLOCATABLE :: quantum_yield(:, :, :)
!   Quantum yield for each pathway, wavelength, and temperature
  REAL (RealK), ALLOCATABLE :: threshold_wavelength(:)
!   Wavelength corresponding to the threshold energy for each pathway
END TYPE StrSpecPhotol


TYPE StrSpecMap
  INTEGER, ALLOCATABLE      :: n_sub_band_k(:, :)
!   Number of sub-bands for each major gas k-term
  INTEGER, ALLOCATABLE      :: list_sub_band_k(:, :, :)
!   List of sub-bands for each major gas k-term
  REAL (RealK), ALLOCATABLE :: weight_sub_band_k(:, :, :)
!   Weight of sub-bands for each major gas k-term
  INTEGER, ALLOCATABLE      :: n_k_sub_band(:, :)
!   Number of minor gas k-terms for each sub-band
  INTEGER, ALLOCATABLE      :: list_k_sub_band(:, :, :)
!   List of minor gas k-terms for each sub-band
  REAL (RealK), ALLOCATABLE :: weight_k_sub_band(:, :, :)
!   Weight of minor gas k-terms for each sub-band
  REAL (RealK), ALLOCATABLE :: weight_k_major(:, :, :, :)
!   Weight of minor gas k-terms for each major gas k-term
END TYPE StrSpecMap


TYPE StrSpecData
  TYPE (StrSpecDim)               :: Dim
  TYPE (StrSpecBasic)             :: Basic
  TYPE (StrSpecSolar)             :: Solar
  TYPE (StrSpecRayleigh)          :: Rayleigh
  TYPE (StrSpecGas)               :: Gas
  TYPE (StrSpecPlanck)            :: Planck
  TYPE (StrSpecCont)              :: Cont
  TYPE (StrSpecContGen)           :: ContGen
  TYPE (StrSpecDrop)              :: Drop
  TYPE (StrSpecAerosol)           :: Aerosol
  TYPE (StrSpecIce)               :: Ice
  TYPE (StrSpecVar)               :: Var
  TYPE (StrSpecPhotol)            :: Photol
  TYPE (StrSpecMap)               :: Map
END TYPE StrSpecData


! Packing of spectral data into plain arrays (pack_spectrum and
! unpack_spectrum; also used by def_mcica for McICA data).
INTEGER, PARAMETER :: ip_spec_pack_version = 1
!   Version of the packed layout: increase it whenever spec_pack_walk
!   changes, so that data packed by another version is rejected
INTEGER, PARAMETER :: ip_spec_pack_count  = 0
!   Packing mode: count the sizes of the packed arrays
INTEGER, PARAMETER :: ip_spec_pack_fill   = 1
!   Packing mode: fill the packed arrays
INTEGER, PARAMETER :: ip_spec_pack_unpack = 2
!   Packing mode: unpack the packed arrays into the structure

INTEGER, PARAMETER, PRIVATE :: ip_type_int  = 1
INTEGER, PARAMETER, PRIVATE :: ip_type_real = 2
INTEGER, PARAMETER, PRIVATE :: ip_type_log  = 3
!   Types of packed array

TYPE StrSpecPack
  INTEGER :: i_mode = ip_spec_pack_count
!   Packing mode (ip_spec_pack_count, _fill or _unpack)
  INTEGER :: n_int = 0
!   Number of integers packed or unpacked so far
  INTEGER :: n_real = 0
!   Number of reals packed or unpacked so far
  INTEGER :: n_log = 0
!   Number of logicals packed or unpacked so far
  INTEGER, ALLOCATABLE      :: ints(:)
!   Packed integers
  REAL (RealK), ALLOCATABLE :: reals(:)
!   Packed reals
  LOGICAL, ALLOCATABLE      :: logs(:)
!   Packed logicals
END TYPE StrSpecPack

INTERFACE spec_pack_field
  MODULE PROCEDURE spec_pack_int0, spec_pack_int1, spec_pack_int2, &
                   spec_pack_int3, spec_pack_real0, spec_pack_real1, &
                   spec_pack_real2, spec_pack_real3, spec_pack_real4, &
                   spec_pack_real5, spec_pack_log0, spec_pack_log1
END INTERFACE spec_pack_field

PRIVATE :: spec_pack_int0, spec_pack_int1, spec_pack_int2, &
           spec_pack_int3, spec_pack_real0, spec_pack_real1, &
           spec_pack_real2, spec_pack_real3, spec_pack_real4, &
           spec_pack_real5, spec_pack_log0, spec_pack_log1, &
           spec_pack_next, spec_pack_alloc_info, spec_pack_walk


CONTAINS
!------------------------------------------------------------------------------
SUBROUTINE allocate_spectrum(Sp)

USE missing_data_mod, ONLY: rmdi

IMPLICIT NONE

TYPE (StrSpecData), INTENT(INOUT) :: Sp
INTEGER :: i, j
LOGICAL :: l_debug = .FALSE.

! Initialise count for integers, reals and logicals
Sp%Dim%nd_alloc_int  = n_int
Sp%Dim%nd_alloc_real = n_real
Sp%Dim%nd_alloc_log  = n_log


! Basic
IF (.NOT. ALLOCATED(Sp%Basic%l_present)) THEN
  ALLOCATE(Sp%Basic%l_present(0:Sp%Dim%nd_type))
  Sp%Basic%l_present = .FALSE.
END IF
Sp%Dim%nd_alloc_log = &
Sp%Dim%nd_alloc_log + SIZE(Sp%Basic%l_present)

IF (.NOT. ALLOCATED(Sp%Basic%wavelength_long)) &
  ALLOCATE(Sp%Basic%wavelength_long( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Basic%wavelength_long)

IF (.NOT. ALLOCATED(Sp%Basic%wavelength_short)) &
  ALLOCATE(Sp%Basic%wavelength_short( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Basic%wavelength_short)

IF (.NOT. ALLOCATED(Sp%Basic%n_band_exclude)) &
  ALLOCATE(Sp%Basic%n_band_exclude( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Basic%n_band_exclude)

IF (.NOT. ALLOCATED(Sp%Basic%index_exclude)) &
  ALLOCATE(Sp%Basic%index_exclude( Sp%Dim%nd_exclude, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Basic%index_exclude)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Basic:',Sp%Dim%nd_alloc_real

! Solar
IF (.NOT. ALLOCATED(Sp%Solar%solar_flux_band)) &
  ALLOCATE(Sp%Solar%solar_flux_band( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Solar%solar_flux_band)

IF (.NOT. ALLOCATED(Sp%Solar%solar_flux_band_ses)) &
  ALLOCATE(Sp%Solar%solar_flux_band_ses( Sp%Dim%nd_k_term, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Solar%solar_flux_band_ses)

IF (.NOT. ALLOCATED(Sp%Solar%weight_blue)) THEN
  ALLOCATE(Sp%Solar%weight_blue( Sp%Dim%nd_band ))
  Sp%Solar%weight_blue = rmdi
END IF
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Solar%weight_blue)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Solar:',Sp%Dim%nd_alloc_real

! Rayleigh
IF (.NOT. ALLOCATED(Sp%Rayleigh%rayleigh_coeff)) &
  ALLOCATE(Sp%Rayleigh%rayleigh_coeff( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Rayleigh%rayleigh_coeff)

IF (.NOT. ALLOCATED(Sp%Rayleigh%index_rayleigh)) &
  ALLOCATE(Sp%Rayleigh%index_rayleigh( Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Rayleigh%index_rayleigh)

IF (.NOT. ALLOCATED(Sp%Rayleigh%rayleigh_coeff_gas)) &
  ALLOCATE(Sp%Rayleigh%rayleigh_coeff_gas( Sp%Dim%nd_species, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Rayleigh%rayleigh_coeff_gas)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Rayleigh:',Sp%Dim%nd_alloc_real

! Gas
IF (.NOT. ALLOCATED(Sp%Gas%n_band_absorb)) &
  ALLOCATE(Sp%Gas%n_band_absorb( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%n_band_absorb)

IF (.NOT. ALLOCATED(Sp%Gas%index_absorb)) &
  ALLOCATE(Sp%Gas%index_absorb( Sp%Dim%nd_species, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%index_absorb)

IF (.NOT. ALLOCATED(Sp%Gas%index_sb)) THEN
  ALLOCATE(Sp%Gas%index_sb( Sp%Dim%nd_species ))
  Sp%Gas%index_sb=0
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%index_sb)

IF (.NOT. ALLOCATED(Sp%Gas%type_absorb)) &
  ALLOCATE(Sp%Gas%type_absorb( Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%type_absorb)

IF (.NOT. ALLOCATED(Sp%Gas%n_mix_gas)) &
  ALLOCATE(Sp%Gas%n_mix_gas( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%n_mix_gas)

IF (.NOT. ALLOCATED(Sp%Gas%index_mix_gas)) &
  ALLOCATE(Sp%Gas%index_mix_gas( 2, Sp%Dim%nd_band_mix_gas ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%index_mix_gas)

IF (.NOT. ALLOCATED(Sp%Gas%num_mix)) &
  ALLOCATE(Sp%Gas%num_mix( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%num_mix)

IF (.NOT. ALLOCATED(Sp%Gas%mix_gas_band)) &
  ALLOCATE(Sp%Gas%mix_gas_band( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%mix_gas_band)

IF (.NOT. ALLOCATED(Sp%Gas%num_ref_p)) &
  ALLOCATE(Sp%Gas%num_ref_p( Sp%Dim%nd_species, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%num_ref_p)

IF (.NOT. ALLOCATED(Sp%Gas%num_ref_t)) &
  ALLOCATE(Sp%Gas%num_ref_t( Sp%Dim%nd_species, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%num_ref_t)

IF (.NOT. ALLOCATED(Sp%Gas%i_band_k)) THEN
  ALLOCATE(Sp%Gas%i_band_k( Sp%Dim%nd_band, Sp%Dim%nd_species ))
  Sp%Gas%i_band_k=0
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%i_band_k)

IF (.NOT. ALLOCATED(Sp%Gas%i_band_k_ses)) THEN
  ALLOCATE(Sp%Gas%i_band_k_ses( Sp%Dim%nd_band ))
  Sp%Gas%i_band_k_ses=0
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%i_band_k_ses)

IF (.NOT. ALLOCATED(Sp%Gas%i_scale_k)) &
  ALLOCATE(Sp%Gas%i_scale_k( Sp%Dim%nd_band, Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%i_scale_k)

IF (.NOT. ALLOCATED(Sp%Gas%i_scale_fnc)) &
  ALLOCATE(Sp%Gas%i_scale_fnc( Sp%Dim%nd_band, Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%i_scale_fnc)

IF (.NOT. ALLOCATED(Sp%Gas%i_scat)) &
  ALLOCATE(Sp%Gas%i_scat( Sp%Dim%nd_k_term, Sp%Dim%nd_band, Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%i_scat)

IF (.NOT. ALLOCATED(Sp%Gas%i_overlap)) &
  ALLOCATE(Sp%Gas%i_overlap( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%i_overlap)

IF (.NOT. ALLOCATED(Sp%Gas%l_self_broadening)) THEN
  ALLOCATE(Sp%Gas%l_self_broadening( Sp%Dim%nd_species ))
  Sp%Gas%l_self_broadening=.FALSE.
END IF
Sp%Dim%nd_alloc_log = &
Sp%Dim%nd_alloc_log + SIZE(Sp%Gas%l_self_broadening)

IF (.NOT. ALLOCATED(Sp%Gas%k)) &
  ALLOCATE(Sp%Gas%k( Sp%Dim%nd_k_term, Sp%Dim%nd_band, Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%k)

IF (.NOT. ALLOCATED(Sp%Gas%w)) &
  ALLOCATE(Sp%Gas%w( Sp%Dim%nd_k_term, Sp%Dim%nd_band, Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%w)

IF (.NOT. ALLOCATED(Sp%Gas%scale)) &
  ALLOCATE(Sp%Gas%scale( Sp%Dim%nd_scale_variable, Sp%Dim%nd_k_term, &
                         Sp%Dim%nd_band, Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%scale)
IF (l_debug) WRITE(*,'(a,i0)') 'Sp%Gas%scale:',SIZE(Sp%Gas%scale)

IF (.NOT. ALLOCATED(Sp%Gas%p_ref)) &
  ALLOCATE(Sp%Gas%p_ref( Sp%Dim%nd_species, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%p_ref)

IF (.NOT. ALLOCATED(Sp%Gas%t_ref)) &
  ALLOCATE(Sp%Gas%t_ref( Sp%Dim%nd_species, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%t_ref)

IF (.NOT. ALLOCATED(Sp%Gas%p_lookup)) &
  ALLOCATE(Sp%Gas%p_lookup( Sp%Dim%nd_pre ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%p_lookup)

IF (.NOT. ALLOCATED(Sp%Gas%t_lookup)) &
  ALLOCATE(Sp%Gas%t_lookup( Sp%Dim%nd_tmp, Sp%Dim%nd_pre ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%t_lookup)

IF (.NOT. ALLOCATED(Sp%Gas%gf_lookup)) &
  ALLOCATE(Sp%Gas%gf_lookup( Sp%Dim%nd_gas_frac ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%gf_lookup)

IF (.NOT. ALLOCATED(Sp%Gas%lookup)) &
  ALLOCATE(Sp%Gas%lookup( Sp%Dim%nd_species, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%lookup)*3

IF (l_debug) WRITE(*,'(a,i0)') 'Size before lookup:',Sp%Dim%nd_alloc_real
DO i=1, Sp%Dim%nd_band
  DO j=1, Sp%Dim%nd_species
    IF (.NOT. ALLOCATED(Sp%Gas%lookup(j, i)%k)) &
      ALLOCATE(Sp%Gas%lookup(j, i)%k( Sp%Dim%nd_tmp, Sp%Dim%nd_pre, &
                                      Sp%Gas%lookup(j, i)%nd_k_term ))
    Sp%Dim%nd_alloc_real = &
    Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%lookup(j, i)%k)

    IF (.NOT. ALLOCATED(Sp%Gas%lookup(j, i)%k_sb)) &
      ALLOCATE(Sp%Gas%lookup(j, i)%k_sb( Sp%Dim%nd_tmp, Sp%Dim%nd_pre, &
                                         Sp%Dim%nd_gas_frac, &
                                         Sp%Gas%lookup(j, i)%nd_k_term_sb ))
    Sp%Dim%nd_alloc_real = &
    Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%lookup(j, i)%k_sb)

    IF (.NOT. ALLOCATED(Sp%Gas%lookup(j, i)%k_t)) &
      ALLOCATE(Sp%Gas%lookup(j, i)%k_t( Sp%Dim%nd_t_lookup_gas, &
                                        Sp%Gas%lookup(j, i)%nd_k_term_t ))
    Sp%Dim%nd_alloc_real = &
    Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%lookup(j, i)%k_t)
  END DO
END DO
IF (l_debug) WRITE(*,'(a,i0)') 'Size after lookup:',Sp%Dim%nd_alloc_real

IF (.NOT. ALLOCATED(Sp%Gas%w_ses)) &
  ALLOCATE(Sp%Gas%w_ses( Sp%Dim%nd_k_term, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%w_ses)
IF (l_debug) WRITE(*,'(a,i0)') 'Sp%Gas%w_ses:',SIZE(Sp%Gas%w_ses)

IF (.NOT. ALLOCATED(Sp%Gas%k_mix_gas)) &
  ALLOCATE(Sp%Gas%k_mix_gas( Sp%Dim%nd_pre, Sp%Dim%nd_tmp, Sp%Dim%nd_mix, &
                             Sp%Dim%nd_k_term, Sp%Dim%nd_band_mix_gas ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%k_mix_gas)
IF (l_debug) WRITE(*,'(a,i0)') 'Sp%Gas%k_mix_gas:',SIZE(Sp%Gas%k_mix_gas)

IF (.NOT. ALLOCATED(Sp%Gas%f_mix)) &
  ALLOCATE(Sp%Gas%f_mix( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%f_mix)

IF (.NOT. ALLOCATED(Sp%Gas%n_t_lookup_gas)) THEN
  ALLOCATE(Sp%Gas%n_t_lookup_gas( Sp%Dim%nd_species ))
  Sp%Gas%n_t_lookup_gas = 0
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%n_t_lookup_gas)

IF (.NOT. ALLOCATED(Sp%Gas%t_lookup_gas)) &
  ALLOCATE(Sp%Gas%t_lookup_gas( Sp%Dim%nd_t_lookup_gas, Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%t_lookup_gas)

IF (.NOT. ALLOCATED(Sp%Gas%l_doppler)) THEN
  ALLOCATE(Sp%Gas%l_doppler( Sp%Dim%nd_species ))
  Sp%Gas%l_doppler = .FALSE.
END IF
Sp%Dim%nd_alloc_log = &
Sp%Dim%nd_alloc_log + SIZE(Sp%Gas%l_doppler)

IF (.NOT. ALLOCATED(Sp%Gas%doppler_cor)) &
  ALLOCATE(Sp%Gas%doppler_cor( Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%doppler_cor)

IF (.NOT. ALLOCATED(Sp%Gas%n_sub_band_gas)) THEN
  ALLOCATE(Sp%Gas%n_sub_band_gas( Sp%Dim%nd_band, Sp%Dim%nd_species ))
  Sp%Gas%n_sub_band_gas = 1
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%n_sub_band_gas)

IF (.NOT. ALLOCATED(Sp%Gas%sub_band)) &
  ALLOCATE(Sp%Gas%sub_band( Sp%Dim%nd_band, Sp%Dim%nd_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%sub_band)

IF (l_debug) WRITE(*,'(a,i0)') 'Size before sub-band:',Sp%Dim%nd_alloc_real
DO j=1, Sp%Dim%nd_species
  DO i=1, Sp%Dim%nd_band
    IF (.NOT. ALLOCATED(Sp%Gas%sub_band(i, j)%k)) THEN
      ALLOCATE(Sp%Gas%sub_band(i, j)%k( Sp%Gas%sub_band(i, j)%nd_sub_band ))
      Sp%Gas%sub_band(i, j)%k = 0
    END IF
    Sp%Dim%nd_alloc_int = &
    Sp%Dim%nd_alloc_int + SIZE(Sp%Gas%sub_band(i, j)%k)

    IF (.NOT. ALLOCATED(Sp%Gas%sub_band(i, j)%w)) &
      ALLOCATE(Sp%Gas%sub_band(i, j)%w( Sp%Gas%sub_band(i, j)%nd_sub_band ))
    Sp%Dim%nd_alloc_real = &
    Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%sub_band(i, j)%w)

    IF (.NOT. ALLOCATED(Sp%Gas%sub_band(i, j)%wavelength)) &
      ALLOCATE(Sp%Gas%sub_band(i, j)%wavelength( 2, &
                                        Sp%Gas%sub_band(i, j)%nd_sub_band ))
    Sp%Dim%nd_alloc_real = &
    Sp%Dim%nd_alloc_real + SIZE(Sp%Gas%sub_band(i, j)%wavelength)
  END DO
END DO
IF (l_debug) WRITE(*,'(a,i0)') 'Size after sub-band:',Sp%Dim%nd_alloc_real

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Gas:',Sp%Dim%nd_alloc_real

! Planck
IF (.NOT. ALLOCATED(Sp%Planck%thermal_coeff)) &
  ALLOCATE(Sp%Planck%thermal_coeff( 0:Sp%Dim%nd_thermal_coeff-1, &
                                    Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Planck%thermal_coeff)

IF (.NOT. ALLOCATED(Sp%Planck%theta_planck_tbl)) &
  ALLOCATE(Sp%Planck%theta_planck_tbl( 0:Sp%Dim%nd_thermal_coeff-1 ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Planck%theta_planck_tbl)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Planck:',Sp%Dim%nd_alloc_real

! Cont
IF (.NOT. ALLOCATED(Sp%Cont%n_band_continuum)) &
  ALLOCATE(Sp%Cont%n_band_continuum( Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Cont%n_band_continuum)

IF (.NOT. ALLOCATED(Sp%Cont%index_continuum)) &
  ALLOCATE(Sp%Cont%index_continuum( Sp%Dim%nd_band, Sp%Dim%nd_continuum ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Cont%index_continuum)

IF (.NOT. ALLOCATED(Sp%Cont%i_scale_fnc_cont)) &
  ALLOCATE(Sp%Cont%i_scale_fnc_cont( Sp%Dim%nd_band, Sp%Dim%nd_continuum ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Cont%i_scale_fnc_cont)

IF (.NOT. ALLOCATED(Sp%Cont%k_cont)) &
  ALLOCATE(Sp%Cont%k_cont( Sp%Dim%nd_band, Sp%Dim%nd_continuum ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Cont%k_cont)

IF (.NOT. ALLOCATED(Sp%Cont%scale_cont)) &
  ALLOCATE(Sp%Cont%scale_cont( Sp%Dim%nd_scale_variable, &
                               Sp%Dim%nd_band, Sp%Dim%nd_continuum ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Cont%scale_cont)

IF (.NOT. ALLOCATED(Sp%Cont%p_ref_cont)) &
  ALLOCATE(Sp%Cont%p_ref_cont( Sp%Dim%nd_continuum, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Cont%p_ref_cont)

IF (.NOT. ALLOCATED(Sp%Cont%t_ref_cont)) &
  ALLOCATE(Sp%Cont%t_ref_cont( Sp%Dim%nd_continuum, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Cont%t_ref_cont)

IF (.NOT. ALLOCATED(Sp%Cont%k_cont_ses)) &
  ALLOCATE(Sp%Cont%k_cont_ses( Sp%Dim%nd_k_term_cont_ses, Sp%Dim%nd_tmp, &
                               Sp%Dim%nd_band, Sp%Dim%nd_continuum ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Cont%k_cont_ses)

IF (.NOT. ALLOCATED(Sp%Cont%k_h2oc)) &
  ALLOCATE(Sp%Cont%k_h2oc( Sp%Dim%nd_pre, Sp%Dim%nd_tmp, &
                           Sp%Dim%nd_k_term_cont_ses, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Cont%k_h2oc)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Cont:',Sp%Dim%nd_alloc_real

! Generalised continuum
IF (.NOT. ALLOCATED(Sp%ContGen%n_band_cont)) THEN
  ALLOCATE(Sp%ContGen%n_band_cont( Sp%Dim%nd_band ))
  Sp%ContGen%n_band_cont=0
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%ContGen%n_band_cont)

IF (.NOT. ALLOCATED(Sp%ContGen%index_cont)) &
  ALLOCATE(Sp%ContGen%index_cont( Sp%Dim%nd_cont, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%ContGen%index_cont)

IF (.NOT. ALLOCATED(Sp%ContGen%index_cont_gas_1)) &
  ALLOCATE(Sp%ContGen%index_cont_gas_1( Sp%Dim%nd_cont ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%ContGen%index_cont_gas_1)

IF (.NOT. ALLOCATED(Sp%ContGen%index_cont_gas_2)) &
  ALLOCATE(Sp%ContGen%index_cont_gas_2( Sp%Dim%nd_cont ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%ContGen%index_cont_gas_2)

IF (.NOT. ALLOCATED(Sp%ContGen%i_band_k_cont)) THEN
  ALLOCATE(Sp%ContGen%i_band_k_cont( Sp%Dim%nd_band, Sp%Dim%nd_cont ))
  Sp%ContGen%i_band_k_cont=0
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%ContGen%i_band_k_cont)

IF (.NOT. ALLOCATED(Sp%ContGen%i_cont_overlap_band)) THEN
  ALLOCATE(Sp%ContGen%i_cont_overlap_band( Sp%Dim%nd_band, Sp%Dim%nd_cont ))
  Sp%ContGen%i_cont_overlap_band=0
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%ContGen%i_cont_overlap_band)

IF (.NOT. ALLOCATED(Sp%ContGen%i_scat_cont)) &
  ALLOCATE(Sp%ContGen%i_scat_cont( Sp%Dim%nd_k_term_cont, Sp%Dim%nd_band, &
                                   Sp%Dim%nd_cont ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%ContGen%i_scat_cont)

IF (.NOT. ALLOCATED(Sp%ContGen%l_cont_major)) THEN
  ALLOCATE(Sp%ContGen%l_cont_major( Sp%Dim%nd_band ))
  Sp%ContGen%l_cont_major=.FALSE.
END IF
Sp%Dim%nd_alloc_log = &
Sp%Dim%nd_alloc_log + SIZE(Sp%ContGen%l_cont_major)

IF (.NOT. ALLOCATED(Sp%ContGen%k_cont)) &
  ALLOCATE(Sp%ContGen%k_cont( Sp%Dim%nd_k_term_cont, Sp%Dim%nd_band, &
                              Sp%Dim%nd_cont ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%ContGen%k_cont)

IF (.NOT. ALLOCATED(Sp%ContGen%w_cont)) &
  ALLOCATE(Sp%ContGen%w_cont( Sp%Dim%nd_k_term_cont, Sp%Dim%nd_band, &
                              Sp%Dim%nd_cont ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%ContGen%w_cont)

IF (.NOT. ALLOCATED(Sp%ContGen%t_lookup_cont)) &
  ALLOCATE(Sp%ContGen%t_lookup_cont( Sp%Dim%nd_t_lookup_cont ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%ContGen%t_lookup_cont)

IF (.NOT. ALLOCATED(Sp%ContGen%k_lookup_cont)) &
  ALLOCATE(Sp%ContGen%k_lookup_cont( Sp%Dim%nd_t_lookup_cont, &
                                     Sp%Dim%nd_k_term_cont, &
                                     Sp%Dim%nd_cont, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%ContGen%k_lookup_cont)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after ContGen:',Sp%Dim%nd_alloc_real

! Drop
IF (.NOT. ALLOCATED(Sp%Drop%l_drop_type)) THEN
  ALLOCATE(Sp%Drop%l_drop_type( Sp%Dim%nd_drop_type ))
  Sp%Drop%l_drop_type = .FALSE.
END IF
Sp%Dim%nd_alloc_log = &
Sp%Dim%nd_alloc_log + SIZE(Sp%Drop%l_drop_type)

IF (.NOT. ALLOCATED(Sp%Drop%i_drop_parm)) &
  ALLOCATE(Sp%Drop%i_drop_parm( Sp%Dim%nd_drop_type ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Drop%i_drop_parm)

IF (.NOT. ALLOCATED(Sp%Drop%n_phf)) &
  ALLOCATE(Sp%Drop%n_phf( Sp%Dim%nd_drop_type ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Drop%n_phf)

IF (.NOT. ALLOCATED(Sp%Drop%parm_list)) &
  ALLOCATE(Sp%Drop%parm_list( Sp%Dim%nd_cloud_parameter, Sp%Dim%nd_band, &
                              Sp%Dim%nd_drop_type ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Drop%parm_list)

IF (.NOT. ALLOCATED(Sp%Drop%parm_min_dim)) &
  ALLOCATE(Sp%Drop%parm_min_dim( Sp%Dim%nd_drop_type ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Drop%parm_min_dim)

IF (.NOT. ALLOCATED(Sp%Drop%parm_max_dim)) &
  ALLOCATE(Sp%Drop%parm_max_dim( Sp%Dim%nd_drop_type ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Drop%parm_max_dim)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Drop:',Sp%Dim%nd_alloc_real

! Aerosol
IF (.NOT. ALLOCATED(Sp%Aerosol%l_aero_spec)) THEN
  ALLOCATE(Sp%Aerosol%l_aero_spec( Sp%Dim%nd_aerosol_species ))
  Sp%Aerosol%l_aero_spec = .FALSE.
END IF
Sp%Dim%nd_alloc_log = &
Sp%Dim%nd_alloc_log + SIZE(Sp%Aerosol%l_aero_spec)

IF (.NOT. ALLOCATED(Sp%Aerosol%type_aerosol)) &
  ALLOCATE(Sp%Aerosol%type_aerosol( Sp%Dim%nd_aerosol_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Aerosol%type_aerosol)

IF (.NOT. ALLOCATED(Sp%Aerosol%i_aerosol_parm)) &
  ALLOCATE(Sp%Aerosol%i_aerosol_parm( Sp%Dim%nd_aerosol_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Aerosol%i_aerosol_parm)

IF (.NOT. ALLOCATED(Sp%Aerosol%n_aerosol_phf_term)) &
  ALLOCATE(Sp%Aerosol%n_aerosol_phf_term( Sp%Dim%nd_aerosol_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Aerosol%n_aerosol_phf_term)

IF (.NOT. ALLOCATED(Sp%Aerosol%nhumidity)) &
  ALLOCATE(Sp%Aerosol%nhumidity( Sp%Dim%nd_aerosol_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Aerosol%nhumidity)

IF (.NOT. ALLOCATED(Sp%Aerosol%abs)) &
  ALLOCATE(Sp%Aerosol%abs( Sp%Dim%nd_humidity, Sp%Dim%nd_aerosol_species, &
                           Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Aerosol%abs)

IF (.NOT. ALLOCATED(Sp%Aerosol%scat)) &
  ALLOCATE(Sp%Aerosol%scat( Sp%Dim%nd_humidity, Sp%Dim%nd_aerosol_species, &
                            Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Aerosol%scat)

IF (.NOT. ALLOCATED(Sp%Aerosol%phf_fnc)) &
  ALLOCATE(Sp%Aerosol%phf_fnc( Sp%Dim%nd_humidity, Sp%Dim%nd_phase_term, &
                               Sp%Dim%nd_aerosol_species, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Aerosol%phf_fnc)

IF (.NOT. ALLOCATED(Sp%Aerosol%humidities)) &
  ALLOCATE(Sp%Aerosol%humidities( Sp%Dim%nd_humidity, &
                                  Sp%Dim%nd_aerosol_species ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Aerosol%humidities)

IF (.NOT. ALLOCATED(Sp%Aerosol%i_aod_type)) &
  ALLOCATE(Sp%Aerosol%i_aod_type( Sp%Dim%nd_aerosol_species ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Aerosol%i_aod_type)

IF (.NOT. ALLOCATED(Sp%Aerosol%aod_wavel)) &
  ALLOCATE(Sp%Aerosol%aod_wavel( Sp%Dim%nd_aod_wavel ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Aerosol%aod_wavel)

IF (.NOT. ALLOCATED(Sp%Aerosol%aod_abs)) &
  ALLOCATE(Sp%Aerosol%aod_abs( Sp%Dim%nd_humidity, Sp%Dim%nd_aerosol_species, &
                               Sp%Dim%nd_aod_wavel ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Aerosol%aod_abs)

IF (.NOT. ALLOCATED(Sp%Aerosol%aod_scat)) &
  ALLOCATE(Sp%Aerosol%aod_scat( Sp%Dim%nd_humidity, Sp%Dim%nd_aerosol_species, &
                                Sp%Dim%nd_aod_wavel ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Aerosol%aod_scat)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Aerosol:',Sp%Dim%nd_alloc_real

! Ice
IF (.NOT. ALLOCATED(Sp%Ice%l_ice_type)) THEN
  ALLOCATE(Sp%Ice%l_ice_type( Sp%Dim%nd_ice_type ))
  Sp%Ice%l_ice_type = .FALSE.
END IF
Sp%Dim%nd_alloc_log = &
Sp%Dim%nd_alloc_log + SIZE(Sp%Ice%l_ice_type)

IF (.NOT. ALLOCATED(Sp%Ice%i_ice_parm)) &
  ALLOCATE(Sp%Ice%i_ice_parm( Sp%Dim%nd_ice_type ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Ice%i_ice_parm)

IF (.NOT. ALLOCATED(Sp%Ice%n_phf)) &
  ALLOCATE(Sp%Ice%n_phf( Sp%Dim%nd_ice_type ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Ice%n_phf)

IF (.NOT. ALLOCATED(Sp%Ice%parm_list)) &
  ALLOCATE(Sp%Ice%parm_list( Sp%Dim%nd_cloud_parameter, Sp%Dim%nd_band, &
                             Sp%Dim%nd_ice_type ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Ice%parm_list)

IF (.NOT. ALLOCATED(Sp%Ice%parm_min_dim)) &
  ALLOCATE(Sp%Ice%parm_min_dim( Sp%Dim%nd_ice_type ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Ice%parm_min_dim)

IF (.NOT. ALLOCATED(Sp%Ice%parm_max_dim)) &
  ALLOCATE(Sp%Ice%parm_max_dim( Sp%Dim%nd_ice_type ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Ice%parm_max_dim)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Ice:',Sp%Dim%nd_alloc_real

! Spectral variability
IF (.NOT. ALLOCATED(Sp%Var%index_sub_band)) &
  ALLOCATE(Sp%Var%index_sub_band( 2, Sp%Dim%nd_sub_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Var%index_sub_band)

IF (.NOT. ALLOCATED(Sp%Var%var_band_map)) &
  ALLOCATE(Sp%Var%var_band_map( Sp%Dim%nd_sub_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Var%var_band_map)

IF (.NOT. ALLOCATED(Sp%Var%var_band_fraction)) &
  ALLOCATE(Sp%Var%var_band_fraction( Sp%Dim%nd_sub_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Var%var_band_fraction)

IF (.NOT. ALLOCATED(Sp%Var%wavelength_sub_band)) &
  ALLOCATE(Sp%Var%wavelength_sub_band( 0:2, Sp%Dim%nd_sub_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Var%wavelength_sub_band)

IF (.NOT. ALLOCATED(Sp%Var%weight_uv_index)) &
  ALLOCATE(Sp%Var%weight_uv_index( Sp%Dim%nd_sub_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Var%weight_uv_index)

IF (.NOT. ALLOCATED(Sp%Var%time)) &
  ALLOCATE(Sp%Var%time( 4, Sp%Dim%nd_times ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Var%time)

IF (.NOT. ALLOCATED(Sp%Var%total_solar_flux)) &
  ALLOCATE(Sp%Var%total_solar_flux( Sp%Dim%nd_times ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Var%total_solar_flux)

IF (.NOT. ALLOCATED(Sp%Var%solar_flux_var_band)) &
  ALLOCATE(Sp%Var%solar_flux_var_band( Sp%Dim%nd_var_band, &
                                       Sp%Dim%nd_var_band_times ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Var%solar_flux_var_band)

IF (.NOT. ALLOCATED(Sp%Var%solar_flux_sub_band)) &
  ALLOCATE(Sp%Var%solar_flux_sub_band( Sp%Dim%nd_sub_band, &
                                     0:Sp%Dim%nd_sub_band_times ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Var%solar_flux_sub_band)

IF (.NOT. ALLOCATED(Sp%Var%rayleigh_coeff)) &
  ALLOCATE(Sp%Var%rayleigh_coeff( Sp%Dim%nd_sub_band, &
                                0:Sp%Dim%nd_sub_band_times ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Var%rayleigh_coeff)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Var:',Sp%Dim%nd_alloc_real

! Photolysis
IF (.NOT. ALLOCATED(Sp%Photol%l_thermalise)) THEN
  ALLOCATE(Sp%Photol%l_thermalise( Sp%Dim%nd_pathway ))
  Sp%Photol%l_thermalise = .FALSE.
END IF
Sp%Dim%nd_alloc_log = &
Sp%Dim%nd_alloc_log + SIZE(Sp%Photol%l_thermalise)

IF (.NOT. ALLOCATED(Sp%Photol%pathway_absorber)) &
  ALLOCATE(Sp%Photol%pathway_absorber( Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Photol%pathway_absorber)

IF (.NOT. ALLOCATED(Sp%Photol%pathway_products)) &
  ALLOCATE(Sp%Photol%pathway_products( Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Photol%pathway_products)

IF (.NOT. ALLOCATED(Sp%Photol%n_t_lookup_photol)) &
  ALLOCATE(Sp%Photol%n_t_lookup_photol( Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Photol%n_t_lookup_photol)

IF (.NOT. ALLOCATED(Sp%Photol%n_wl_lookup_photol)) &
  ALLOCATE(Sp%Photol%n_wl_lookup_photol( Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Photol%n_wl_lookup_photol)

IF (.NOT. ALLOCATED(Sp%Photol%qy_sub)) &
  ALLOCATE(Sp%Photol%qy_sub( Sp%Dim%nd_sub_band, &
                             Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Photol%qy_sub)

IF (.NOT. ALLOCATED(Sp%Photol%t_lookup_photol)) &
  ALLOCATE(Sp%Photol%t_lookup_photol( Sp%Dim%nd_t_lookup_photol, &
                                      Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Photol%t_lookup_photol)

IF (.NOT. ALLOCATED(Sp%Photol%wl_lookup_photol)) &
  ALLOCATE(Sp%Photol%wl_lookup_photol( Sp%Dim%nd_wl_lookup_photol, &
                                       Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Photol%wl_lookup_photol)

IF (.NOT. ALLOCATED(Sp%Photol%quantum_yield)) &
  ALLOCATE(Sp%Photol%quantum_yield( Sp%Dim%nd_t_lookup_photol, &
                                    Sp%Dim%nd_wl_lookup_photol, &
                                    Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Photol%quantum_yield)

IF (.NOT. ALLOCATED(Sp%Photol%threshold_wavelength)) &
  ALLOCATE(Sp%Photol%threshold_wavelength( Sp%Dim%nd_pathway ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Photol%threshold_wavelength)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Photol:',Sp%Dim%nd_alloc_real

! Sub-band mapping
IF (.NOT. ALLOCATED(Sp%Map%n_sub_band_k)) THEN
  ALLOCATE(Sp%Map%n_sub_band_k( Sp%Dim%nd_k_term, Sp%Dim%nd_band ))
  Sp%Map%n_sub_band_k = 0
END IF
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Map%n_sub_band_k)

IF (.NOT. ALLOCATED(Sp%Map%list_sub_band_k)) &
  ALLOCATE(Sp%Map%list_sub_band_k( Sp%Dim%nd_sub_band_k, Sp%Dim%nd_k_term, &
                                   Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Map%list_sub_band_k)

IF (.NOT. ALLOCATED(Sp%Map%weight_sub_band_k)) &
  ALLOCATE(Sp%Map%weight_sub_band_k( Sp%Dim%nd_sub_band_k, Sp%Dim%nd_k_term, &
                                     Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Map%weight_sub_band_k)

IF (.NOT. ALLOCATED(Sp%Map%n_k_sub_band)) &
  ALLOCATE(Sp%Map%n_k_sub_band( Sp%Dim%nd_species, Sp%Dim%nd_sub_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Map%n_k_sub_band)

IF (.NOT. ALLOCATED(Sp%Map%list_k_sub_band)) &
  ALLOCATE(Sp%Map%list_k_sub_band( Sp%Dim%nd_k_sub_band, Sp%Dim%nd_species, &
                                   Sp%Dim%nd_sub_band ))
Sp%Dim%nd_alloc_int = &
Sp%Dim%nd_alloc_int + SIZE(Sp%Map%list_k_sub_band)

IF (.NOT. ALLOCATED(Sp%Map%weight_k_sub_band)) &
  ALLOCATE(Sp%Map%weight_k_sub_band( Sp%Dim%nd_k_sub_band, Sp%Dim%nd_species, &
                                     Sp%Dim%nd_sub_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Map%weight_k_sub_band)

IF (.NOT. ALLOCATED(Sp%Map%weight_k_major)) &
  ALLOCATE(Sp%Map%weight_k_major( Sp%Dim%nd_k_term_map, Sp%Dim%nd_species, &
                                  Sp%Dim%nd_k_term_map, Sp%Dim%nd_band ))
Sp%Dim%nd_alloc_real = &
Sp%Dim%nd_alloc_real + SIZE(Sp%Map%weight_k_major)

IF (l_debug) WRITE(*,'(a,i0)') 'Size after Map:',Sp%Dim%nd_alloc_real
END SUBROUTINE allocate_spectrum
!------------------------------------------------------------------------------
SUBROUTINE deallocate_spectrum(Sp)

IMPLICIT NONE

TYPE (StrSpecData), INTENT(INOUT) :: Sp

! Sub-band mapping
IF (ALLOCATED(Sp%Map%weight_k_major)) &
   DEALLOCATE(Sp%Map%weight_k_major)
IF (ALLOCATED(Sp%Map%weight_k_sub_band)) &
   DEALLOCATE(Sp%Map%weight_k_sub_band)
IF (ALLOCATED(Sp%Map%list_k_sub_band)) &
   DEALLOCATE(Sp%Map%list_k_sub_band)
IF (ALLOCATED(Sp%Map%n_k_sub_band)) &
   DEALLOCATE(Sp%Map%n_k_sub_band)
IF (ALLOCATED(Sp%Map%weight_sub_band_k)) &
   DEALLOCATE(Sp%Map%weight_sub_band_k)
IF (ALLOCATED(Sp%Map%list_sub_band_k)) &
   DEALLOCATE(Sp%Map%list_sub_band_k)
IF (ALLOCATED(Sp%Map%n_sub_band_k)) &
   DEALLOCATE(Sp%Map%n_sub_band_k)

! Photolysis
IF (ALLOCATED(Sp%Photol%threshold_wavelength)) &
   DEALLOCATE(Sp%Photol%threshold_wavelength)
IF (ALLOCATED(Sp%Photol%quantum_yield)) &
   DEALLOCATE(Sp%Photol%quantum_yield)
IF (ALLOCATED(Sp%Photol%wl_lookup_photol)) &
   DEALLOCATE(Sp%Photol%wl_lookup_photol)
IF (ALLOCATED(Sp%Photol%t_lookup_photol)) &
   DEALLOCATE(Sp%Photol%t_lookup_photol)
IF (ALLOCATED(Sp%Photol%qy_sub)) &
   DEALLOCATE(Sp%Photol%qy_sub)
IF (ALLOCATED(Sp%Photol%n_wl_lookup_photol)) &
   DEALLOCATE(Sp%Photol%n_wl_lookup_photol)
IF (ALLOCATED(Sp%Photol%n_t_lookup_photol)) &
   DEALLOCATE(Sp%Photol%n_t_lookup_photol)
IF (ALLOCATED(Sp%Photol%pathway_products)) &
   DEALLOCATE(Sp%Photol%pathway_products)
IF (ALLOCATED(Sp%Photol%pathway_absorber)) &
   DEALLOCATE(Sp%Photol%pathway_absorber)
IF (ALLOCATED(Sp%Photol%l_thermalise)) &
   DEALLOCATE(Sp%Photol%l_thermalise)

! Spectral variability
IF (ALLOCATED(Sp%Var%rayleigh_coeff)) &
   DEALLOCATE(Sp%Var%rayleigh_coeff)
IF (ALLOCATED(Sp%Var%solar_flux_sub_band)) &
   DEALLOCATE(Sp%Var%solar_flux_sub_band)
IF (ALLOCATED(Sp%Var%solar_flux_var_band)) &
   DEALLOCATE(Sp%Var%solar_flux_var_band)
IF (ALLOCATED(Sp%Var%total_solar_flux)) &
   DEALLOCATE(Sp%Var%total_solar_flux)
IF (ALLOCATED(Sp%Var%time)) &
   DEALLOCATE(Sp%Var%time)
IF (ALLOCATED(Sp%Var%weight_uv_index)) &
   DEALLOCATE(Sp%Var%weight_uv_index)
IF (ALLOCATED(Sp%Var%wavelength_sub_band)) &
   DEALLOCATE(Sp%Var%wavelength_sub_band)
IF (ALLOCATED(Sp%Var%var_band_fraction)) &
   DEALLOCATE(Sp%Var%var_band_fraction)
IF (ALLOCATED(Sp%Var%var_band_map)) &
   DEALLOCATE(Sp%Var%var_band_map)
IF (ALLOCATED(Sp%Var%index_sub_band)) &
   DEALLOCATE(Sp%Var%index_sub_band)

! Ice
IF (ALLOCATED(Sp%Ice%parm_max_dim)) &
   DEALLOCATE(Sp%Ice%parm_max_dim)
IF (ALLOCATED(Sp%Ice%parm_min_dim)) &
   DEALLOCATE(Sp%Ice%parm_min_dim)
IF (ALLOCATED(Sp%Ice%parm_list)) &
   DEALLOCATE(Sp%Ice%parm_list)
IF (ALLOCATED(Sp%Ice%n_phf)) &
   DEALLOCATE(Sp%Ice%n_phf)
IF (ALLOCATED(Sp%Ice%i_ice_parm)) &
   DEALLOCATE(Sp%Ice%i_ice_parm)
IF (ALLOCATED(Sp%Ice%l_ice_type)) &
   DEALLOCATE(Sp%Ice%l_ice_type)

! Aerosol
IF (ALLOCATED(Sp%Aerosol%aod_scat)) &
   DEALLOCATE(Sp%Aerosol%aod_scat)
IF (ALLOCATED(Sp%Aerosol%aod_abs)) &
   DEALLOCATE(Sp%Aerosol%aod_abs)
IF (ALLOCATED(Sp%Aerosol%aod_wavel)) &
   DEALLOCATE(Sp%Aerosol%aod_wavel)
IF (ALLOCATED(Sp%Aerosol%i_aod_type)) &
   DEALLOCATE(Sp%Aerosol%i_aod_type)
IF (ALLOCATED(Sp%Aerosol%humidities)) &
   DEALLOCATE(Sp%Aerosol%humidities)
IF (ALLOCATED(Sp%Aerosol%phf_fnc)) &
   DEALLOCATE(Sp%Aerosol%phf_fnc)
IF (ALLOCATED(Sp%Aerosol%scat)) &
   DEALLOCATE(Sp%Aerosol%scat)
IF (ALLOCATED(Sp%Aerosol%abs)) &
   DEALLOCATE(Sp%Aerosol%abs)
IF (ALLOCATED(Sp%Aerosol%nhumidity)) &
   DEALLOCATE(Sp%Aerosol%nhumidity)
IF (ALLOCATED(Sp%Aerosol%n_aerosol_phf_term)) &
   DEALLOCATE(Sp%Aerosol%n_aerosol_phf_term)
IF (ALLOCATED(Sp%Aerosol%i_aerosol_parm)) &
   DEALLOCATE(Sp%Aerosol%i_aerosol_parm)
IF (ALLOCATED(Sp%Aerosol%type_aerosol)) &
   DEALLOCATE(Sp%Aerosol%type_aerosol)
IF (ALLOCATED(Sp%Aerosol%l_aero_spec)) &
   DEALLOCATE(Sp%Aerosol%l_aero_spec)

! Drop
IF (ALLOCATED(Sp%Drop%parm_max_dim)) &
   DEALLOCATE(Sp%Drop%parm_max_dim)
IF (ALLOCATED(Sp%Drop%parm_min_dim)) &
   DEALLOCATE(Sp%Drop%parm_min_dim)
IF (ALLOCATED(Sp%Drop%parm_list)) &
   DEALLOCATE(Sp%Drop%parm_list)
IF (ALLOCATED(Sp%Drop%n_phf)) &
   DEALLOCATE(Sp%Drop%n_phf)
IF (ALLOCATED(Sp%Drop%i_drop_parm)) &
   DEALLOCATE(Sp%Drop%i_drop_parm)
IF (ALLOCATED(Sp%Drop%l_drop_type)) &
   DEALLOCATE(Sp%Drop%l_drop_type)

! Cont
IF (ALLOCATED(Sp%Cont%k_h2oc)) &
   DEALLOCATE(Sp%Cont%k_h2oc)
IF (ALLOCATED(Sp%Cont%k_cont_ses)) &
   DEALLOCATE(Sp%Cont%k_cont_ses)
IF (ALLOCATED(Sp%Cont%t_ref_cont)) &
   DEALLOCATE(Sp%Cont%t_ref_cont)
IF (ALLOCATED(Sp%Cont%p_ref_cont)) &
   DEALLOCATE(Sp%Cont%p_ref_cont)
IF (ALLOCATED(Sp%Cont%scale_cont)) &
   DEALLOCATE(Sp%Cont%scale_cont)
IF (ALLOCATED(Sp%Cont%k_cont)) &
   DEALLOCATE(Sp%Cont%k_cont)
IF (ALLOCATED(Sp%Cont%i_scale_fnc_cont)) &
   DEALLOCATE(Sp%Cont%i_scale_fnc_cont)
IF (ALLOCATED(Sp%Cont%index_continuum)) &
   DEALLOCATE(Sp%Cont%index_continuum)
IF (ALLOCATED(Sp%Cont%n_band_continuum)) &
   DEALLOCATE(Sp%Cont%n_band_continuum)

! Generalised continuum
IF (ALLOCATED(Sp%ContGen%n_band_cont)) &
  DEALLOCATE(Sp%ContGen%n_band_cont)
IF (ALLOCATED(Sp%ContGen%index_cont)) &
  DEALLOCATE(Sp%ContGen%index_cont)
IF (ALLOCATED(Sp%ContGen%index_cont_gas_1)) &
  DEALLOCATE(Sp%ContGen%index_cont_gas_1)
IF (ALLOCATED(Sp%ContGen%index_cont_gas_2)) &
  DEALLOCATE(Sp%ContGen%index_cont_gas_2)
IF (ALLOCATED(Sp%ContGen%i_band_k_cont)) &
  DEALLOCATE(Sp%ContGen%i_band_k_cont)
IF (ALLOCATED(Sp%ContGen%i_cont_overlap_band)) &
  DEALLOCATE(Sp%ContGen%i_cont_overlap_band)
IF (ALLOCATED(Sp%ContGen%i_scat_cont)) &
   DEALLOCATE(Sp%ContGen%i_scat_cont)
IF (ALLOCATED(Sp%ContGen%l_cont_major)) &
   DEALLOCATE(Sp%ContGen%l_cont_major)
IF (ALLOCATED(Sp%ContGen%k_cont)) &
  DEALLOCATE(Sp%ContGen%k_cont)
IF (ALLOCATED(Sp%ContGen%w_cont)) &
  DEALLOCATE(Sp%ContGen%w_cont)
IF (ALLOCATED(Sp%ContGen%t_lookup_cont)) &
  DEALLOCATE(Sp%ContGen%t_lookup_cont)
IF (ALLOCATED(Sp%ContGen%k_lookup_cont)) &
  DEALLOCATE(Sp%ContGen%k_lookup_cont)

! Planck
IF (ALLOCATED(Sp%Planck%theta_planck_tbl)) &
   DEALLOCATE(Sp%Planck%theta_planck_tbl)
IF (ALLOCATED(Sp%Planck%thermal_coeff)) &
   DEALLOCATE(Sp%Planck%thermal_coeff)

! Gas
IF (ALLOCATED(Sp%Gas%sub_band)) &
   DEALLOCATE(Sp%Gas%sub_band)
IF (ALLOCATED(Sp%Gas%n_sub_band_gas)) &
   DEALLOCATE(Sp%Gas%n_sub_band_gas)
IF (ALLOCATED(Sp%Gas%doppler_cor)) &
   DEALLOCATE(Sp%Gas%doppler_cor)
IF (ALLOCATED(Sp%Gas%l_doppler)) &
   DEALLOCATE(Sp%Gas%l_doppler)
IF (ALLOCATED(Sp%Gas%t_lookup_gas)) &
   DEALLOCATE(Sp%Gas%t_lookup_gas)
IF (ALLOCATED(Sp%Gas%n_t_lookup_gas)) &
   DEALLOCATE(Sp%Gas%n_t_lookup_gas)
IF (ALLOCATED(Sp%Gas%f_mix)) &
   DEALLOCATE(Sp%Gas%f_mix)
IF (ALLOCATED(Sp%Gas%k_mix_gas)) &
   DEALLOCATE(Sp%Gas%k_mix_gas)
IF (ALLOCATED(Sp%Gas%w_ses)) &
   DEALLOCATE(Sp%Gas%w_ses)
IF (ALLOCATED(Sp%Gas%lookup)) &
   DEALLOCATE(Sp%Gas%lookup)
IF (ALLOCATED(Sp%Gas%gf_lookup)) &
   DEALLOCATE(Sp%Gas%gf_lookup)
IF (ALLOCATED(Sp%Gas%t_lookup)) &
   DEALLOCATE(Sp%Gas%t_lookup)
IF (ALLOCATED(Sp%Gas%p_lookup)) &
   DEALLOCATE(Sp%Gas%p_lookup)
IF (ALLOCATED(Sp%Gas%t_ref)) &
   DEALLOCATE(Sp%Gas%t_ref)
IF (ALLOCATED(Sp%Gas%p_ref)) &
   DEALLOCATE(Sp%Gas%p_ref)
IF (ALLOCATED(Sp%Gas%scale)) &
   DEALLOCATE(Sp%Gas%scale)
IF (ALLOCATED(Sp%Gas%w)) &
   DEALLOCATE(Sp%Gas%w)
IF (ALLOCATED(Sp%Gas%k)) &
   DEALLOCATE(Sp%Gas%k)
IF (ALLOCATED(Sp%Gas%l_self_broadening)) &
   DEALLOCATE(Sp%Gas%l_self_broadening)
IF (ALLOCATED(Sp%Gas%i_overlap)) &
   DEALLOCATE(Sp%Gas%i_overlap)
IF (ALLOCATED(Sp%Gas%i_scat)) &
   DEALLOCATE(Sp%Gas%i_scat)
IF (ALLOCATED(Sp%Gas%i_scale_fnc)) &
   DEALLOCATE(Sp%Gas%i_scale_fnc)
IF (ALLOCATED(Sp%Gas%i_scale_k)) &
   DEALLOCATE(Sp%Gas%i_scale_k)
IF (ALLOCATED(Sp%Gas%i_band_k_ses)) &
   DEALLOCATE(Sp%Gas%i_band_k_ses)
IF (ALLOCATED(Sp%Gas%i_band_k)) &
   DEALLOCATE(Sp%Gas%i_band_k)
IF (ALLOCATED(Sp%Gas%num_ref_t)) &
   DEALLOCATE(Sp%Gas%num_ref_t)
IF (ALLOCATED(Sp%Gas%num_ref_p)) &
   DEALLOCATE(Sp%Gas%num_ref_p)
IF (ALLOCATED(Sp%Gas%mix_gas_band)) &
   DEALLOCATE(Sp%Gas%mix_gas_band)
IF (ALLOCATED(Sp%Gas%num_mix)) &
   DEALLOCATE(Sp%Gas%num_mix)
IF (ALLOCATED(Sp%Gas%index_mix_gas)) &
   DEALLOCATE(Sp%Gas%index_mix_gas)
IF (ALLOCATED(Sp%Gas%n_mix_gas)) &
   DEALLOCATE(Sp%Gas%n_mix_gas)
IF (ALLOCATED(Sp%Gas%type_absorb)) &
   DEALLOCATE(Sp%Gas%type_absorb)
IF (ALLOCATED(Sp%Gas%index_sb)) &
   DEALLOCATE(Sp%Gas%index_sb)
IF (ALLOCATED(Sp%Gas%index_absorb)) &
   DEALLOCATE(Sp%Gas%index_absorb)
IF (ALLOCATED(Sp%Gas%n_band_absorb)) &
   DEALLOCATE(Sp%Gas%n_band_absorb)

! Rayleigh
IF (ALLOCATED(Sp%Rayleigh%rayleigh_coeff)) &
   DEALLOCATE(Sp%Rayleigh%rayleigh_coeff)
IF (ALLOCATED(Sp%Rayleigh%index_rayleigh)) &
   DEALLOCATE(Sp%Rayleigh%index_rayleigh)
IF (ALLOCATED(Sp%Rayleigh%rayleigh_coeff_gas)) &
   DEALLOCATE(Sp%Rayleigh%rayleigh_coeff_gas)

! Solar
IF (ALLOCATED(Sp%Solar%weight_blue)) &
   DEALLOCATE(Sp%Solar%weight_blue)
IF (ALLOCATED(Sp%Solar%solar_flux_band_ses)) &
   DEALLOCATE(Sp%Solar%solar_flux_band_ses)
IF (ALLOCATED(Sp%Solar%solar_flux_band)) &
   DEALLOCATE(Sp%Solar%solar_flux_band)

! Basic
IF (ALLOCATED(Sp%Basic%index_exclude)) &
   DEALLOCATE(Sp%Basic%index_exclude)
IF (ALLOCATED(Sp%Basic%n_band_exclude)) &
   DEALLOCATE(Sp%Basic%n_band_exclude)
IF (ALLOCATED(Sp%Basic%wavelength_short)) &
   DEALLOCATE(Sp%Basic%wavelength_short)
IF (ALLOCATED(Sp%Basic%wavelength_long)) &
   DEALLOCATE(Sp%Basic%wavelength_long)
IF (ALLOCATED(Sp%Basic%l_present)) &
   DEALLOCATE(Sp%Basic%l_present)

END SUBROUTINE deallocate_spectrum
!------------------------------------------------------------------------------
SUBROUTINE pack_spectrum(Sp, sp_int, sp_real, sp_log)

! Pack a spectrum into plain integer, real and logical arrays.
!
! The packed arrays are self-describing: they record the allocation
! status and the bounds of every array component, so unpack_spectrum
! rebuilds an identical spectrum without re-reading the spectral file
! or repeating its post-processing. Serial: no communication or I/O.

USE yomhook, ONLY: lhook, dr_hook
USE parkind1, ONLY: jprb, jpim

IMPLICIT NONE

TYPE (StrSpecData), INTENT(INOUT) :: Sp
!   Spectrum to pack (INOUT: absent arrays are allocated and the
!   allocation counts recomputed by allocate_spectrum first)
INTEGER, ALLOCATABLE, INTENT(OUT) :: sp_int(:)
!   Packed integers
REAL (RealK), ALLOCATABLE, INTENT(OUT) :: sp_real(:)
!   Packed reals
LOGICAL, ALLOCATABLE, INTENT(OUT) :: sp_log(:)
!   Packed logicals

TYPE (StrSpecPack) :: pb
CHARACTER (LEN=*), PARAMETER :: RoutineName = 'PACK_SPECTRUM'

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName, zhook_in, zhook_handle)

CALL allocate_spectrum(Sp)

! First pass: count the sizes of the packed arrays.
CALL spec_pack_begin(pb, ip_spec_pack_count)
CALL spec_pack_walk(pb, Sp)
ALLOCATE(pb%ints(pb%n_int))
ALLOCATE(pb%reals(pb%n_real))
ALLOCATE(pb%logs(pb%n_log))

! Second pass: fill them.
CALL spec_pack_begin(pb, ip_spec_pack_fill)
CALL spec_pack_walk(pb, Sp)
CALL spec_pack_end(pb, RoutineName)

CALL MOVE_ALLOC(pb%ints, sp_int)
CALL MOVE_ALLOC(pb%reals, sp_real)
CALL MOVE_ALLOC(pb%logs, sp_log)

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName, zhook_out, zhook_handle)

END SUBROUTINE pack_spectrum
!------------------------------------------------------------------------------
SUBROUTINE unpack_spectrum(Sp, sp_int, sp_real, sp_log)

! Rebuild a spectrum from the arrays made by pack_spectrum.
!
! Any existing contents of Sp are replaced. The arrays must have been
! packed by the same version of SOCRATES (checked from the header).

USE ereport_mod, ONLY: ereport
USE errormessagelength_mod, ONLY: errormessagelength
USE rad_pcf, ONLY: i_err_fatal
USE yomhook, ONLY: lhook, dr_hook
USE parkind1, ONLY: jprb, jpim

IMPLICIT NONE

TYPE (StrSpecData), INTENT(INOUT) :: Sp
!   Spectrum to fill
INTEGER, INTENT(IN) :: sp_int(:)
!   Packed integers
REAL (RealK), INTENT(IN) :: sp_real(:)
!   Packed reals
LOGICAL, INTENT(IN) :: sp_log(:)
!   Packed logicals

TYPE (StrSpecPack) :: pb
INTEGER :: ierr
CHARACTER (LEN=errormessagelength) :: cmessage
CHARACTER (LEN=*), PARAMETER :: RoutineName = 'UNPACK_SPECTRUM'

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName, zhook_in, zhook_handle)

! Check the header before touching Sp.
IF (SIZE(sp_int) < 2) THEN
  ierr = i_err_fatal
  WRITE(cmessage, '(A,I0,A)') 'Packed spectrum has only ', SIZE(sp_int), &
    ' integers: check that the full arrays from pack_spectrum ' // &
    '(get_spectrum) were passed on.'
  CALL ereport(ModuleName//':'//RoutineName, ierr, cmessage)
END IF
IF (sp_int(1) /= ip_spec_pack_version .OR. sp_int(2) /= n_dim) THEN
  ierr = i_err_fatal
  WRITE(cmessage, '(4(A,I0),A)') 'Packed spectrum has layout version ', &
    sp_int(1), ' and n_dim ', sp_int(2), ', this SOCRATES expects ', &
    ip_spec_pack_version, ' and ', n_dim, ': pack and unpack with ' // &
    'the same SOCRATES version.'
  CALL ereport(ModuleName//':'//RoutineName, ierr, cmessage)
END IF

CALL deallocate_spectrum(Sp)

ALLOCATE(pb%ints(SIZE(sp_int)))
ALLOCATE(pb%reals(SIZE(sp_real)))
ALLOCATE(pb%logs(SIZE(sp_log)))
pb%ints = sp_int
pb%reals = sp_real
pb%logs = sp_log

CALL spec_pack_begin(pb, ip_spec_pack_unpack)
CALL spec_pack_walk(pb, Sp)
CALL spec_pack_end(pb, RoutineName)

! Recompute the allocation counts (all arrays are allocated already).
CALL allocate_spectrum(Sp)

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName, zhook_out, zhook_handle)

END SUBROUTINE unpack_spectrum
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_begin(pb, i_mode)

! Start a packing pass: set the mode and reset the counters.

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
INTEGER, INTENT(IN) :: i_mode
!   Packing mode (ip_spec_pack_count, _fill or _unpack)

pb%i_mode = i_mode
pb%n_int  = 0
pb%n_real = 0
pb%n_log  = 0

END SUBROUTINE spec_pack_begin
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_end(pb, caller)

! End a fill or unpack pass: every element of the packed arrays must
! have been used exactly once.

USE ereport_mod, ONLY: ereport
USE errormessagelength_mod, ONLY: errormessagelength
USE rad_pcf, ONLY: i_err_fatal

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(IN) :: pb
!   Packing state and packed arrays
CHARACTER (LEN=*), INTENT(IN) :: caller
!   Name of the calling routine (for the error message)

INTEGER :: ierr
CHARACTER (LEN=errormessagelength) :: cmessage

IF (pb%i_mode == ip_spec_pack_count) RETURN

IF (pb%n_int /= SIZE(pb%ints) .OR. pb%n_real /= SIZE(pb%reals) .OR. &
    pb%n_log /= SIZE(pb%logs)) THEN
  ierr = i_err_fatal
  WRITE(cmessage, '(6(A,I0),A)') 'Used ', pb%n_int, '/', SIZE(pb%ints), &
    ' integers, ', pb%n_real, '/', SIZE(pb%reals), ' reals, ', &
    pb%n_log, '/', SIZE(pb%logs), ' logicals of the packed data: ' // &
    'it is incomplete or was packed by a different SOCRATES version.'
  CALL ereport(ModuleName//':'//caller, ierr, cmessage)
END IF

END SUBROUTINE spec_pack_end
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_next(pb, i_type, n, i_first)

! Reserve the next n elements of one packed array and return the index
! of the first. In fill and unpack modes the array must be long enough.

USE ereport_mod, ONLY: ereport
USE errormessagelength_mod, ONLY: errormessagelength
USE rad_pcf, ONLY: i_err_fatal

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
INTEGER, INTENT(IN) :: i_type
!   Type of packed array (ip_type_int, _real or _log)
INTEGER, INTENT(IN) :: n
!   Number of elements to reserve
INTEGER, INTENT(OUT) :: i_first
!   Index of the first reserved element

INTEGER :: n_size, ierr
CHARACTER (LEN=7) :: type_name
CHARACTER (LEN=errormessagelength) :: cmessage
CHARACTER (LEN=*), PARAMETER :: RoutineName = 'SPEC_PACK_NEXT'

n_size = 0
SELECT CASE (i_type)
CASE (ip_type_int)
  i_first = pb%n_int + 1
  pb%n_int = pb%n_int + n
  IF (pb%i_mode /= ip_spec_pack_count) n_size = SIZE(pb%ints)
  type_name = 'integer'
CASE (ip_type_real)
  i_first = pb%n_real + 1
  pb%n_real = pb%n_real + n
  IF (pb%i_mode /= ip_spec_pack_count) n_size = SIZE(pb%reals)
  type_name = 'real'
CASE DEFAULT
  i_first = pb%n_log + 1
  pb%n_log = pb%n_log + n
  IF (pb%i_mode /= ip_spec_pack_count) n_size = SIZE(pb%logs)
  type_name = 'logical'
END SELECT

IF (pb%i_mode /= ip_spec_pack_count) THEN
  IF (i_first + n - 1 > n_size) THEN
    ierr = i_err_fatal
    WRITE(cmessage, '(3A,I0,A,I0,A)') 'Packed ', TRIM(type_name), &
      ' array is too short (need ', i_first + n - 1, ' elements, have ', &
      n_size, '): it is incomplete or was packed by a different ' // &
      'SOCRATES version.'
    CALL ereport(ModuleName//':'//RoutineName, ierr, cmessage)
  END IF
END IF

END SUBROUTINE spec_pack_next
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)

! Pack or unpack the allocation status and bounds of an array.

USE ereport_mod, ONLY: ereport
USE errormessagelength_mod, ONLY: errormessagelength
USE rad_pcf, ONLY: i_err_fatal

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
INTEGER, INTENT(IN) :: n_rank
!   Rank of the array
LOGICAL, INTENT(INOUT) :: l_alloc
!   Allocation status (set on unpacking)
INTEGER, INTENT(INOUT) :: lb(n_rank)
!   Lower bounds (set on unpacking)
INTEGER, INTENT(INOUT) :: ub(n_rank)
!   Upper bounds (set on unpacking)

INTEGER :: i, ierr
CHARACTER (LEN=errormessagelength) :: cmessage
CHARACTER (LEN=*), PARAMETER :: RoutineName = 'SPEC_PACK_ALLOC_INFO'

CALL spec_pack_next(pb, ip_type_int, 1, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  IF (l_alloc) THEN
    pb%ints(i) = 1
  ELSE
    pb%ints(i) = 0
  END IF
CASE (ip_spec_pack_unpack)
  IF (pb%ints(i) /= 0 .AND. pb%ints(i) /= 1) THEN
    ierr = i_err_fatal
    WRITE(cmessage, '(A,I0,A,I0,A)') 'Allocation flag at packed ' // &
      'integer ', i, ' is ', pb%ints(i), ' (expected 0 or 1): the ' // &
      'packed data is corrupt or from a different SOCRATES version.'
    CALL ereport(ModuleName//':'//RoutineName, ierr, cmessage)
  END IF
  l_alloc = (pb%ints(i) == 1)
END SELECT

IF (l_alloc) THEN
  CALL spec_pack_next(pb, ip_type_int, 2*n_rank, i)
  SELECT CASE (pb%i_mode)
  CASE (ip_spec_pack_fill)
    pb%ints(i:i+n_rank-1) = lb
    pb%ints(i+n_rank:i+2*n_rank-1) = ub
  CASE (ip_spec_pack_unpack)
    lb = pb%ints(i:i+n_rank-1)
    ub = pb%ints(i+n_rank:i+2*n_rank-1)
    IF (ANY(ub < lb - 1)) THEN
      ierr = i_err_fatal
      WRITE(cmessage, '(A,I0,A)') 'Array bounds at packed integer ', i, &
        ' are invalid: the packed data is corrupt or from a ' // &
        'different SOCRATES version.'
      CALL ereport(ModuleName//':'//RoutineName, ierr, cmessage)
    END IF
  END SELECT
END IF

END SUBROUTINE spec_pack_alloc_info
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_int0(pb, x)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
INTEGER, INTENT(INOUT) :: x
!   Scalar to pack or unpack

INTEGER :: i

CALL spec_pack_next(pb, ip_type_int, 1, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%ints(i) = x
CASE (ip_spec_pack_unpack)
  x = pb%ints(i)
END SELECT

END SUBROUTINE spec_pack_int0
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_real0(pb, x)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
REAL (RealK), INTENT(INOUT) :: x
!   Scalar to pack or unpack

INTEGER :: i

CALL spec_pack_next(pb, ip_type_real, 1, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%reals(i) = x
CASE (ip_spec_pack_unpack)
  x = pb%reals(i)
END SELECT

END SUBROUTINE spec_pack_real0
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_log0(pb, x)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
LOGICAL, INTENT(INOUT) :: x
!   Scalar to pack or unpack

INTEGER :: i

CALL spec_pack_next(pb, ip_type_log, 1, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%logs(i) = x
CASE (ip_spec_pack_unpack)
  x = pb%logs(i)
END SELECT

END SUBROUTINE spec_pack_log0
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_int1(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
INTEGER, ALLOCATABLE, INTENT(INOUT) :: a(:)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 1
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_int, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%ints(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:) = RESHAPE(pb%ints(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_int1
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_int2(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
INTEGER, ALLOCATABLE, INTENT(INOUT) :: a(:, :)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 2
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1), lb(2):ub(2)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_int, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%ints(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:, :) = RESHAPE(pb%ints(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_int2
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_int3(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
INTEGER, ALLOCATABLE, INTENT(INOUT) :: a(:, :, :)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 3
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1), lb(2):ub(2), lb(3):ub(3)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_int, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%ints(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:, :, :) = RESHAPE(pb%ints(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_int3
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_real1(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
REAL (RealK), ALLOCATABLE, INTENT(INOUT) :: a(:)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 1
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_real, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%reals(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:) = RESHAPE(pb%reals(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_real1
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_real2(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
REAL (RealK), ALLOCATABLE, INTENT(INOUT) :: a(:, :)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 2
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1), lb(2):ub(2)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_real, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%reals(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:, :) = RESHAPE(pb%reals(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_real2
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_real3(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
REAL (RealK), ALLOCATABLE, INTENT(INOUT) :: a(:, :, :)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 3
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1), lb(2):ub(2), lb(3):ub(3)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_real, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%reals(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:, :, :) = RESHAPE(pb%reals(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_real3
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_real4(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
REAL (RealK), ALLOCATABLE, INTENT(INOUT) :: a(:, :, :, :)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 4
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1), lb(2):ub(2), lb(3):ub(3), lb(4):ub(4)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_real, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%reals(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:, :, :, :) = RESHAPE(pb%reals(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_real4
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_real5(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
REAL (RealK), ALLOCATABLE, INTENT(INOUT) :: a(:, :, :, :, :)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 5
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1), lb(2):ub(2), lb(3):ub(3), &
                         lb(4):ub(4), lb(5):ub(5)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_real, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%reals(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:, :, :, :, :) = RESHAPE(pb%reals(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_real5
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_log1(pb, a)

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
LOGICAL, ALLOCATABLE, INTENT(INOUT) :: a(:)
!   Array to pack or unpack

INTEGER, PARAMETER :: n_rank = 1
INTEGER :: lb(n_rank), ub(n_rank), n, i
LOGICAL :: l_alloc

l_alloc = ALLOCATED(a)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(a)
  ub = UBOUND(a)
END IF
CALL spec_pack_alloc_info(pb, n_rank, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(a)) DEALLOCATE(a)
  IF (l_alloc) ALLOCATE(a(lb(1):ub(1)))
END IF
IF (.NOT. l_alloc) RETURN

n = SIZE(a)
CALL spec_pack_next(pb, ip_type_log, n, i)
SELECT CASE (pb%i_mode)
CASE (ip_spec_pack_fill)
  pb%logs(i:i+n-1) = RESHAPE(a, (/ n /))
CASE (ip_spec_pack_unpack)
  a(:) = RESHAPE(pb%logs(i:i+n-1), SHAPE(a))
END SELECT

END SUBROUTINE spec_pack_log1
!------------------------------------------------------------------------------
SUBROUTINE spec_pack_walk(pb, Sp)

! Visit every component of a spectrum in a fixed order, counting,
! packing or unpacking it according to pb%i_mode. pack_spectrum and
! unpack_spectrum both use this routine, so the two cannot diverge.
! Every component of StrSpecData must appear here exactly once.

IMPLICIT NONE

TYPE (StrSpecPack), INTENT(INOUT) :: pb
!   Packing state and packed arrays
TYPE (StrSpecData), INTENT(INOUT) :: Sp
!   Spectrum to pack or fill

INTEGER :: i_version, i_n_dim, i, j
INTEGER :: lb(2), ub(2)
LOGICAL :: l_alloc

! Header (checked by unpack_spectrum before the walk)
i_version = ip_spec_pack_version
i_n_dim = n_dim
CALL spec_pack_field(pb, i_version)
CALL spec_pack_field(pb, i_n_dim)

! Dimensions
CALL spec_pack_field(pb, Sp%Dim%nd_alloc_int)
CALL spec_pack_field(pb, Sp%Dim%nd_alloc_real)
CALL spec_pack_field(pb, Sp%Dim%nd_alloc_log)
CALL spec_pack_field(pb, Sp%Dim%nd_type)
CALL spec_pack_field(pb, Sp%Dim%nd_band)
CALL spec_pack_field(pb, Sp%Dim%nd_exclude)
CALL spec_pack_field(pb, Sp%Dim%nd_k_term)
CALL spec_pack_field(pb, Sp%Dim%nd_species)
CALL spec_pack_field(pb, Sp%Dim%nd_scale_variable)
CALL spec_pack_field(pb, Sp%Dim%nd_continuum)
CALL spec_pack_field(pb, Sp%Dim%nd_drop_type)
CALL spec_pack_field(pb, Sp%Dim%nd_ice_type)
CALL spec_pack_field(pb, Sp%Dim%nd_aerosol_species)
CALL spec_pack_field(pb, Sp%Dim%nd_aerosol_mr)
CALL spec_pack_field(pb, Sp%Dim%nd_thermal_coeff)
CALL spec_pack_field(pb, Sp%Dim%nd_cloud_parameter)
CALL spec_pack_field(pb, Sp%Dim%nd_humidity)
CALL spec_pack_field(pb, Sp%Dim%nd_aod_wavel)
CALL spec_pack_field(pb, Sp%Dim%nd_phase_term)
CALL spec_pack_field(pb, Sp%Dim%nd_tmp)
CALL spec_pack_field(pb, Sp%Dim%nd_pre)
CALL spec_pack_field(pb, Sp%Dim%nd_mix)
CALL spec_pack_field(pb, Sp%Dim%nd_band_mix_gas)
CALL spec_pack_field(pb, Sp%Dim%nd_sub_band_k)
CALL spec_pack_field(pb, Sp%Dim%nd_k_sub_band)
CALL spec_pack_field(pb, Sp%Dim%nd_k_term_map)
CALL spec_pack_field(pb, Sp%Dim%nd_sub_band_gas)
CALL spec_pack_field(pb, Sp%Dim%nd_sub_band)
CALL spec_pack_field(pb, Sp%Dim%nd_var_band)
CALL spec_pack_field(pb, Sp%Dim%nd_times)
CALL spec_pack_field(pb, Sp%Dim%nd_var_band_times)
CALL spec_pack_field(pb, Sp%Dim%nd_sub_band_times)
CALL spec_pack_field(pb, Sp%Dim%nd_cont)
CALL spec_pack_field(pb, Sp%Dim%nd_t_lookup_cont)
CALL spec_pack_field(pb, Sp%Dim%nd_k_term_cont)
CALL spec_pack_field(pb, Sp%Dim%nd_k_term_cont_ses)
CALL spec_pack_field(pb, Sp%Dim%nd_species_sb)
CALL spec_pack_field(pb, Sp%Dim%nd_gas_frac)
CALL spec_pack_field(pb, Sp%Dim%nd_pathway)
CALL spec_pack_field(pb, Sp%Dim%nd_t_lookup_photol)
CALL spec_pack_field(pb, Sp%Dim%nd_wl_lookup_photol)
CALL spec_pack_field(pb, Sp%Dim%nd_t_lookup_gas)

! Scalars
CALL spec_pack_field(pb, Sp%Basic%n_band)
CALL spec_pack_field(pb, Sp%Rayleigh%i_rayleigh_scheme)
CALL spec_pack_field(pb, Sp%Rayleigh%n_gas_rayleigh)
CALL spec_pack_field(pb, Sp%Gas%n_absorb)
CALL spec_pack_field(pb, Sp%Gas%n_absorb_sb)
CALL spec_pack_field(pb, Sp%Gas%n_gas_frac)
CALL spec_pack_field(pb, Sp%Planck%n_deg_fit)
CALL spec_pack_field(pb, Sp%Cont%index_water)
CALL spec_pack_field(pb, Sp%ContGen%n_cont)
CALL spec_pack_field(pb, Sp%ContGen%n_t_lookup_cont)
CALL spec_pack_field(pb, Sp%Aerosol%n_aerosol)
CALL spec_pack_field(pb, Sp%Aerosol%n_aerosol_mr)
CALL spec_pack_field(pb, Sp%Aerosol%n_aod_wavel)
CALL spec_pack_field(pb, Sp%Var%n_sub_band)
CALL spec_pack_field(pb, Sp%Var%n_var_band)
CALL spec_pack_field(pb, Sp%Var%n_times)
CALL spec_pack_field(pb, Sp%Var%n_repeat_times)
CALL spec_pack_field(pb, Sp%Var%n_rayleigh_coeff)
CALL spec_pack_field(pb, Sp%Photol%n_pathway)
CALL spec_pack_field(pb, Sp%Planck%t_ref_planck)
CALL spec_pack_field(pb, Sp%Planck%l_planck_tbl)

! Arrays, in the order of allocate_spectrum
CALL spec_pack_field(pb, Sp%Basic%l_present)
CALL spec_pack_field(pb, Sp%Basic%wavelength_long)
CALL spec_pack_field(pb, Sp%Basic%wavelength_short)
CALL spec_pack_field(pb, Sp%Basic%n_band_exclude)
CALL spec_pack_field(pb, Sp%Basic%index_exclude)
CALL spec_pack_field(pb, Sp%Solar%solar_flux_band)
CALL spec_pack_field(pb, Sp%Solar%solar_flux_band_ses)
CALL spec_pack_field(pb, Sp%Solar%weight_blue)
CALL spec_pack_field(pb, Sp%Rayleigh%rayleigh_coeff)
CALL spec_pack_field(pb, Sp%Rayleigh%index_rayleigh)
CALL spec_pack_field(pb, Sp%Rayleigh%rayleigh_coeff_gas)
CALL spec_pack_field(pb, Sp%Gas%n_band_absorb)
CALL spec_pack_field(pb, Sp%Gas%index_absorb)
CALL spec_pack_field(pb, Sp%Gas%index_sb)
CALL spec_pack_field(pb, Sp%Gas%type_absorb)
CALL spec_pack_field(pb, Sp%Gas%n_mix_gas)
CALL spec_pack_field(pb, Sp%Gas%index_mix_gas)
CALL spec_pack_field(pb, Sp%Gas%num_mix)
CALL spec_pack_field(pb, Sp%Gas%mix_gas_band)
CALL spec_pack_field(pb, Sp%Gas%num_ref_p)
CALL spec_pack_field(pb, Sp%Gas%num_ref_t)
CALL spec_pack_field(pb, Sp%Gas%i_band_k)
CALL spec_pack_field(pb, Sp%Gas%i_band_k_ses)
CALL spec_pack_field(pb, Sp%Gas%i_scale_k)
CALL spec_pack_field(pb, Sp%Gas%i_scale_fnc)
CALL spec_pack_field(pb, Sp%Gas%i_scat)
CALL spec_pack_field(pb, Sp%Gas%i_overlap)
CALL spec_pack_field(pb, Sp%Gas%l_self_broadening)
CALL spec_pack_field(pb, Sp%Gas%k)
CALL spec_pack_field(pb, Sp%Gas%w)
CALL spec_pack_field(pb, Sp%Gas%scale)
CALL spec_pack_field(pb, Sp%Gas%p_ref)
CALL spec_pack_field(pb, Sp%Gas%t_ref)
CALL spec_pack_field(pb, Sp%Gas%p_lookup)
CALL spec_pack_field(pb, Sp%Gas%t_lookup)
CALL spec_pack_field(pb, Sp%Gas%gf_lookup)

! Gas look-up tables: an array of a derived type with array components
l_alloc = ALLOCATED(Sp%Gas%lookup)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(Sp%Gas%lookup)
  ub = UBOUND(Sp%Gas%lookup)
END IF
CALL spec_pack_alloc_info(pb, 2, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(Sp%Gas%lookup)) DEALLOCATE(Sp%Gas%lookup)
  IF (l_alloc) ALLOCATE(Sp%Gas%lookup(lb(1):ub(1), lb(2):ub(2)))
END IF
IF (l_alloc) THEN
  DO i = lb(2), ub(2)
    DO j = lb(1), ub(1)
      CALL spec_pack_field(pb, Sp%Gas%lookup(j, i)%nd_k_term)
      CALL spec_pack_field(pb, Sp%Gas%lookup(j, i)%nd_k_term_sb)
      CALL spec_pack_field(pb, Sp%Gas%lookup(j, i)%nd_k_term_t)
      CALL spec_pack_field(pb, Sp%Gas%lookup(j, i)%k)
      CALL spec_pack_field(pb, Sp%Gas%lookup(j, i)%k_sb)
      CALL spec_pack_field(pb, Sp%Gas%lookup(j, i)%k_t)
    END DO
  END DO
END IF

CALL spec_pack_field(pb, Sp%Gas%w_ses)
CALL spec_pack_field(pb, Sp%Gas%k_mix_gas)
CALL spec_pack_field(pb, Sp%Gas%f_mix)
CALL spec_pack_field(pb, Sp%Gas%n_t_lookup_gas)
CALL spec_pack_field(pb, Sp%Gas%t_lookup_gas)
CALL spec_pack_field(pb, Sp%Gas%l_doppler)
CALL spec_pack_field(pb, Sp%Gas%doppler_cor)
CALL spec_pack_field(pb, Sp%Gas%n_sub_band_gas)

! Gas sub-bands: an array of a derived type with array components
l_alloc = ALLOCATED(Sp%Gas%sub_band)
lb = 1
ub = 0
IF (l_alloc) THEN
  lb = LBOUND(Sp%Gas%sub_band)
  ub = UBOUND(Sp%Gas%sub_band)
END IF
CALL spec_pack_alloc_info(pb, 2, l_alloc, lb, ub)
IF (pb%i_mode == ip_spec_pack_unpack) THEN
  IF (ALLOCATED(Sp%Gas%sub_band)) DEALLOCATE(Sp%Gas%sub_band)
  IF (l_alloc) ALLOCATE(Sp%Gas%sub_band(lb(1):ub(1), lb(2):ub(2)))
END IF
IF (l_alloc) THEN
  DO j = lb(2), ub(2)
    DO i = lb(1), ub(1)
      CALL spec_pack_field(pb, Sp%Gas%sub_band(i, j)%nd_sub_band)
      CALL spec_pack_field(pb, Sp%Gas%sub_band(i, j)%k)
      CALL spec_pack_field(pb, Sp%Gas%sub_band(i, j)%w)
      CALL spec_pack_field(pb, Sp%Gas%sub_band(i, j)%wavelength)
    END DO
  END DO
END IF

CALL spec_pack_field(pb, Sp%Planck%thermal_coeff)
CALL spec_pack_field(pb, Sp%Planck%theta_planck_tbl)
CALL spec_pack_field(pb, Sp%Cont%n_band_continuum)
CALL spec_pack_field(pb, Sp%Cont%index_continuum)
CALL spec_pack_field(pb, Sp%Cont%i_scale_fnc_cont)
CALL spec_pack_field(pb, Sp%Cont%k_cont)
CALL spec_pack_field(pb, Sp%Cont%scale_cont)
CALL spec_pack_field(pb, Sp%Cont%p_ref_cont)
CALL spec_pack_field(pb, Sp%Cont%t_ref_cont)
CALL spec_pack_field(pb, Sp%Cont%k_cont_ses)
CALL spec_pack_field(pb, Sp%Cont%k_h2oc)
CALL spec_pack_field(pb, Sp%ContGen%n_band_cont)
CALL spec_pack_field(pb, Sp%ContGen%index_cont)
CALL spec_pack_field(pb, Sp%ContGen%index_cont_gas_1)
CALL spec_pack_field(pb, Sp%ContGen%index_cont_gas_2)
CALL spec_pack_field(pb, Sp%ContGen%i_band_k_cont)
CALL spec_pack_field(pb, Sp%ContGen%i_cont_overlap_band)
CALL spec_pack_field(pb, Sp%ContGen%i_scat_cont)
CALL spec_pack_field(pb, Sp%ContGen%l_cont_major)
CALL spec_pack_field(pb, Sp%ContGen%k_cont)
CALL spec_pack_field(pb, Sp%ContGen%w_cont)
CALL spec_pack_field(pb, Sp%ContGen%t_lookup_cont)
CALL spec_pack_field(pb, Sp%ContGen%k_lookup_cont)
CALL spec_pack_field(pb, Sp%Drop%l_drop_type)
CALL spec_pack_field(pb, Sp%Drop%i_drop_parm)
CALL spec_pack_field(pb, Sp%Drop%n_phf)
CALL spec_pack_field(pb, Sp%Drop%parm_list)
CALL spec_pack_field(pb, Sp%Drop%parm_min_dim)
CALL spec_pack_field(pb, Sp%Drop%parm_max_dim)
CALL spec_pack_field(pb, Sp%Aerosol%l_aero_spec)
CALL spec_pack_field(pb, Sp%Aerosol%type_aerosol)
CALL spec_pack_field(pb, Sp%Aerosol%i_aerosol_parm)
CALL spec_pack_field(pb, Sp%Aerosol%n_aerosol_phf_term)
CALL spec_pack_field(pb, Sp%Aerosol%nhumidity)
CALL spec_pack_field(pb, Sp%Aerosol%abs)
CALL spec_pack_field(pb, Sp%Aerosol%scat)
CALL spec_pack_field(pb, Sp%Aerosol%phf_fnc)
CALL spec_pack_field(pb, Sp%Aerosol%humidities)
CALL spec_pack_field(pb, Sp%Aerosol%i_aod_type)
CALL spec_pack_field(pb, Sp%Aerosol%aod_wavel)
CALL spec_pack_field(pb, Sp%Aerosol%aod_abs)
CALL spec_pack_field(pb, Sp%Aerosol%aod_scat)
CALL spec_pack_field(pb, Sp%Ice%l_ice_type)
CALL spec_pack_field(pb, Sp%Ice%i_ice_parm)
CALL spec_pack_field(pb, Sp%Ice%n_phf)
CALL spec_pack_field(pb, Sp%Ice%parm_list)
CALL spec_pack_field(pb, Sp%Ice%parm_min_dim)
CALL spec_pack_field(pb, Sp%Ice%parm_max_dim)
CALL spec_pack_field(pb, Sp%Var%index_sub_band)
CALL spec_pack_field(pb, Sp%Var%var_band_map)
CALL spec_pack_field(pb, Sp%Var%var_band_fraction)
CALL spec_pack_field(pb, Sp%Var%wavelength_sub_band)
CALL spec_pack_field(pb, Sp%Var%weight_uv_index)
CALL spec_pack_field(pb, Sp%Var%time)
CALL spec_pack_field(pb, Sp%Var%total_solar_flux)
CALL spec_pack_field(pb, Sp%Var%solar_flux_var_band)
CALL spec_pack_field(pb, Sp%Var%solar_flux_sub_band)
CALL spec_pack_field(pb, Sp%Var%rayleigh_coeff)
CALL spec_pack_field(pb, Sp%Photol%l_thermalise)
CALL spec_pack_field(pb, Sp%Photol%pathway_absorber)
CALL spec_pack_field(pb, Sp%Photol%pathway_products)
CALL spec_pack_field(pb, Sp%Photol%n_t_lookup_photol)
CALL spec_pack_field(pb, Sp%Photol%n_wl_lookup_photol)
CALL spec_pack_field(pb, Sp%Photol%qy_sub)
CALL spec_pack_field(pb, Sp%Photol%t_lookup_photol)
CALL spec_pack_field(pb, Sp%Photol%wl_lookup_photol)
CALL spec_pack_field(pb, Sp%Photol%quantum_yield)
CALL spec_pack_field(pb, Sp%Photol%threshold_wavelength)
CALL spec_pack_field(pb, Sp%Map%n_sub_band_k)
CALL spec_pack_field(pb, Sp%Map%list_sub_band_k)
CALL spec_pack_field(pb, Sp%Map%weight_sub_band_k)
CALL spec_pack_field(pb, Sp%Map%n_k_sub_band)
CALL spec_pack_field(pb, Sp%Map%list_k_sub_band)
CALL spec_pack_field(pb, Sp%Map%weight_k_sub_band)
CALL spec_pack_field(pb, Sp%Map%weight_k_major)

END SUBROUTINE spec_pack_walk
!------------------------------------------------------------------------------

END MODULE def_spectrum
