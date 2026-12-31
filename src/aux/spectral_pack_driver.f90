! *****************************COPYRIGHT*******************************
! (C) Crown copyright Met Office. All rights reserved.
! For further details please refer to the file COPYRIGHT.txt
! which you should have received as part of this distribution.
! *****************************COPYRIGHT*******************************
!
! Round-trip test of the serial packing of spectral and McICA data
! (get_spectrum / set_spectrum and get_mcica / set_mcica with packed
! arrays), as used by host models that read on one process and send
! the data to the others.
!
! Usage:
!   spectral_pack_driver spectrum <spectral_file> [sw|lw]
!     Read the file as 'orig', pack it, unpack it as 'copy', pack 'copy'
!     again and check the two packed forms are bit-identical (this
!     covers every component's allocation status, bounds and values).
!     With sw or lw, also check that runes gives bit-identical fluxes
!     and heating rates with 'orig' and 'copy' on a test profile.
!   spectral_pack_driver mcica <mcica_data_file> <sw_file> <lw_file>
!     The same round trip for McICA data.
!
! Prints PASS and exits with status 0, or prints FAIL and stops with
! status 1.

program spectral_pack_driver

  use socrates_set_spectrum, only: set_spectrum, get_spectrum, &
                                   set_mcica, get_mcica
  use realtype_rd, only: RealK

  implicit none

  integer, parameter :: n_instances = 4
  integer, parameter :: arglength = 1024

  character(len=arglength) :: mode, arg2, arg3, arg4
  integer, allocatable :: p_int(:), q_int(:)
  real(RealK), allocatable :: p_real(:), q_real(:)
  logical, allocatable :: p_log(:), q_log(:)
  logical :: l_ok

  if (command_argument_count() < 2) call usage()
  call get_command_argument(1, mode)
  call get_command_argument(2, arg2)

  select case (trim(mode))

  case ('spectrum')
    arg3 = ''
    if (command_argument_count() >= 3) call get_command_argument(3, arg3)
    if (arg3 /= '' .and. arg3 /= 'sw' .and. arg3 /= 'lw') call usage()

    call set_spectrum(n_instances=n_instances, spectrum_name='orig', &
      spectral_file=trim(arg2), l_all_gases=.true.)
    call get_spectrum('orig', spectrum_int=p_int, spectrum_real=p_real, &
      spectrum_log=p_log)
    call set_spectrum(spectrum_name='copy', spectrum_int=p_int, &
      spectrum_real=p_real, spectrum_log=p_log)
    call get_spectrum('copy', spectrum_int=q_int, spectrum_real=q_real, &
      spectrum_log=q_log)

    write(*, '(a, i0, a, i0, a, i0, a)') 'Packed spectrum: ', &
      size(p_int), ' integers, ', size(p_real), ' reals, ', &
      size(p_log), ' logicals'
    l_ok = same_int(p_int, q_int, 'integers') .and. &
           same_real(p_real, q_real, 'reals') .and. &
           same_log(p_log, q_log, 'logicals')
    if (l_ok .and. arg3 /= '') l_ok = same_runes(trim(arg3))

  case ('mcica')
    if (command_argument_count() < 4) call usage()
    call get_command_argument(3, arg3)
    call get_command_argument(4, arg4)

    call set_spectrum(n_instances=n_instances, spectrum_name='sw', &
      spectral_file=trim(arg3), l_all_gases=.true.)
    call set_spectrum(spectrum_name='lw', spectral_file=trim(arg4), &
      l_all_gases=.true.)
    call set_mcica(trim(arg2), 'sw', 'lw')

    ! Copies of the spectra, then of the McICA data attached to them
    call get_spectrum('sw', spectrum_int=p_int, spectrum_real=p_real, &
      spectrum_log=p_log)
    call set_spectrum(spectrum_name='sw_copy', spectrum_int=p_int, &
      spectrum_real=p_real, spectrum_log=p_log)
    call get_spectrum('lw', spectrum_int=p_int, spectrum_real=p_real, &
      spectrum_log=p_log)
    call set_spectrum(spectrum_name='lw_copy', spectrum_int=p_int, &
      spectrum_real=p_real, spectrum_log=p_log)

    call get_mcica('sw', 'lw', p_int, p_real)
    call set_mcica(sw_spectrum_name='sw_copy', lw_spectrum_name='lw_copy', &
      mcica_int=p_int, mcica_real=p_real)
    call get_mcica('sw_copy', 'lw_copy', q_int, q_real)

    write(*, '(a, i0, a, i0, a)') 'Packed McICA data: ', &
      size(p_int), ' integers, ', size(p_real), ' reals'
    l_ok = same_int(p_int, q_int, 'integers') .and. &
           same_real(p_real, q_real, 'reals')

  case default
    call usage()
  end select

  if (l_ok) then
    write(*, '(a)') 'PASS'
  else
    write(*, '(a)') 'FAIL'
    stop 1
  end if

contains

  subroutine usage()
    write(*, '(a)') 'Usage: spectral_pack_driver spectrum ' // &
      '<spectral_file> [sw|lw]'
    write(*, '(a)') '       spectral_pack_driver mcica ' // &
      '<mcica_data_file> <sw_spectral_file> <lw_spectral_file>'
    stop 1
  end subroutine usage


  logical function same_int(a, b, label)
    integer, intent(in) :: a(:), b(:)
    character(len=*), intent(in) :: label
    same_int = size(a) == size(b)
    if (same_int) same_int = all(a == b)
    if (.not. same_int) write(*, '(3a)') 'Re-packed ', label, ' differ'
  end function same_int


  logical function same_real(a, b, label)
    ! Bitwise comparison (also for NaN or unset values)
    real(RealK), intent(in) :: a(:), b(:)
    character(len=*), intent(in) :: label
    same_real = size(a) == size(b)
    if (same_real) same_real = all(transfer(a, (/ 0 /)) == &
                                   transfer(b, (/ 0 /)))
    if (.not. same_real) write(*, '(3a)') 'Re-packed ', label, ' differ'
  end function same_real


  logical function same_log(a, b, label)
    logical, intent(in) :: a(:), b(:)
    character(len=*), intent(in) :: label
    same_log = size(a) == size(b)
    if (same_log) same_log = all(a .eqv. b)
    if (.not. same_log) write(*, '(3a)') 'Re-packed ', label, ' differ'
  end function same_log


  logical function same_runes(region)
    ! Run runes on a test profile with the 'orig' and 'copy' spectra and
    ! check that fluxes and heating rates are bit-identical.

    use socrates_runes, only: runes, StrDiag, &
                              ip_source_illuminate, ip_source_thermal
    use realtype_rd, only: RealExt

    character(len=*), intent(in) :: region

    integer, parameter :: n_profile = 1
    integer, parameter :: n_layer = 20
    real(RealExt), parameter :: grav_acc = 9.80665_RealExt
    real(RealExt), parameter :: r_gas_dry = 287.026_RealExt
    real(RealExt), parameter :: cp_air_dry = 1005.0_RealExt

    real(RealExt) :: p_level(n_profile, 0:n_layer)
    real(RealExt) :: t_level(n_profile, 0:n_layer)
    real(RealExt) :: p_layer(n_profile, n_layer)
    real(RealExt) :: t_layer(n_profile, n_layer)
    real(RealExt) :: d_mass(n_profile, n_layer)
    real(RealExt) :: density(n_profile, n_layer)
    real(RealExt) :: heat_capacity(n_profile, n_layer)
    real(RealExt) :: h2o(n_profile, n_layer)
    real(RealExt) :: o3(n_profile, n_layer)
    real(RealExt) :: t_ground(n_profile)
    real(RealExt) :: cos_zenith_angle(n_profile)
    real(RealExt) :: solar_irrad(n_profile)
    real(RealExt), target :: flux_up(n_profile, 0:n_layer, 2)
    real(RealExt), target :: flux_down(n_profile, 0:n_layer, 2)
    real(RealExt), target :: heating_rate(n_profile, n_layer, 2)
    type(StrDiag) :: diag
    character(len=4) :: spectrum_name(2)
    integer :: i, k

    ! Simple column: pressure from 1 Pa to 1000 hPa, warm at the surface
    do i = 0, n_layer
      p_level(1, i) = 1.0_RealExt &
        + (1.0e+05_RealExt - 1.0_RealExt) * real(i, RealExt) / n_layer
      t_level(1, i) = 200.0_RealExt &
        + 90.0_RealExt * p_level(1, i) / 1.0e+05_RealExt
    end do
    do i = 1, n_layer
      p_layer(1, i) = 0.5_RealExt * (p_level(1, i-1) + p_level(1, i))
      t_layer(1, i) = 0.5_RealExt * (t_level(1, i-1) + t_level(1, i))
      d_mass(1, i) = (p_level(1, i) - p_level(1, i-1)) / grav_acc
      density(1, i) = p_layer(1, i) / (r_gas_dry * t_layer(1, i))
      heat_capacity(1, i) = d_mass(1, i) * cp_air_dry
      h2o(1, i) = 4.0e-06_RealExt &
        + 1.0e-02_RealExt * (p_layer(1, i) / 1.0e+05_RealExt)**3
      o3(1, i) = 1.0e-06_RealExt
    end do
    t_ground = t_level(:, n_layer)
    cos_zenith_angle = 0.5_RealExt
    solar_irrad = 1361.0_RealExt

    spectrum_name(1) = 'orig'
    spectrum_name(2) = 'copy'
    do k = 1, 2
      ! Keep the 0:n_layer bounds of the level arrays
      diag%flux_up(1:, 0:) => flux_up(:, :, k)
      diag%flux_down(1:, 0:) => flux_down(:, :, k)
      diag%heating_rate => heating_rate(:, :, k)
      if (region == 'sw') then
        call runes(n_profile=n_profile, n_layer=n_layer, diag=diag, &
          spectrum_name=trim(spectrum_name(k)), &
          i_source=ip_source_illuminate, &
          p_layer=p_layer, t_layer=t_layer, mass=d_mass, &
          density=density, layer_heat_capacity=heat_capacity, &
          h2o=h2o, o3=o3, co2_mix_ratio=6.0e-04_RealExt, &
          n2o_mix_ratio=4.7255e-07_RealExt, &
          ch4_mix_ratio=9.637e-07_RealExt, &
          o2_mix_ratio=0.23139_RealExt, &
          cos_zenith_angle=cos_zenith_angle, solar_irrad=solar_irrad, &
          l_grey_albedo=.true., grey_albedo=0.06_RealExt, &
          l_rayleigh=.true., l_invert=.false.)
      else
        call runes(n_profile=n_profile, n_layer=n_layer, diag=diag, &
          spectrum_name=trim(spectrum_name(k)), &
          i_source=ip_source_thermal, &
          p_layer=p_layer, t_layer=t_layer, t_level=t_level, &
          t_ground=t_ground, mass=d_mass, &
          density=density, layer_heat_capacity=heat_capacity, &
          h2o=h2o, o3=o3, co2_mix_ratio=6.0e-04_RealExt, &
          n2o_mix_ratio=4.7255e-07_RealExt, &
          ch4_mix_ratio=9.637e-07_RealExt, &
          l_grey_albedo=.true., grey_albedo=0.0_RealExt, &
          l_invert=.false.)
      end if
    end do

    same_runes = all(transfer(flux_up(:, :, 1), (/ 0 /)) == &
                     transfer(flux_up(:, :, 2), (/ 0 /))) .and. &
                 all(transfer(flux_down(:, :, 1), (/ 0 /)) == &
                     transfer(flux_down(:, :, 2), (/ 0 /))) .and. &
                 all(transfer(heating_rate(:, :, 1), (/ 0 /)) == &
                     transfer(heating_rate(:, :, 2), (/ 0 /)))
    write(*, '(3a, es23.15)') 'runes ', region, &
      ' surface flux down (orig): ', flux_down(1, n_layer, 1)
    if (.not. same_runes) write(*, '(3a)') 'runes ', region, &
      ' fluxes or heating rates differ between orig and copy'
  end function same_runes

end program spectral_pack_driver
