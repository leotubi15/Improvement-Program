module snap_loading_model
  use iso_fortran_env, only: real64, output_unit, error_unit
  implicit none
  private
  public :: run_sweep

  integer, parameter :: dp = real64
  integer, parameter :: full_count = 64
  integer, parameter :: smoke_count = 8
  real(dp), parameter :: mass = 1.0_dp
  real(dp), parameter :: base_stiffness = 1000.0_dp
  real(dp), parameter :: force_amplitude = 8.0_dp
  real(dp), parameter :: duration = 20.0_dp
  real(dp), parameter :: base_dt = 0.001_dp
  real(dp), parameter :: section_area = 1.0e-4_dp

contains

  subroutine run_sweep(lane, block_index, block_size, output_dir)
    character(len=*), intent(in) :: lane, output_dir
    integer, intent(in) :: block_index, block_size
    real(dp) :: gap, snap_ratio, damping_ratio
    real(dp) :: max_tension, max_force, max_displacement, energy, coarse_peak, convergence
    integer :: total, first_case, last_case, expected, case_number, completed_count, skipped_count
    integer :: csv_unit, io_status, i, comma, checkpoint_unit, snap_events
    logical :: exists, done(32)
    character(len=256) :: csv_path, json_path, line
    character(len=16) :: case_id, saved_id, saved_last_id

    if (lane /= 'full' .and. lane /= 'smoke') then
      write(error_unit, '(A)') 'ERROR: lane must be full or smoke'
      error stop 2
    end if
    if (block_index < 0 .or. block_size < 1 .or. block_size > 32) then
      write(error_unit, '(A)') 'ERROR: block must be nonnegative and block_size must be 1..32'
      error stop 2
    end if

    total = full_count
    if (lane == 'smoke') total = smoke_count
    first_case = block_index * block_size + 1
    if (first_case > total) then
      write(error_unit, '(A,I0,A,I0)') 'ERROR: block ', block_index, ' is outside lane size ', total
      error stop 2
    end if
    last_case = min(total, first_case + block_size - 1)
    expected = last_case - first_case + 1
    done = .false.
    completed_count = 0
    skipped_count = 0
    saved_last_id = ''

    write(csv_path, '(A,"/",A,"/block-",I3.3,".csv")') trim(output_dir), trim(lane), block_index
    write(json_path, '(A,"/",A,"/block-",I3.3,".json")') trim(output_dir), trim(lane), block_index
    inquire(file=trim(csv_path), exist=exists)
    if (exists) then
      open(newunit=csv_unit, file=trim(csv_path), status='old', action='read', iostat=io_status)
      if (io_status /= 0) then
        write(error_unit, '(A)') 'ERROR: cannot read existing block CSV: ' // trim(csv_path)
        error stop 1
      end if
      read(csv_unit, '(A)', iostat=io_status) line
      do while (io_status == 0)
        read(csv_unit, '(A)', iostat=io_status) line
        if (io_status /= 0) exit
        comma = index(line, ',')
        if (comma <= 1) cycle
        saved_id = ''
        saved_id = line(:min(comma - 1, len(saved_id)))
        do i = first_case, last_case
          call make_case_id(lane, i, case_id)
          if (trim(saved_id) == trim(case_id)) then
            done(i - first_case + 1) = .true.
            saved_last_id = saved_id
          end if
        end do
      end do
      close(csv_unit)
    end if

    do i = 1, expected
      if (done(i)) then
        completed_count = completed_count + 1
        skipped_count = skipped_count + 1
      end if
    end do

    if (.not. exists) then
      open(newunit=csv_unit, file=trim(csv_path), status='new', action='write', iostat=io_status)
      if (io_status /= 0) then
        write(error_unit, '(A)') 'ERROR: cannot create block CSV: ' // trim(csv_path)
        error stop 1
      end if
      write(csv_unit, '(A)') 'case_id,gap_m,snap_stiffness_ratio,damping_ratio,max_tension_N,max_tension_MPa,' // &
                             'max_force_N,snap_amplification,energy_dissipated_J,convergence_rel,snap_events'
      flush(csv_unit)
    else
      open(newunit=csv_unit, file=trim(csv_path), status='old', position='append', action='write', iostat=io_status)
      if (io_status /= 0) then
        write(error_unit, '(A)') 'ERROR: cannot append block CSV: ' // trim(csv_path)
        error stop 1
      end if
    end if

    call write_checkpoint(trim(json_path), lane, block_index, block_size, total, completed_count, expected, &
                          trim(saved_last_id), &
                          checkpoint_unit)
    close(checkpoint_unit)

    do case_number = first_case, last_case
      call make_case_id(lane, case_number, case_id)
      if (done(case_number - first_case + 1)) cycle
      call case_parameters(lane, case_number, gap, snap_ratio, damping_ratio)

      call simulate(gap, snap_ratio, damping_ratio, base_dt, max_tension, max_force, max_displacement, &
                    energy, last_case_events=snap_events)
      coarse_peak = max_displacement
      call simulate(gap, snap_ratio, damping_ratio, base_dt / 2.0_dp, max_tension, max_force, max_displacement, &
                    energy, last_case_events=snap_events)
      convergence = abs(max_displacement - coarse_peak) / max(max_displacement, tiny(1.0_dp))

      write(csv_unit, '(A,",",ES15.7,",",F7.3,",",F7.3,",",ES15.7,",",ES15.7,",",ES15.7,",",ES15.7, &
                        ",",ES15.7,",",ES15.7,",",I0)') &
        trim(case_id), gap, snap_ratio, damping_ratio, max_tension, max_tension / section_area / 1.0e6_dp, &
        max_force, max_displacement / (force_amplitude / base_stiffness), energy, convergence, snap_events
      flush(csv_unit)
      completed_count = completed_count + 1
      call write_checkpoint(trim(json_path), lane, block_index, block_size, total, completed_count, expected, &
                            trim(case_id), checkpoint_unit)
      close(checkpoint_unit)
      write(output_unit, '(A,1X,A,1X,A,ES12.4,1X,A,ES12.4,1X,A,ES12.4,1X,A,ES12.4)') &
        'CASE', trim(case_id), 'max_force_N=', max_force, 'snap_amp=', &
        max_displacement / (force_amplitude / base_stiffness), 'energy_J=', energy, 'dt_rel=', convergence
      flush(output_unit)
    end do
    close(csv_unit)
    write(output_unit, '(A,A,A,I0,A,I0,A,I0,A,I0,A,I0,A,A)') 'BLOCK_SUMMARY lane=', trim(lane), ' block=', block_index, &
      ' completed=', completed_count, '/', expected, ' skipped=', skipped_count, ' remaining=', &
      expected - completed_count, ' csv=', trim(csv_path)
    flush(output_unit)
  end subroutine run_sweep

  subroutine make_case_id(lane, index, case_id)
    character(len=*), intent(in) :: lane
    integer, intent(in) :: index
    character(len=16), intent(out) :: case_id
    character(len=1) :: prefix
    prefix = 'F'
    if (lane == 'smoke') prefix = 'S'
    write(case_id, '(A,"-",I3.3)') prefix, index
  end subroutine make_case_id

  subroutine case_parameters(lane, index, gap, snap_ratio, damping_ratio)
    character(len=*), intent(in) :: lane
    integer, intent(in) :: index
    real(dp), intent(out) :: gap, snap_ratio, damping_ratio
    integer :: g, s, d, offset
    real(dp), parameter :: full_gaps(4) = [0.002_dp, 0.004_dp, 0.006_dp, 0.008_dp]
    real(dp), parameter :: full_ratios(4) = [1.2_dp, 1.5_dp, 1.8_dp, 2.1_dp]
    real(dp), parameter :: full_damping(4) = [0.02_dp, 0.05_dp, 0.10_dp, 0.20_dp]
    real(dp), parameter :: smoke_gaps(2) = [0.003_dp, 0.007_dp]
    real(dp), parameter :: smoke_ratios(2) = [1.5_dp, 2.0_dp]
    real(dp), parameter :: smoke_damping(2) = [0.05_dp, 0.15_dp]

    if (lane == 'smoke') then
      offset = index - 1
      g = offset / 4 + 1
      s = mod(offset / 2, 2) + 1
      d = mod(offset, 2) + 1
      gap = smoke_gaps(g)
      snap_ratio = smoke_ratios(s)
      damping_ratio = smoke_damping(d)
    else
      offset = index - 1
      g = offset / 16 + 1
      s = mod(offset / 4, 4) + 1
      d = mod(offset, 4) + 1
      gap = full_gaps(g)
      snap_ratio = full_ratios(s)
      damping_ratio = full_damping(d)
    end if
  end subroutine case_parameters

  subroutine simulate(gap, snap_ratio, damping_ratio, dt_requested, max_tension, max_force, max_displacement, &
                      energy, last_case_events)
    real(dp), intent(in) :: gap, snap_ratio, damping_ratio, dt_requested
    real(dp), intent(out) :: max_tension, max_force, max_displacement, energy
    integer, intent(out) :: last_case_events
    real(dp) :: x, v, e, t, dt, omega, damping, force, restoring, previous_abs
    real(dp) :: x2, v2, e2, dx1, dv1, de1, dx2, dv2, de2, dx3, dv3, de3, dx4, dv4, de4
    integer :: nsteps, step

    nsteps = nint(duration / dt_requested)
    dt = duration / real(nsteps, dp)
    omega = 0.75_dp * sqrt(base_stiffness / mass)
    damping = 2.0_dp * damping_ratio * sqrt(base_stiffness * mass)
    x = 0.0_dp
    v = 0.0_dp
    e = 0.0_dp
    t = 0.0_dp
    max_tension = 0.0_dp
    max_force = 0.0_dp
    max_displacement = 0.0_dp
    last_case_events = 0
    previous_abs = abs(x)

    do step = 1, nsteps
      call derivatives(x, v, t, gap, snap_ratio, damping, omega, dx1, dv1, de1)
      x2 = x + 0.5_dp * dt * dx1
      v2 = v + 0.5_dp * dt * dv1
      e2 = e + 0.5_dp * dt * de1
      call derivatives(x2, v2, t + 0.5_dp * dt, gap, snap_ratio, damping, omega, dx2, dv2, de2)
      x2 = x + 0.5_dp * dt * dx2
      v2 = v + 0.5_dp * dt * dv2
      e2 = e + 0.5_dp * dt * de2
      call derivatives(x2, v2, t + 0.5_dp * dt, gap, snap_ratio, damping, omega, dx3, dv3, de3)
      x2 = x + dt * dx3
      v2 = v + dt * dv3
      e2 = e + dt * de3
      call derivatives(x2, v2, t + dt, gap, snap_ratio, damping, omega, dx4, dv4, de4)

      x = x + dt * (dx1 + 2.0_dp * dx2 + 2.0_dp * dx3 + dx4) / 6.0_dp
      v = v + dt * (dv1 + 2.0_dp * dv2 + 2.0_dp * dv3 + dv4) / 6.0_dp
      e = e + dt * (de1 + 2.0_dp * de2 + 2.0_dp * de3 + de4) / 6.0_dp
      t = t + dt
      restoring = spring_force(x, gap, snap_ratio)
      force = force_amplitude * sin(omega * t)
      max_tension = max(max_tension, restoring)
      max_force = max(max_force, abs(restoring), abs(force))
      max_displacement = max(max_displacement, abs(x))
      if (previous_abs < 2.0_dp * gap .and. abs(x) >= 2.0_dp * gap) last_case_events = last_case_events + 1
      previous_abs = abs(x)
    end do
    energy = e
  end subroutine simulate

  subroutine derivatives(x, v, t, gap, snap_ratio, damping, omega, dx, dv, de)
    real(dp), intent(in) :: x, v, t, gap, snap_ratio, damping, omega
    real(dp), intent(out) :: dx, dv, de
    real(dp) :: external_force
    external_force = force_amplitude * sin(omega * t)
    dx = v
    dv = (external_force - damping * v - spring_force(x, gap, snap_ratio)) / mass
    de = damping * v * v
  end subroutine derivatives

  pure function spring_force(x, gap, snap_ratio) result(force)
    real(dp), intent(in) :: x, gap, snap_ratio
    real(dp) :: force, excess, negative_stiffness, cubic_stiffness, direction
    excess = max(abs(x) - gap, 0.0_dp)
    direction = sign(1.0_dp, x)
    negative_stiffness = snap_ratio * base_stiffness
    cubic_stiffness = negative_stiffness / (4.0_dp * gap * gap)
    force = base_stiffness * x + direction * (-negative_stiffness * excess + cubic_stiffness * excess**3)
  end function spring_force

  subroutine write_checkpoint(path, lane, block_index, block_size, total, completed, expected, last_case, unit)
    character(len=*), intent(in) :: path, lane, last_case
    integer, intent(in) :: block_index, block_size, total, completed, expected
    integer, intent(out) :: unit
    integer :: io_status
    logical :: is_complete
    is_complete = completed == expected
    open(newunit=unit, file=path, status='replace', action='write', iostat=io_status)
    if (io_status /= 0) then
      write(error_unit, '(A)') 'ERROR: cannot write checkpoint JSON: ' // trim(path)
      error stop 1
    end if
    write(unit, '(A)') '{'
    write(unit, '(A,A,A)') '  "lane": "', trim(lane), '",'
    write(unit, '(A,I0,A)') '  "block": ', block_index, ','
    write(unit, '(A,I0,A)') '  "block_size": ', block_size, ','
    write(unit, '(A,I0,A)') '  "sweep_cases": ', total, ','
    write(unit, '(A,I0,A)') '  "expected_in_block": ', expected, ','
    write(unit, '(A,I0,A)') '  "completed_in_block": ', completed, ','
    write(unit, '(A,A,A)') '  "last_case": "', trim(last_case), '",'
    if (is_complete) then
      write(unit, '(A)') '  "status": "complete"'
    else
      write(unit, '(A)') '  "status": "in_progress"'
    end if
    write(unit, '(A)') '}'
    flush(unit)
  end subroutine write_checkpoint

end module snap_loading_model

program snap_loading
  use snap_loading_model, only: run_sweep
  use iso_fortran_env, only: error_unit
  implicit none
  character(len=16) :: lane
  character(len=256) :: argument, output_dir
  integer :: block_index, block_size, io_status

  if (command_argument_count() /= 4) then
    write(error_unit, '(A)') 'Usage: snap_loading <smoke|full> <block-index> <block-size> <output-dir>'
    error stop 2
  end if
  call get_command_argument(1, lane)
  call get_command_argument(2, argument)
  read(argument, *, iostat=io_status) block_index
  if (io_status /= 0) error stop 'invalid block index'
  call get_command_argument(3, argument)
  read(argument, *, iostat=io_status) block_size
  if (io_status /= 0) error stop 'invalid block size'
  call get_command_argument(4, output_dir)
  call run_sweep(trim(lane), block_index, block_size, trim(output_dir))
end program snap_loading
