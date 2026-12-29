! 2つの銀河の衝突。すべての星の組の重力を GPU で計算します（64ステップごとに1枚の画像）
! 計算する組は全部で170億。GPU がないと1分以上かかります（N を小さくすると速くなります）
program gravity
  implicit none
  integer, parameter :: N = 8192, W = 640, H = 480, FRAMES = 4, STEPS = 64
  real, parameter :: DT = 0.02, SOFT = 0.004
  real, allocatable :: x(:, :), v(:, :), a(:, :), mass(:)
  integer :: i, j, frame, step, u
  integer :: light(W, H)
  character(len=1) :: image(W, H)
  character(len=12) :: name
  real :: r, phi, s
  integer(kind=8) :: t0, t1, rate
  allocate (x(3, N), v(3, N), a(3, N), mass(N))
  mass = 0.3 / N
  call random_number(a)
  do i = 1, N                                  ! 円盤：中心に近いほど速く回る
    s = merge(1.0, -1.0, i <= N / 2)
    if (i == 1 .or. i == N) then               ! 中心にある重い核
      mass(i) = 1
      r = 0
      phi = 0
    else
      r = 0.12 + 1.0 * a(1, i)
      phi = 6.2831853 * a(2, i)
    end if
    x(:, i) = [1.6 * s + r * cos(phi), 0.7 * s + r * sin(phi) * 0.8, 0.6 * s * r * sin(phi)]
    v(:, i) = [-0.45 * s, 0.0, 0.0]
    if (r > 0) v(:, i) = v(:, i) + [-sin(phi), 0.8 * cos(phi), 0.6 * s * cos(phi)] * r / sqrt(sqrt(r * r + SOFT)**3)
  end do
  call system_clock(t0, rate)
  do frame = 1, FRAMES
    do step = 1, STEPS
      do concurrent (integer :: k = 1:N)
        block
          real :: f(3), d(3), q
          integer :: m
          f = 0
          do m = 1, N
            d = x(:, m) - x(:, k)
            q = d(1) * d(1) + d(2) * d(2) + d(3) * d(3) + SOFT
            f = f + d * (mass(m) / (q * sqrt(q)))
          end do
          a(:, k) = f
        end block
      end do
      v = v + DT * a
      x = x + DT * v
    end do
    light = 0
    do i = 1, N
      j = nint(H / 2 - x(2, i) * 110)
      if (abs(x(1, i)) * 110 >= W / 2 - 2 .or. j < 1 .or. j > H) cycle
      associate (p => light(nint(W / 2 + x(1, i) * 110), j))
        p = p + 1
      end associate
    end do
    image = achar(min(255, int(110 * sqrt(real(light)))))
    write (name, '(a, i0, a)') 'galaxy', frame, '.pgm'
    open (newunit=u, file=name, access='stream', form='unformatted', status='replace', action='write')
    write (u) 'P5 640 480 255' // achar(10), image
    close (u)
  end do
  call system_clock(t1)
  r = real(t1 - t0) / rate
  print '(i0, a, f0.2, a, f0.1, a)', FRAMES * STEPS, ' steps in ', r, ' s: ', 1.0e-9 * N * N * FRAMES * STEPS / r, &
    ' billion pairs per second'
end program gravity
