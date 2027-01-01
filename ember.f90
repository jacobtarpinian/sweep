program ember
  implicit none
  real(8) :: tmax, demb, wind
  real(8) :: t, dt, x, z, u, w, k

  ! Settings
  tmax = 10.0d0
  demb = 0.008d0
  wind = 5.0d0

  ! Starting point: 200 m up, not moving
  t = 0.0d0
  dt = 0.01d0
  x = 0.0d0
  z = 200.0d0
  u = 0.0d0
  w = 0.0d0
  k = 0.004d0 / demb

  ! Move the ember until time runs out or it lands
  do while (t < tmax .and. z > 0.0d0)
    u = u + k * (wind - u) * dt
    w = w - (9.81d0 + k * w) * dt
    x = x + u * dt
    z = z + w * dt
    t = t + dt
  end do

  print '(a, f8.2, a)', 'time     = ', t, ' s'
  print '(a, f8.2, a)', 'height   = ', max(z, 0.0d0), ' m'
  print '(a, f8.2, a)', 'distance = ', x, ' m'
end program ember

