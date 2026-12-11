-- Neumann data for ApplySurfaceNeumannBC_test_2, the same as Flux in
-- ApplySurfaceNeumannBC_test_2.F90
function Flux(x, y, z, t)
  x = 0.1 * x
  y = 0.1 * y
  return (1 + 2 * x - 3 * y + x ^ 2 + 2 * y ^ 2) * (1 + 3 * t)
end
