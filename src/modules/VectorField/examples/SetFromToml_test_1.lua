-- Vector function for SetFromToml_test_1, the same as velocity in
-- SetFromToml_test_1.F90
function Velocity(x, y, z, t)
  return x + 2 * y, 3 - x
end
