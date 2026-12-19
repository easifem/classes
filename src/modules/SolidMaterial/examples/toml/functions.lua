-- functions of space for the tests of SolidMaterial_

function youngsModulusX(x, y, z, t)
  return 100.0 * (1.0 + x)
end

-- uses t: with the dummy t = 0 it equals youngsModulusX
function youngsModulusXT(x, y, z, t)
  return 100.0 * (1.0 + x) + 1000.0 * t
end
