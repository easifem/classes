-- functions of space for the tests of MaterialPointProperty_

-- positive on the mesh [0, 2] x [0, 2]
function youngsModulusX(x, y, z, t)
  return 100.0 * (1.0 + x)
end

-- a function of space with the same value everywhere
function youngsModulusFlat(x, y, z, t)
  return 200.0
end
