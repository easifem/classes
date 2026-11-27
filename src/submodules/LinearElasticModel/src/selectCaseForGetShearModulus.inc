acase = 'FFFF' ! K, E, Lambda, Nu

isok = PRESENT(K); IF (isok) acase(1:1) = 'T'
isok = PRESENT(E); IF (isok) acase(2:2) = 'T'
isok = PRESENT(lambda); IF (isok) acase(3:3) = 'T'
isok = PRESENT(nu); IF (isok) acase(4:4) = 'T'

SELECT CASE (acase)
CASE ('TTFF')
  ! isK isE
  ans = math%three * K * E / (math%nine * K - E)

CASE ('TFTF')
  ! isK isLambda
  ans = 1.5_DFP * (K - lambda)

CASE ('TFFT')
  ! isK isNu
  ans = 1.5_DFP * K * (math%one - math%two * nu) / (math%one + nu)

CASE ('FTTF')
  ! isE isLambda
  r = E**2 + math%nine * lambda**2 + math%two * E * lambda
  r = SQRT(r)
  ans = math%one_by_four * (E - math%three * lambda + r)

CASE ('FTFT')
  ! isE isNu
  ans = math%half * E / (math%one + nu)

CASE ('FFTT')
  ! isLambda isNu
  ans = lambda * (math%one - math%two * nu) / math%two / nu

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(.FALSE., myName, &
                    'No case found for acase='//acase)
#endif
END SELECT

