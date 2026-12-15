acase = 'FFFFF' ! K, Lambda, G, Mu, Nu
isok = PRESENT(K); IF (isok) acase(1:1) = 'T'
isok = PRESENT(lambda); IF (isok) acase(2:2) = 'T'
isok = PRESENT(G); IF (isok) acase(3:3) = 'T'
isok = PRESENT(mu); IF (isok) acase(4:4) = 'T'
isok = PRESENT(nu); IF (isok) acase(5:5) = 'T'

SELECT CASE (acase)
CASE ('TTFFF')
  ! isK isLambda
  ans = math%nine * K * (K - lambda) / (math%three * K - lambda)

CASE ('TFTFF')
  ! isK isG
  ans = math%nine * K * G / (math%three * K + G)

CASE ('TFFTF')
  ! isK isMu
  ans = math%nine * K * mu / (math%three * K + mu)

CASE ('TFFFT')
  ! isK isNu
  ans = math%three * K * (math%one - math%two * nu)

CASE ('FTTFF')
  ! isLambda isG
  ans = G * (math%three * lambda + math%two * G) / (lambda + G)

CASE ('FTFTF')
  ! isLambda isMu
  ans = mu * (math%three * lambda + math%two * mu) / (lambda + mu)

CASE ('FTFFT')
  ! isLambda isNu
  ans = lambda * (math%one + nu) * (math%one - math%two * nu) / nu

CASE ('FFTFT')
  ! isG isNu
  ans = math%two * G * (math%one + nu)

CASE ('FFFTT')
  ! isMu isNu
  ans = math%two * mu * (math%one + nu)

#ifdef DEBUG_VER
CASE DEFAULT
CALL AssertError1(.FALSE., myName, &
                  'No case found for acase='//acase)
#endif
END SELECT
