! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(LinearElasticModelUtility) Methods
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEVariable_Method, ONLY: FEVariableLen => GetLen
USE FEVariable_Method, ONLY: OPERATOR(*)
USE FEVariable_Method, ONLY: OPERATOR(**)
USE FEVariable_Method, ONLY: OPERATOR(+)
USE FEVariable_Method, ONLY: OPERATOR(-)
USE FEVariable_Method, ONLY: OPERATOR(/)
USE FEVariable_Method, ONLY: Sqrt
USE InputUtility, ONLY: Input

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LinearElasticModelUtility@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                               Get_3D_C_invC
!----------------------------------------------------------------------------

MODULE PROCEDURE Get_3D_C_invC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Get_3D_C_invC()"
#endif

REAL(DFP) :: a

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

C = math%zero
invC = math%zero
a = youngsModulus / (math%one + nu) / (math%one - math%two * nu)
C(1, 1) = (math%one - nu) * a
C(2, 2) = C(1, 1)
C(3, 3) = C(1, 1)
C(4, 4) = a * math%half * (math%one - math%two * nu)
C(5, 5) = C(4, 4)
C(6, 6) = C(4, 4)
C(1, 2) = nu * a
C(1, 3) = C(1, 2)
C(2, 1) = C(1, 2)
C(2, 3) = C(1, 2)
C(3, 1) = C(1, 2)
C(3, 2) = C(1, 2)
a = math%one / youngsModulus
invC(1, 1) = a
invC(2, 2) = invC(1, 1)
invC(3, 3) = invC(1, 1)
invC(4, 4) = a * math%two * (math%one + nu)
invC(5, 5) = invC(4, 4)
invC(6, 6) = invC(4, 4)
invC(1, 2) = -nu * a
invC(1, 3) = invC(1, 2)
invC(2, 1) = invC(1, 2)
invC(2, 3) = invC(1, 2)
invC(3, 1) = invC(1, 2)
invC(3, 2) = invC(1, 2)

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE Get_3D_C_invC

!----------------------------------------------------------------------------
!                                                     Get_PlaneStress_C_invC
!----------------------------------------------------------------------------

MODULE PROCEDURE Get_PlaneStress_C_invC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Get_PlaneStress_C_invC()"
#endif

REAL(DFP) :: a

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

C = math%zero
invC = math%zero
a = youngsModulus / (math%one - nu * nu)
C(1, 1) = a
C(2, 2) = C(1, 1)
C(3, 3) = a * (math%one - nu) * math%half
C(1, 2) = a * nu
C(2, 1) = C(1, 2)
a = math%one / youngsModulus
invC(1, 1) = a
invC(2, 2) = invC(1, 1)
invC(3, 3) = a * math%two * (math%one + nu)
invC(1, 2) = -nu * a
invC(2, 1) = invC(1, 2)

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE Get_PlaneStress_C_invC

!----------------------------------------------------------------------------
!                                                     Get_PlaneStrain_C_invC
!----------------------------------------------------------------------------

MODULE PROCEDURE Get_PlaneStrain_C_invC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Get_PlaneStrain_C_invC()"
#endif

REAL(DFP) :: a

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

C = math%zero
invC = math%zero
a = youngsModulus / (math%one - math%two * nu) / (math%one + nu)
C(1, 1) = a * (math%one - nu)
C(2, 2) = C(1, 1)
C(3, 3) = a * (math%one - math%two * nu) * math%half
C(1, 2) = a * nu
C(2, 1) = C(1, 2)
a = (math%one + nu) / youngsModulus
invC(1, 1) = a * (math%one - nu)
invC(2, 2) = invC(1, 1)
invC(3, 3) = math%two * a
invC(1, 2) = -nu * a
invC(2, 1) = invC(1, 2)

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE Get_PlaneStrain_C_invC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE GetC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetC()"
#endif

LOGICAL(LGT) :: isPlaneStrain0

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

isPlaneStrain0 = Input(default=.TRUE., option=isPlaneStrain)

SELECT CASE (nsd)
CASE (1)
  C(1, 1) = GetYoungsModulus(E=E, G=G, nu=nu, lambda=lambda, mu=mu, &
                            K=K)
CASE (2)
  IF (isPlaneStrain0) THEN
    CALL GetPlaneStrainC(C=C(1:3, 1:3), E=E, G=G, nu=nu, &
                         lambda=lambda, mu=mu, K=K)
  ELSE
    CALL GetPlaneStressC(C=C(1:3, 1:3), E=E, G=G, nu=nu, &
                         lambda=lambda, mu=mu, K=K)
  END IF
CASE (3)
  CALL Get3DC(C=C(1:6, 1:6), E=E, G=G, nu=nu, &
              lambda=lambda, mu=mu, K=K)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL err%RaiseError(modName//'::'//myName//' - '// &
                      '[ARG ERROR] :: nsd must be 1, 2 or 3, got '// &
                      ToString(nsd))
#endif
END SELECT

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Get3DC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Get3DC()"
#endif

REAL(DFP) :: E0, nu0, a

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

E0 = GetYoungsModulus(E=E, G=G, nu=nu, lambda=lambda, mu=mu, K=K)
nu0 = GetPoissonRatio(E=E, G=G, nu=nu, lambda=lambda, mu=mu, K=K)

C = math%zero
a = E0 / (math%one + nu0) / (math%one - math%two * nu0)
C(1, 1) = (math%one - nu0) * a
C(2, 2) = C(1, 1)
C(3, 3) = C(1, 1)
C(4, 4) = a * math%half * (math%one - math%two * nu0)
C(5, 5) = C(4, 4)
C(6, 6) = C(4, 4)
C(1, 2) = nu0 * a
C(1, 3) = C(1, 2)
C(2, 1) = C(1, 2)
C(2, 3) = C(1, 2)
C(3, 1) = C(1, 2)
C(3, 2) = C(1, 2)

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE Get3DC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE GetPlaneStressC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetPlaneStressC()"
#endif

REAL(DFP) :: E0, nu0, a

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

E0 = GetYoungsModulus(E=E, G=G, nu=nu, lambda=lambda, mu=mu, K=K)
nu0 = GetPoissonRatio(E=E, G=G, nu=nu, lambda=lambda, mu=mu, K=K)

C = math%zero
a = E0 / (math%one - nu0 * nu0)
C(1, 1) = a
C(2, 2) = C(1, 1)
C(3, 3) = a * (math%one - nu0) * math%half
C(1, 2) = a * nu0
C(2, 1) = C(1, 2)

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetPlaneStressC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE GetPlaneStrainC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetPlaneStrainC()"
#endif

REAL(DFP) :: E0, nu0, a

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

E0 = GetYoungsModulus(E=E, G=G, nu=nu, lambda=lambda, mu=mu, K=K)
nu0 = GetPoissonRatio(E=E, G=G, nu=nu, lambda=lambda, mu=mu, K=K)

C = math%zero
a = E0 / (math%one - math%two * nu0) / (math%one + nu0)
C(1, 1) = a * (math%one - nu0)
C(2, 2) = C(1, 1)
C(3, 3) = a * (math%one - math%two * nu0) * math%half
C(1, 2) = a * nu0
C(2, 1) = C(1, 2)

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetPlaneStrainC

!----------------------------------------------------------------------------
!                                                            GetYoungsModulus
!----------------------------------------------------------------------------

MODULE PROCEDURE GetYoungsModulus
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetYoungsModulus()"
#endif

CHARACTER(5) :: acase
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

isok = PRESENT(E)
IF (isok) THEN
  ans = E
#ifdef DEBUG_VER
  CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  RETURN
END IF

#include "./selectCaseForGetYoungsModulus.inc"

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetYoungsModulus

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE GetYoungsModulusFEVar
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetYoungsModulusFEVar()"
#endif

CHARACTER(5) :: acase
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

isok = PRESENT(E)
IF (isok) THEN
  ans = E
#ifdef DEBUG_VER
  CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  RETURN
END IF

#include "./selectCaseForGetYoungsModulus.inc"

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetYoungsModulusFEVar

!----------------------------------------------------------------------------
!                                                           GetShearModulus
!----------------------------------------------------------------------------

MODULE PROCEDURE GetShearModulus
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetShearModulus()"
#endif

LOGICAL(LGT) :: isok
REAL(DFP) :: r
CHARACTER(4) :: acase

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

isok = PRESENT(G)
IF (isok) THEN
  ans = G
#ifdef DEBUG_VER
  CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  RETURN
END IF

isok = PRESENT(mu)
IF (isok) THEN
  ans = mu
#ifdef DEBUG_VER
  CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  RETURN
END IF

#include "./selectCaseForGetShearModulus.inc"

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetShearModulus

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE GetShearModulusFEVar
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetShearModulusFEVar()"
#endif

LOGICAL(LGT) :: isok
TYPE(FEVariable_) :: r
CHARACTER(4) :: acase

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

isok = PRESENT(G)
IF (isok) THEN
  ans = G
#ifdef DEBUG_VER
  CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  RETURN
END IF

isok = PRESENT(mu)
IF (isok) THEN
  ans = mu
#ifdef DEBUG_VER
  CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  RETURN
END IF

# include "./selectCaseForGetShearModulus.inc"

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetShearModulusFEVar

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE GetPoissonRatio
! Internal variables
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetPoissonRatio()"
#endif
LOGICAL(LGT) :: isok
REAL(DFP) :: r, G0
CHARACTER(4) :: acase

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

isok = PRESENT(nu)
IF (isok) THEN
  ans = nu
#ifdef DEBUG_VER
  CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  RETURN
END IF

acase = 'FFFF'
! Lam, G, E, K

isok = PRESENT(lambda)
IF (isok) acase(1:1) = 'T'

isok = PRESENT(G)
IF (isok) acase(2:2) = 'T'
IF (isok) G0 = G
isok = PRESENT(mu)
IF (isok) acase(2:2) = 'T'
IF (isok) G0 = mu

isok = PRESENT(E)
IF (isok) acase(3:3) = 'T'

isok = PRESENT(K)
IF (isok) acase(4:4) = 'T'

SELECT CASE (acase)
CASE ('TTFF')
  ! isLambda and isG
  ans = lambda * math%half / (lambda + G0)
CASE ('TFTF')
  ! isLambda and isE
  r = SQRT(E * E + math%nine * lambda * lambda + math%two * E * lambda)
  ans = math%two * lambda / (E + lambda + r)
CASE ('FTTF')
  ! isG and isE
  ans = (E - math%two * G0) * math%half / G0
CASE ('TFFT')
  ! isLambda and isK
  ans = lambda / (math%three * K - lambda)
CASE ('FTFT')
  ! isG and isK
  ans = (math%three * K - math%two * G0) / (math%six * K + math%two * G0)
CASE ('FFTT')
  ! isE and isK
  ans = (math%three * K - E) / (math%six * K)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    'No case found for acase='//acase)
#endif
END SELECT

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetPoissonRatio

!----------------------------------------------------------------------------
!                                                              GetLameParam
!----------------------------------------------------------------------------

MODULE PROCEDURE GetLameParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetLameParam()"
#endif
LOGICAL(LGT) :: isok
CHARACTER(4) :: acase

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

acase = 'FFFF'
! Lam, Mu, E, Nu

isok = PRESENT(lambda)
IF (isok) THEN
  lam = lambda
  acase(1:1) = 'T'
END IF

isok = PRESENT(shearModulus)
IF (isok) THEN
  mu = shearModulus
  acase(2:2) = 'T'
END IF

isok = PRESENT(youngsModulus)
IF (isok) THEN
  acase(3:3) = 'T'
END IF

isok = PRESENT(poissonRatio)
IF (isok) THEN
  acase(4:4) = 'T'
END IF

SELECT CASE (acase)
CASE ('FFTT')
  ! IF (isE .AND. isNu) THEN
  CALL LameParam_FFTT(lam, mu, youngsModulus, poissonRatio)

CASE ('FTTF')
  ! ELSE IF (isG .AND. isE) THEN
  CALL LameParam_FTTF(lam, mu, shearModulus, youngsModulus)

CASE ('FTFT')
  ! ELSE IF (isG .AND. isNu) THEN
  CALL LameParam_FTFT(lam, mu, shearModulus, poissonRatio)

CASE ('TTFF')
  ! ELSE IF (isLam .AND. isG) THEN
  CALL LameParam_TTFF(lam, mu, lambda, shearModulus)

CASE ('TFTF')
  ! ELSE IF (isLam .AND. isE) THEN
  CALL LameParam_TFTF(lam, mu, lambda, youngsModulus)

CASE ('TFFT')
  ! ELSE IF (isLam .AND. isNu) THEN
  CALL LameParam_TFFT(lam, mu, lambda, poissonRatio)

CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    'No case found for acase='//acase)
#endif
END SELECT

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetLameParam

!----------------------------------------------------------------------------
!                                                             LameParam_FFTT
!----------------------------------------------------------------------------

SUBROUTINE LameParam_FFTT(lam, mu, youngsModulus, poissonRatio)
  REAL(DFP), INTENT(INOUT) :: lam, mu
  REAL(DFP), INTENT(IN) :: youngsModulus, poissonRatio

  lam = youngsModulus * poissonRatio / (math%one + poissonRatio) &
        / (math%one - math%two * poissonRatio)
  mu = youngsModulus * math%half / (math%one + poissonRatio)
END SUBROUTINE LameParam_FFTT

!----------------------------------------------------------------------------
!                                                              LameParam_FTTF
!----------------------------------------------------------------------------

SUBROUTINE LameParam_FTTF(lam, mu, shearModulus, youngsModulus)
  REAL(DFP), INTENT(INOUT) :: lam, mu
  REAL(DFP), INTENT(IN) :: shearModulus, youngsModulus

  lam = shearModulus * (youngsModulus - math%two * shearModulus) &
        / (math%three * shearModulus - youngsModulus)
  mu = shearModulus
END SUBROUTINE LameParam_FTTF

!----------------------------------------------------------------------------
!                                                             LameParam_FTFT
!----------------------------------------------------------------------------

SUBROUTINE LameParam_FTFT(lam, mu, shearModulus, poissonRatio)
  REAL(DFP), INTENT(INOUT) :: lam, mu
  REAL(DFP), INTENT(IN) :: shearModulus, poissonRatio

  lam = math%two * shearModulus * poissonRatio &
        / (math%one - math%two * poissonRatio)
  mu = shearModulus
END SUBROUTINE LameParam_FTFT

!----------------------------------------------------------------------------
!                                                             LameParam_TTFF
!----------------------------------------------------------------------------

SUBROUTINE LameParam_TTFF(lam, mu, lambda, shearModulus)
  REAL(DFP), INTENT(INOUT) :: lam, mu
  REAL(DFP), INTENT(IN) :: lambda, shearModulus
  lam = lambda
  mu = shearModulus
END SUBROUTINE LameParam_TTFF

!----------------------------------------------------------------------------
!                                                             LameParam_TFTF
!----------------------------------------------------------------------------

SUBROUTINE LameParam_TFTF(lam, mu, lambda, youngsModulus)
  REAL(DFP), INTENT(INOUT) :: lam, mu
  REAL(DFP), INTENT(IN) :: lambda, youngsModulus
  REAL(DFP) :: r
  lam = lambda
  r = SQRT(youngsModulus * youngsModulus + math%nine * lam * lam &
           + math%two * youngsModulus * lam)
  mu = (youngsModulus - math%three * lam + r) / math%four
END SUBROUTINE LameParam_TFTF

!----------------------------------------------------------------------------
!                                                             LameParam_TFFT
!----------------------------------------------------------------------------

SUBROUTINE LameParam_TFFT(lam, mu, lambda, poissonRatio)
  REAL(DFP), INTENT(INOUT) :: lam, mu
  REAL(DFP), INTENT(IN) :: lambda, poissonRatio
  lam = lambda
  mu = lam * (math%one - math%two * poissonRatio) * math%half &
       / poissonRatio
END SUBROUTINE LameParam_TFFT

!----------------------------------------------------------------------------
!                                                         GetLameParamFEVar_
!----------------------------------------------------------------------------

MODULE PROCEDURE GetLameParamFEVar_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetLameParamFEVar_()"
INTEGER(I4B) :: tsize1, tsize2
#endif
LOGICAL(LGT) :: isok
CHARACTER(4) :: acase
INTEGER(I4B) :: tsize, ii

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
isok = lam%isInit
CALL AssertError1(isok, myName, &
                  "lam is not initiated.")
#endif

#ifdef DEBUG_VER
isok = mu%isInit
CALL AssertError1(isok, myName, &
                  "mu is not initiated.")
#endif

#ifdef DEBUG_VER
tsize1 = FEVariableLen(lam)
tsize2 = FEVariableLen(mu)

CALL AssertError2(tsize1, tsize2, myName, &
                  "a=lam%len, b=mu%len,")
#endif

acase = 'FFFF'
! lambda, shearModulus, youngsModulus, poissonRatio

isok = PRESENT(lambda)
IF (isok) THEN
  acase(1:1) = 'T'
END IF

isok = PRESENT(shearModulus)
IF (isok) THEN
  acase(2:2) = 'T'
END IF

isok = PRESENT(youngsModulus)
IF (isok) THEN
  acase(3:3) = 'T'
END IF

isok = PRESENT(poissonRatio)
IF (isok) THEN
  acase(4:4) = 'T'
END IF

tsize = FEVariableLen(lam)

SELECT CASE (acase)
CASE ('FFTT')
  ! IF (isE .AND. isNu) THEN
#ifdef DEBUG_VER
  tsize1 = FEVariableLen(youngsModulus)
  tsize2 = FEVariableLen(poissonRatio)
  CALL AssertError2(tsize1, tsize2, myName, &
                    "a=youngsModulus%len, b=poissonRatio%len,")
#endif

  DO ii = 1, tsize
    CALL LameParam_FFTT(lam%val(ii), mu%val(ii), youngsModulus%val(ii), &
                        poissonRatio%val(ii))
  END DO

CASE ('FTTF')
#ifdef DEBUG_VER
  tsize1 = FEVariableLen(shearModulus)
  tsize2 = FEVariableLen(youngsModulus)
  CALL AssertError2(tsize1, tsize2, myName, &
                    "a=shearModulus%len, b=youngsModulus%len,")
#endif

  DO ii = 1, tsize
    CALL LameParam_FTTF(lam%val(ii), mu%val(ii), shearModulus%val(ii), &
                        youngsModulus%val(ii))
  END DO

CASE ('FTFT')
#ifdef DEBUG_VER
  tsize1 = FEVariableLen(shearModulus)
  tsize2 = FEVariableLen(poissonRatio)
  CALL AssertError2(tsize1, tsize2, myName, &
                    "a=shearModulus%len, b=poissonRatio%len,")
#endif

  DO ii = 1, tsize
    CALL LameParam_FTFT(lam%val(ii), mu%val(ii), shearModulus%val(ii), &
                        poissonRatio%val(ii))
  END DO

CASE ('TTFF')
#ifdef DEBUG_VER
  tsize1 = FEVariableLen(lambda)
  tsize2 = FEVariableLen(shearModulus)
  CALL AssertError2(tsize1, tsize2, myName, &
                    "a=lambda%len, b=shearModulus%len,")
#endif

  DO ii = 1, tsize
    CALL LameParam_TTFF(lam%val(ii), mu%val(ii), lambda%val(ii), &
                        shearModulus%val(ii))
  END DO

CASE ('TFTF')
#ifdef DEBUG_VER
  tsize1 = FEVariableLen(lambda)
  tsize2 = FEVariableLen(youngsModulus)
  CALL AssertError2(tsize1, tsize2, myName, &
                    "a=lambda%len, b=youngsModulus%len,")
#endif

  DO ii = 1, tsize
    CALL LameParam_TFTF(lam%val(ii), mu%val(ii), lambda%val(ii), &
                        youngsModulus%val(ii))
  END DO

CASE ('TFFT')
#ifdef DEBUG_VER
  tsize1 = FEVariableLen(lambda)
  tsize2 = FEVariableLen(poissonRatio)
  CALL AssertError2(tsize1, tsize2, myName, &
                    "a=lambda%len, b=poissonRatio%len,")
#endif

  DO ii = 1, tsize
    CALL LameParam_TFFT(lam%val(ii), mu%val(ii), lambda%val(ii), &
                        poissonRatio%val(ii))
  END DO

CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    'No case found for acase='//acase)
#endif
END SELECT

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetLameParamFEVar_

!----------------------------------------------------------------------------
!                                                            GetElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE GetElasticParam
! Internal variables
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetElasticParam()"
#endif
LOGICAL(LGT) :: isok
REAL(DFP) :: r
CHARACTER(4) :: acase

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

acase = 'FFFF'
! Lam, G, E, Nu

isok = PRESENT(lambda)
IF (isok) THEN
  lam = lambda
  acase(1:1) = 'T'
END IF

isok = PRESENT(shearModulus)
IF (isok) THEN
  G = shearModulus
  acase(2:2) = 'T'
END IF

isok = PRESENT(youngsModulus)
IF (isok) THEN
  EE = youngsModulus
  acase(3:3) = 'T'
END IF

isok = PRESENT(poissonRatio)
IF (isok) THEN
  Nu = poissonRatio
  acase(4:4) = 'T'
END IF

SELECT CASE (acase)
CASE ('FFTT')
  ! IF (isE .AND. isNu) THEN
  lam = EE * nu / (math%one + nu) / (math%one - math%two * nu)
  G = EE * math%half / (math%one + nu)

CASE ('FTTF')
  ! ELSE IF (isG .AND. isE) THEN
  lam = G * (EE - math%two * G) / (math%three * G - EE)
  nu = (EE - math%two * G) * math%half / G

CASE ('FTFT')
  ! ELSE IF (isG .AND. isNu) THEN
  lam = math%two * G * nu / (math%one - math%two * nu)
  EE = math%two * G * (math%one + nu)

CASE ('TTFF')
  ! ELSE IF (isLam .AND. isG) THEN
  EE = G * (math%three * lam + math%two * G) / (lam + G)
  nu = lam * math%half / (lam + G)

CASE ('TFTF')
  ! ELSE IF (isLam .AND. isE) THEN
  r = SQRT(EE * EE + math%nine * lam * lam + math%two * EE * lam)
  G = (EE - math%three * lam + r) / math%four
  nu = math%two * lam / (EE + lam + r)

CASE ('TFFT')
  ! ELSE IF (isLam .AND. isNu) THEN
  EE = lam * (math%one + nu) * (math%one - math%two * nu) / nu
  G = lam * (math%one - math%two * nu) * math%half / nu

CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    'No case found for acase='//acase)
#endif

END SELECT

#ifdef DEBUG_VER
CALL err%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END PROCEDURE GetElasticParam

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
