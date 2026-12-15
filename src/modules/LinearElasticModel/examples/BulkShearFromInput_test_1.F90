!> author: Shion Shimizu
! date: 2026-11-23
! summary: Bulk and shear modulus from two constants
!
! All ten pairs of E = 210e3 and nu = 0.3 give the
! same K and G. It refuses one constant and a negative
! modulus. Of three constants the first two count.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: BulkShearFromInput
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: youngs = 210.0E3_DFP, poisson = 0.3_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: all ten pairs give the same K and G
BLOCK
  REAL(DFP) :: refVal(5), vals(5), refK, refG, KK, GG, errK, errG
  LOGICAL(LGT) :: isGiven(5), isok, allOk
  INTEGER(I4B) :: ii, jj, npair

  ! youngsModulus, poissonRatio, bulkModulus, shearModulus, lambda
  refG = youngs / (math%two * (math%one + poisson))
  refK = youngs / (math%three * (math%one - math%two * poisson))
  refVal = [youngs, poisson, refK, refG, refK - math%two * refG / math%three]
  errK = math%zero
  errG = math%zero
  allOk = .TRUE.
  npair = 0
  DO ii = 1, 4
    DO jj = ii + 1, 5
      isGiven = .FALSE.
      isGiven([ii, jj]) = .TRUE.
      vals = math%zero
      vals([ii, jj]) = refVal([ii, jj])
      CALL BulkShearFromInput(vals=vals, isGiven=isGiven, bulkModulus=KK, &
                              shearModulus=GG, isok=isok)
      allOk = allOk .AND. isok
      errK = MAX(errK, ABS(KK - refK) / refK)
      errG = MAX(errG, ABS(GG - refG) / refG)
      npair = npair + 1
    END DO
  END DO

  CALL OK(allOk .AND. npair .EQ. 10, "BulkShearFromInput: ten pairs")
  CALL OK(errK .LT. 1.0E-12_DFP .AND. errG .LT. 1.0E-12_DFP, &
          "BulkShearFromInput: same K and G")
END BLOCK

! Test 2: one constant is refused; of three, the first two count
BLOCK
  REAL(DFP) :: vals(5), KK, GG
  LOGICAL(LGT) :: isGiven(5), isok

  isGiven = .FALSE.
  vals = math%zero
  isGiven(1) = .TRUE.
  vals(1) = youngs
  CALL BulkShearFromInput(vals=vals, isGiven=isGiven, bulkModulus=KK, &
                          shearModulus=GG, isok=isok)
  CALL OK(.NOT. isok, "BulkShearFromInput: one constant")

  isGiven(1:3) = .TRUE.
  vals(1:3) = [youngs, poisson, 999.0_DFP]
  CALL BulkShearFromInput(vals=vals, isGiven=isGiven, bulkModulus=KK, &
                          shearModulus=GG, isok=isok)
  CALL OK(isok .AND. ABS(KK - 175.0E3_DFP) .LT. 1.0E-12_DFP * KK, &
          "BulkShearFromInput: three constants, the first two count")
END BLOCK

! Test 3: a negative bulk modulus is refused
BLOCK
  REAL(DFP) :: vals(5), KK, GG
  LOGICAL(LGT) :: isGiven(5), isok

  isGiven = .FALSE.
  vals = math%zero
  isGiven(3:4) = .TRUE.
  vals(3:4) = [math%minus_one, 60.0_DFP]
  CALL BulkShearFromInput(vals=vals, isGiven=isGiven, bulkModulus=KK, &
                          shearModulus=GG, isok=isok)
  CALL OK(.NOT. isok, "BulkShearFromInput: negative bulk modulus")
END BLOCK
END PROGRAM main
