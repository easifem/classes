!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: FEFactory skips leading blanks and rejects DG and short names
!
! A debug build raises an error for a name that FEFactory does not accept.
! SetStopOnError(.FALSE.) lets the program go on, so the test can count
! the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEFactoryUtility, ONLY: FEFactory
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1DGLagrangeFE_Class, ONLY: TriangleH1DGLagrangeFE_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: leading blanks are skipped; H1 in a broken space gives DG
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  INTEGER(I4B) :: nerr
  LOGICAL :: isok
  nerr = e%GetCounter(EXCEPTION_ERROR)
  fe => FEFactory(elemType=TypeElemNameOpt%triangle, &
                  baseContinuity=" h1", baseInterpolation="  lagrange", &
                  isBrokenSpace=math%yes)
  isok = e%GetCounter(EXCEPTION_ERROR) .EQ. nerr
  CALL OK(isok, "leading blanks: no error")
  IF (isok) THEN
    isok = .FALSE.
    SELECT TYPE (fe)
    TYPE IS (TriangleH1DGLagrangeFE_)
      isok = .TRUE.
    END SELECT
    CALL OK(isok, "leading blanks: triangle H1 DG Lagrange")
    DEALLOCATE (fe)
  END IF
END BLOCK

! Test 2: DG is not a continuity of FEFactory, for any shape
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  INTEGER(I4B) :: elemType(7), ii, nerr
  elemType = [TypeElemNameOpt%line, TypeElemNameOpt%triangle, &
              TypeElemNameOpt%quadrangle, TypeElemNameOpt%tetrahedron, &
              TypeElemNameOpt%hexahedron, TypeElemNameOpt%prism, &
              TypeElemNameOpt%pyramid]
  nerr = e%GetCounter(EXCEPTION_ERROR)
  DO ii = 1, SIZE(elemType)
    fe => FEFactory(elemType=elemType(ii), baseContinuity="DG", &
                    baseInterpolation="Lagrange")
  END DO
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + SIZE(elemType), &
          "baseContinuity=DG: one error for each shape")
END BLOCK

! Test 3: a short baseInterpolation
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  INTEGER(I4B) :: nerr
  nerr = e%GetCounter(EXCEPTION_ERROR)
  fe => FEFactory(elemType=TypeElemNameOpt%line, baseContinuity="H1", &
                  baseInterpolation="Lag")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "baseInterpolation=Lag: one error")
END BLOCK

! Test 4: a short baseContinuity
BLOCK
  CLASS(AbstractFE_), POINTER :: fe
  INTEGER(I4B) :: nerr
  nerr = e%GetCounter(EXCEPTION_ERROR)
  fe => FEFactory(elemType=TypeElemNameOpt%line, baseContinuity="H", &
                  baseInterpolation="Lagrange")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "baseContinuity=H: one error")
END BLOCK

CALL e%SetStopOnError(math%yes)

END PROGRAM main
