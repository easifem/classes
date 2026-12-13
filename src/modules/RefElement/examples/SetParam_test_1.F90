!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetParam method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RefLine_Class, ONLY: RefLine_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(RefLine_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(nsd=1, baseContinuity="H1", &
                  baseInterpolation="LagrangeInterpolation")

! Test 1: set nsd, xidimension and nodal coordinates
BLOCK
  REAL(DFP) :: x(1, 2)
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  INTEGER(I4B) :: nsd, xidim

  x(1, :) = [0.0_DFP, 1.0_DFP]
  CALL obj%SetParam(nsd=2, xidimension=1, xij=x)
  CALL obj%GetParam(nsd=nsd, xidimension=xidim, xij=xij)

  CALL OK(nsd .EQ. 2, "nsd is set")
  CALL OK(xidim .EQ. 1, "xidimension is set")
  CALL OK(MAXVAL(ABS(xij - x)) .LT. tol, "xij is set")
END BLOCK

! Test 2: set the basis by name
BLOCK
  TYPE(String) :: bc, bi

  CALL obj%SetParam(baseContinuity="DG", &
                    baseInterpolation="OrthogonalInterpolation")
  CALL obj%GetParam(baseContinuity=bc, baseInterpolation=bi)

  CALL OK(bc%chars() .EQ. "DG", "baseContinuity is DG")
  CALL OK(bi%chars() .EQ. "OrthogonalInterpolation", &
          "baseInterpolation is OrthogonalInterpolation")
END BLOCK

! Test 3: set entityCounts and nameStr
BLOCK
  INTEGER(I4B) :: ec(4)
  TYPE(String) :: nameStr

  CALL obj%SetParam(entityCounts=[2, 1, 0, 0], nameStr="MyLine")
  CALL obj%GetParam(entityCounts=ec, nameStr=nameStr)

  CALL OK(ALL(ec .EQ. [2, 1, 0, 0]), "entityCounts is set")
  CALL OK(nameStr%chars() .EQ. "MyLine", "nameStr is set")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
