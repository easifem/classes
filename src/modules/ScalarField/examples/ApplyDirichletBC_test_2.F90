!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Apply boundary conditions of a field without any
!
! The field u of ScalarField_test.toml has no Dirichlet and no Neumann
! boundary condition. The methods that apply the boundary conditions of
! the field then do nothing, so all values stay 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ScalarField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
REAL(DFP) :: found(6)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL u%Set(VALUE=2.0_DFP)

! Test 1: Dirichlet
BLOCK
  CALL u%ApplyDirichletBC(times=0.0_DFP)
  CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - 2.0_DFP) .LT. tol), "ApplyDirichletBC")
END BLOCK

! Test 2: zero Dirichlet
BLOCK
  CALL u%ApplyZeroDirichletBC()
  CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - 2.0_DFP) .LT. tol), "ApplyZeroDirichletBC")
END BLOCK

! Test 3: point Neumann
BLOCK
  CALL OK(u%GetTotalPointNBC() .EQ. 0, "no point Neumann BC")
  CALL u%ApplyPointNeumannBC(scale=1.0_DFP, times=0.0_DFP)
  CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - 2.0_DFP) .LT. tol), "ApplyPointNeumannBC")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
