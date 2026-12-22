!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate a scalar field by copying another field
!
! Initiate1(obj2=x) makes y a copy of x. The input is
! ApplyDirichletBC_test_1.toml: order 1 Lagrange on square_3x2.h5
! (six DOFs), with two Dirichlet BCs, u = 1 on the left edge (nodes
! 1, 4) and u = 2 on the right edge (nodes 2, 3).
!
! The tests check that:
!
! - y is initiated, with the size and the values of x,
! - y shares the Dirichlet BCs of x, so ApplyDirichletBC works on y,
! - x owns the BCs (isBCOwner), y does not,
! - the values are copied, so changing y does not change x,
! - deallocating y keeps the BCs of x.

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

CHARACTER(*), PARAMETER :: tomlFileName = "ApplyDirichletBC_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: x, y
REAL(DFP) :: src(6), found(6), want(6)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

src = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP, 50.0_DFP, 60.0_DFP]
CALL x%Set(VALUE=src)

CALL y%Initiate1(obj2=x)

! Test 1: y is a copy of x
BLOCK
  CALL OK(y%IsInitiated(), "IsInitiated")
  CALL OK(y%SIZE() .EQ. x%SIZE(), "Size")
  CALL OK(y%GetTotalPhysicalVars() .EQ. 1, "GetTotalPhysicalVars")
  CALL y%Get(VALUE=found, tsize=tsize)
  CALL OK(tsize .EQ. 6, "tsize")
  CALL OK(ALL(ABS(found - src) .LT. tol), "values")
END BLOCK

! Test 2: y has the Dirichlet BCs of x
BLOCK
  CALL OK(x%isBCOwner, "x owns the BCs")
  CALL OK(.NOT. y%isBCOwner, "y does not own the BCs")
  CALL y%ApplyDirichletBC(times=0.0_DFP)
  CALL y%Get(VALUE=found, tsize=tsize)
  want = [1.0_DFP, 2.0_DFP, 2.0_DFP, 1.0_DFP, 50.0_DFP, 60.0_DFP]
  CALL OK(ALL(ABS(found - want) .LT. tol), "ApplyDirichletBC on y")
END BLOCK

! Test 3: the values of x did not change
BLOCK
  CALL x%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found - src) .LT. tol), "x unchanged")
END BLOCK

! Test 4: deallocating y keeps the BCs of x
BLOCK
  CALL y%DEALLOCATE()
  CALL OK(.NOT. y%IsInitiated(), "DEALLOCATE y")
  CALL x%ApplyDirichletBC(times=0.0_DFP)
  CALL x%Get(VALUE=found, tsize=tsize)
  want = [1.0_DFP, 2.0_DFP, 2.0_DFP, 1.0_DFP, 50.0_DFP, 60.0_DFP]
  CALL OK(ALL(ABS(found - want) .LT. tol), "ApplyDirichletBC on x")
END BLOCK

CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
