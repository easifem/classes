!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Matrix vector multiplication with a rectangle matrix field
!
! The matrix field obj is initiated from the row field u1 and the
! column field u2 of Initiate_test_4.toml. u1 is a broken space with 8
! DOFs and u2 a continuous space with 6 DOFs, so obj is 8 x 6. Every
! nonzero entry is set to 1.
!
!- y = A x with x = 1: each row has 4 entries, so y(1:8) = 4.
!- y = A^T x with x = 1: each element gives 4 rows, and each of them
!  has an entry in the columns of the 4 nodes of the element. So y(j)
!  is 4 times the number of elements that contain node j, and
!  y(1:6) = [4, 4, 4, 4, 8, 8].
!- y = y + 2 A^T x with addContribution = .TRUE. and scale = 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "Matvec_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: atx(6) = [4.0_DFP, 4.0_DFP, 4.0_DFP, 4.0_DFP, &
                                  8.0_DFP, 8.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: u1fedof, u2fedof, u1geofedof, u2geofedof
TYPE(ScalarField_) :: u1, u2
TYPE(MatrixField_) :: obj

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u1%ImportFromToml(fedof=u1fedof, geofedof=u1geofedof, dom=dom, &
                       filename=tomlFileName, tomlName="u1")
CALL u2%ImportFromToml(fedof=u2fedof, geofedof=u2geofedof, dom=dom, &
                       filename=tomlFileName, tomlName="u2")
CALL obj%Initiate(rowObj=u1, colObj=u2)
CALL obj%Set(VALUE=1.0_DFP)

! Test 1: y = A x
BLOCK
  REAL(DFP) :: x(6), y(8)

  x = 1.0_DFP
  CALL obj%Matvec(x=x, y=y)
  CALL OK(ALL(ABS(y - 4.0_DFP) .LT. tol), "rectangle: y = A x")
END BLOCK

! Test 2: y = A^T x
BLOCK
  REAL(DFP) :: x(8), y(6)

  x = 1.0_DFP
  CALL obj%Matvec(x=x, y=y, isTranspose=math%yes)
  CALL OK(ALL(ABS(y - atx) .LT. tol), "rectangle: y = A^T x")
END BLOCK

! Test 3: y = y + 2 A^T x
BLOCK
  REAL(DFP) :: x(8), y(6)

  x = 1.0_DFP
  y = 1.0_DFP
  CALL obj%Matvec(x=x, y=y, isTranspose=math%yes, &
                  addContribution=math%yes, scale=2.0_DFP)
  CALL OK(ALL(ABS(y - (1.0_DFP + 2.0_DFP * atx)) .LT. tol), &
          "rectangle: y = y + 2 A^T x")
END BLOCK

CALL obj%DEALLOCATE()
CALL u1%DEALLOCATE()
CALL u2%DEALLOCATE()
CALL u1geofedof%DEALLOCATE()
CALL u2geofedof%DEALLOCATE()
CALL u1fedof%DEALLOCATE()
CALL u2fedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
