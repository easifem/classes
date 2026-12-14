!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set a space matrix into a time block of a space-time matrix
!
! The space matrix field mass is initiated from the scalar field u
! (6 x 6). All entries are zero, then mass(i, i) = i.
!
! The space-time matrix field obj is initiated from the space-time
! scalar field w with two time components (12 x 12). In `DOF_FMT` the
! degree of freedom of time component t is t, so the block of the time
! components (1, 2) is rows 1 to 6 and columns 7 to 12.
!
!- SetToSTMatrix(itimecompo=1, jtimecompo=2, scale=2) sets this block
!  to 2 * mass. The other blocks are not changed.
!- With addContribution = .TRUE. and scale = 1, mass is added to the
!  block, so its diagonal becomes 3 * i.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE STScalarField_Class, ONLY: STScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(STScalarField_) :: w
TYPE(MatrixField_) :: obj, mass
REAL(DFP) :: diag12(6), diag11(6), offDiag
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL w%Initiate(NAME="w", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof, timeCompo=2)

CALL mass%Initiate(obj2=u)
CALL mass%Set(VALUE=0.0_DFP)
DO ii = 1, 6
  CALL mass%Set(iNodeNum=ii, jNodeNum=ii, islocal=math%yes, idof=1, &
                jdof=1, VALUE=REAL(ii, DFP))
END DO

CALL obj%Initiate(obj2=w)
CALL obj%Set(VALUE=0.0_DFP)
CALL OK(ALL(obj%SHAPE() .EQ. [12, 12]), "space-time matrix: 12 x 12")

! Test 1: set the block (1, 2) to 2 * mass
CALL obj%SetToSTMatrix(VALUE=mass, itimecompo=1, jtimecompo=2, &
                       scale=2.0_DFP, addContribution=math%no)
CALL GetDiagonals()
CALL OK(ALL(ABS(diag12 - [(2.0_DFP * ii, ii=1, 6)]) .LT. tol), &
        "set: block (1, 2) diagonal = 2 * i")
CALL OK(ABS(offDiag) .LT. tol, "set: block (1, 2) off-diagonal = 0")
CALL OK(ALL(ABS(diag11) .LT. tol), "set: block (1, 1) unchanged")

! Test 2: add mass to the block (1, 2)
CALL obj%SetToSTMatrix(VALUE=mass, itimecompo=1, jtimecompo=2, &
                       scale=1.0_DFP, addContribution=math%yes)
CALL GetDiagonals()
CALL OK(ALL(ABS(diag12 - [(3.0_DFP * ii, ii=1, 6)]) .LT. tol), &
        "add: block (1, 2) diagonal = 3 * i")
CALL OK(ALL(ABS(diag11) .LT. tol), "add: block (1, 1) unchanged")

CALL obj%DEALLOCATE()
CALL mass%DEALLOCATE()
CALL w%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Diagonals of the blocks (1, 2) and (1, 1), and the entry of the
! block (1, 2) for the nodes 1 and 5
SUBROUTINE GetDiagonals()
  INTEGER(I4B) :: jj

  DO jj = 1, 6
    CALL obj%Get(iNodeNum=jj, jNodeNum=jj, islocal=math%yes, idof=1, &
                 jdof=2, VALUE=diag12(jj))
    CALL obj%Get(iNodeNum=jj, jNodeNum=jj, islocal=math%yes, idof=1, &
                 jdof=1, VALUE=diag11(jj))
  END DO
  CALL obj%Get(iNodeNum=1, jNodeNum=5, islocal=math%yes, idof=1, &
               jdof=2, VALUE=offDiag)
END SUBROUTINE GetDiagonals

END PROGRAM main
