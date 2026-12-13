!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: DOF indices of the Dirichlet boundary conditions
!
! u (see AbstractNodeField_bc_test.toml) has two Dirichlet BCs: left
! (nodes 4, 1) and right (nodes 2, 3). The external list extDBC has
! one Dirichlet BC on the bottom and right edges (nodes 1, 5, 2, 3).
! Node 2 is on both edges and is listed twice (MeshSelection keeps
! repeated nodes), so the list has 5 entries.
! For order 1 Lagrange the DOF index is the node number.
!
!- GetTotalDirichletBCIndex() is the number of indices of the
!  Dirichlet BCs of u; GetTotalDirichletBCIndex(dbc) of a vector dbc.
!- GetDirichletBCIndex() returns an allocated array of the indices.
!- GetDirichletBCIndex_(ans, tsize) and GetDirichletBCIndex_(dbc, ans,
!  tsize) write them in ans, without allocation.
!
! The order of the indices follows the node numbers returned by each
! BC, so the test compares sets of indices.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBCDeallocate
USE DirichletBC_Class, ONLY: DirichletBCImportFromToml
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bcFileName = "AbstractNodeField_bc_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(DirichletBCPointer_), ALLOCATABLE :: extDBC(:)
INTEGER(I4B), ALLOCATABLE :: indx(:)
INTEGER(I4B) :: ans(10), tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=bcFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=bcFileName, tomlName="u")
CALL DirichletBCImportFromToml(obj=extDBC, dom=dom, tomlName="extDBC", &
                               filename=bcFileName)

! Test 1: number of indices
BLOCK
  CALL OK(u%GetTotalDirichletBCIndex() .EQ. 4, &
          "GetTotalDirichletBCIndex: internal dbc")
  CALL OK(u%GetTotalDirichletBCIndex(dbc=extDBC) .EQ. 5, &
          "GetTotalDirichletBCIndex: dbc vector")
END BLOCK

! Test 2: allocated array of indices
BLOCK
  indx = u%GetDirichletBCIndex()
  CALL OK(SIZE(indx) .EQ. 4, "GetDirichletBCIndex: size")
  CALL OK(SameSet(indx, [1, 2, 3, 4]), "GetDirichletBCIndex: values")
  DEALLOCATE (indx)
END BLOCK

! Test 3: indices of the internal list, no allocation
BLOCK
  ans = 0
  CALL u%GetDirichletBCIndex_(ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "GetDirichletBCIndex_: tsize")
  CALL OK(SameSet(ans(1:tsize), [1, 2, 3, 4]), &
          "GetDirichletBCIndex_: values")
END BLOCK

! Test 4: indices of a given vector of Dirichlet BCs
BLOCK
  ans = 0
  CALL u%GetDirichletBCIndex_(dbc=extDBC, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 5, "GetDirichletBCIndex_(dbc): tsize")
  CALL OK(SameSet(ans(1:tsize), [1, 5, 2, 2, 3]), &
          "GetDirichletBCIndex_(dbc): values")
END BLOCK

CALL DirichletBCDeallocate(extDBC)
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! True if a and b have the same size and the same entries (any order)
FUNCTION SameSet(a, b) RESULT(isSame)
  INTEGER(I4B), INTENT(IN) :: a(:)
  INTEGER(I4B), INTENT(IN) :: b(:)
  LOGICAL(LGT) :: isSame
  INTEGER(I4B) :: ii

  isSame = SIZE(a) .EQ. SIZE(b)
  IF (.NOT. isSame) RETURN
  DO ii = 1, SIZE(a)
    isSame = isSame .AND. ANY(b .EQ. a(ii)) .AND. ANY(a .EQ. b(ii))
  END DO
END FUNCTION SameSet

END PROGRAM main
