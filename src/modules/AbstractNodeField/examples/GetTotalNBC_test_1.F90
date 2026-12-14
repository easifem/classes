!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Number of Neumann BCs and pointers to them
!
! u (see AbstractNodeField_bc_test.toml) has two Neumann BCs on edges
! (right: 2 nodes, bottom: 3 nodes) and two point Neumann BCs (points 1
! and 3). v (see AbstractNodeField_test.toml) has no boundary
! conditions.
!
!- GetTotalNBC and GetTotalPointNBC return the number of Neumann and
!  point Neumann BCs (zero if there are none).
!- GetNBCPointer(indx) and GetPointNBCPointer(indx) return a pointer
!  to the BC number indx.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE NeumannBC_Class, ONLY: NeumannBC_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bcFileName = "AbstractNodeField_bc_test.toml"
CHARACTER(*), PARAMETER :: tomlFileName = "AbstractNodeField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u, v
CLASS(NeumannBC_), POINTER :: nbc

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=bcFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=bcFileName, tomlName="u")
CALL v%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Test 1: number of Neumann BCs
BLOCK
  CALL OK(u%GetTotalNBC() .EQ. 2, "GetTotalNBC")
  CALL OK(u%GetTotalPointNBC() .EQ. 2, "GetTotalPointNBC")
END BLOCK

! Test 2: a field without boundary conditions
BLOCK
  CALL OK(v%GetTotalNBC() .EQ. 0, "GetTotalNBC: no BC")
  CALL OK(v%GetTotalPointNBC() .EQ. 0, "GetTotalPointNBC: no BC")
END BLOCK

! Test 3: pointers to the Neumann BCs on edges
BLOCK
  nbc => u%GetNBCPointer(indx=1)
  CALL OK(ASSOCIATED(nbc), "GetNBCPointer(1): associated")
  CALL OK(nbc%GetTotalNodeNum(fedof=fedof) .EQ. 2, &
          "GetNBCPointer(1): right edge has 2 nodes")

  nbc => u%GetNBCPointer(indx=2)
  CALL OK(ASSOCIATED(nbc), "GetNBCPointer(2): associated")
  CALL OK(nbc%GetTotalNodeNum(fedof=fedof) .EQ. 3, &
          "GetNBCPointer(2): bottom edge has 3 nodes")
  NULLIFY (nbc)
END BLOCK

! Test 4: pointers to the point Neumann BCs
BLOCK
  nbc => u%GetPointNBCPointer(indx=1)
  CALL OK(ASSOCIATED(nbc), "GetPointNBCPointer(1): associated")
  CALL OK(nbc%GetTotalNodeNum(fedof=fedof) .EQ. 1, &
          "GetPointNBCPointer(1): one node")

  nbc => u%GetPointNBCPointer(indx=2)
  CALL OK(ASSOCIATED(nbc), "GetPointNBCPointer(2): associated")
  NULLIFY (nbc)
END BLOCK

CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
