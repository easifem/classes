!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Get the number of quadrature points of an element without SetFE
!
! The local element iel has the order 1 + MOD(iel - 1, 3), so elements of
! one mesh have different numbers of quadrature points. The test uses a
! triangle, a quadrangle, a hexahedron and a tetrahedron mesh.
!
! - The number is equal to the number of points that SetFE and
!   GetQuadraturePoints give, for local and global element numbers.
! - The number is equal to the known value. An element of order p has
!   (p + 1)**2 points for a quadrangle, (p + 1)**3 for a hexahedron, and
!   3 and 6 points for a triangle of order 1 and 2.
! - The largest number is GetMaxTotalQuadraturePoints.
! - After a call for another element, SetFE gives the right points again.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Deallocate => DEALLOCATE
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tetFile = "GetTotalQuadraturePoints_test_1.h5"
TYPE(MSHFile_) :: mshFile
TYPE(HDF5File_) :: meshfile

CALL e%SetQuietMode(math%yes)

! The tetrahedron mesh is a text fixture, so make its HDF5 file first
CALL mshFile%Initiate(filename="./fixtures/h1_tet4_cube.msh.txt", &
                      STATUS="OLD", ACTION="READ")
CALL mshFile%OPEN()
CALL mshFile%READ()
CALL meshfile%Initiate(filename=tetFile, mode="NEW")
CALL meshfile%SetOverwriteStat(math%yes)
CALL meshfile%OPEN()
CALL mshFile%Export(hdf5=meshfile, group="")
CALL meshfile%DEALLOCATE()
CALL mshFile%DEALLOCATE()

CALL CheckMesh("./meshdata/small_tri3_mesh.h5", "Triangle", [3, 6, 0])
CALL CheckMesh("./meshdata/very_small_quad4_mesh.h5", "Quadrangle", &
               [4, 9, 16])
CALL CheckMesh("./meshdata/small_hexa8_mesh.h5", "Hexahedron", &
               [8, 27, 64])
CALL CheckMesh(tetFile, "Tetrahedron", [0, 0, 0])

CONTAINS

!----------------------------------------------------------------------------
!                                                                  CheckMesh
!----------------------------------------------------------------------------

SUBROUTINE CheckMesh(filename, name, want)
  CHARACTER(*), INTENT(IN) :: filename
  !! HDF5 mesh file
  CHARACTER(*), INTENT(IN) :: name
  !! name of the element, used in the messages
  INTEGER(I4B), INTENT(IN) :: want(3)
  !! number of points for the orders 1, 2 and 3; 0 is not checked

  TYPE(HDF5File_) :: afile
  TYPE(FEDomain_) :: dom
  TYPE(FEDOF_) :: obj
  CLASS(AbstractMesh_), POINTER :: meshptr
  INTEGER(I4B), ALLOCATABLE :: order(:), nLocal(:), nGlobal(:), nSetFE(:)
  INTEGER(I4B) :: iel, tcell, ii
  LOGICAL :: isok

  CALL afile%Initiate(filename, mode="READ")
  CALL afile%OPEN()
  CALL dom%Initiate(afile, "")
  meshptr => dom%GetMeshPointer()
  tcell = meshptr%GetTotalElements()
  ALLOCATE (order(tcell), nLocal(tcell), nGlobal(tcell), nSetFE(tcell))
  order = [(1 + MOD(iel - 1, 3), iel=1, tcell)]

  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchical", &
                    order=order, dom=dom, islocal=math%yes)

  DO iel = 1, tcell
    nLocal(iel) = obj%GetTotalQuadraturePoints(globalElement=iel, &
                                               islocal=math%yes)
  END DO
  DO iel = 1, tcell
    nGlobal(iel) = obj%GetTotalQuadraturePoints( &
                   globalElement=meshptr%GetGlobalElemNumber(iel))
  END DO
  DO iel = 1, tcell
    nSetFE(iel) = CountWithSetFE(obj, iel)
  END DO

  CALL OK(ALL(nLocal .EQ. nSetFE), name//": same number as with SetFE")
  CALL OK(ALL(nGlobal .EQ. nSetFE), name//": global element number")

  isok = math%yes
  DO ii = 1, 3
    IF (want(ii) .GT. 0) THEN
      isok = isok .AND. ALL(nLocal .EQ. want(ii) .OR. order .NE. ii)
    END IF
  END DO
  IF (ANY(want .GT. 0)) CALL OK(isok, name//": known values")

  CALL OK(MAXVAL(nLocal) .EQ. obj%GetMaxTotalQuadraturePoints(), &
          name//": largest number")

  ! SetFE sets the quadrature order again
  IF (tcell .GT. 1) THEN
    ii = obj%GetTotalQuadraturePoints(globalElement=2, islocal=math%yes)
    CALL OK(CountWithSetFE(obj, 1) .EQ. nLocal(1) .AND. &
            ii .NE. nLocal(1), name//": SetFE after the call")
  END IF

  CALL obj%DEALLOCATE()
  CALL dom%DEALLOCATE()
  CALL afile%DEALLOCATE()
END SUBROUTINE CheckMesh

!----------------------------------------------------------------------------
!                                                             CountWithSetFE
!----------------------------------------------------------------------------

FUNCTION CountWithSetFE(obj, iel) RESULT(ans)
  TYPE(FEDOF_), INTENT(INOUT) :: obj
  !! FEDOF object
  INTEGER(I4B), INTENT(IN) :: iel
  !! local element number
  INTEGER(I4B) :: ans
  !! number of points that GetQuadraturePoints makes

  CLASS(AbstractFE_), POINTER :: feptr
  TYPE(QuadraturePoint_) :: quad

  CALL obj%SetFE(globalElement=iel, islocal=math%yes)
  feptr => obj%GetFEPointer(globalElement=iel, islocal=math%yes)
  CALL feptr%GetQuadraturePoints(quad=quad)
  ans = SIZE(quad%points, 2)
  CALL QuadraturePoint_Deallocate(quad)
END FUNCTION CountWithSetFE

END PROGRAM main
