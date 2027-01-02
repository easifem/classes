!> author: Shion Shimizu
! date: 2027-01-01
! summary: Get the number of quadrature points of every element
!
! The mesh has two quadrangles of order 1 and 2. An element of order p has
! (p + 1)**2 points, so the numbers are 4 and 9.
!
! - tsize is the number of elements.
! - Each number is equal to the one of GetTotalQuadraturePoints.
! - The entries of ans after tsize do not change.
! - An inactive element gets 0.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: Elemdata_
USE ElemData_Class, ONLY: Elemdata_Set
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5File = "GetTotalQuadraturePoints__test_1.h5"
TYPE(MSHFile_) :: mshFile
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: obj
CLASS(AbstractMesh_), POINTER :: meshptr
TYPE(Elemdata_), POINTER :: elemptr
INTEGER(I4B) :: ans(3), want(2), tsize, iel

CALL e%SetQuietMode(math%yes)

! The mesh is a text fixture, so make its HDF5 file first
CALL mshFile%Initiate(filename="./fixtures/h1_two_quads.msh.txt", &
                      STATUS="OLD", ACTION="READ")
CALL mshFile%OPEN()
CALL mshFile%READ()
CALL meshfile%Initiate(filename=h5File, mode="NEW")
CALL meshfile%SetOverwriteStat(math%yes)
CALL meshfile%OPEN()
CALL mshFile%Export(hdf5=meshfile, group="")
CALL mshFile%DEALLOCATE()
CALL dom%Initiate(meshfile, "")
meshptr => dom%GetMeshPointer()

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchical", &
                  order=[1_I4B, 2_I4B], dom=dom, islocal=math%yes)

! Test 1: all elements are active
ans = -1
CALL obj%GetTotalQuadraturePoints_(ans=ans, tsize=tsize)
DO iel = 1, 2
  want(iel) = obj%GetTotalQuadraturePoints(globalElement=iel, &
                                           islocal=math%yes)
END DO
CALL OK(tsize .EQ. 2, "tsize is the number of elements")
CALL OK(ALL(ans(1:2) .EQ. want), "same as GetTotalQuadraturePoints")
CALL OK(ALL(ans(1:2) .EQ. [4, 9]), "known values")
CALL OK(ans(3) .EQ. -1, "the entries after tsize do not change")

! Test 2: local element 1 is inactive
elemptr => meshptr%GetElemDataPointer(globalElement=1, islocal=math%yes)
CALL Elemdata_Set(obj=elemptr, isActive=math%no)
CALL obj%GetTotalQuadraturePoints_(ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 2 .AND. ALL(ans(1:2) .EQ. [0, 9]), &
        "an inactive element gets 0")

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
