!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Node to node data of domains whose node numbers have gaps
!
! InitiateNodeToNodeData maps the global node numbers of domain 1 to those
! of domain 2. Both meshes cover [0, 2] x [0, 1]:
!
!   two_quads_a                     two_quads_sparse
!   5 ---- 7 ---- 9                 2 ---- 4 ---- 6
!   | 101  | 205  |                 |  21  |  22  |
!   1 ---- 2 ---- 4                12 --- 10 ---- 8
!
! The file of two_quads_a also has the nodes 3, 6 and 8, which are in no
! surface element.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivity_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: nameA = "InitiateNodeToNodeData_test_3_a.h5"
CHARACTER(*), PARAMETER :: nameS = "InitiateNodeToNodeData_test_3_s.h5"
INTEGER(I4B), PARAMETER :: mapSA(12) = &
                           [0, 5, 0, 7, 0, 9, 0, 4, 0, 2, 0, 1]
INTEGER(I4B), PARAMETER :: mapAS(9) = [12, 10, 0, 8, 2, 0, 4, 0, 6]
TYPE(FEDomain_) :: domA, domS
TYPE(HDF5File_) :: fileA, fileS
INTEGER(I4B), POINTER :: n2n(:)

CALL e%SetQuietMode(math%yes)

CALL MakeDomain("./meshdata/two_quads_a.msh.txt", nameA, fileA, domA)
CALL MakeDomain("./meshdata/two_quads_sparse.msh.txt", nameS, fileS, domS)

! Test 1: even numbers to the numbers of A
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateNodeToNodeData(domain1=domS, domain2=domA)
  n2n => obj%GetNodeToNodePointer()
  CALL OK(SIZE(n2n) .EQ. 12_I4B, "sparse to A: size")
  IF (SIZE(n2n) .EQ. 12_I4B) THEN
    CALL OK(ALL(n2n .EQ. mapSA), "sparse to A: map")
  END IF
END BLOCK

! Test 2: the numbers of A to even numbers
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateNodeToNodeData(domain1=domA, domain2=domS)
  n2n => obj%GetNodeToNodePointer()
  CALL OK(SIZE(n2n) .EQ. 9_I4B, "A to sparse: size")
  IF (SIZE(n2n) .EQ. 9_I4B) THEN
    CALL OK(ALL(n2n .EQ. mapAS), "A to sparse: map")
  END IF
END BLOCK

! Test 3: a domain to itself
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateNodeToNodeData(domain1=domS, domain2=domS)
  n2n => obj%GetNodeToNodePointer()
  CALL OK(ALL(n2n .EQ. [0, 2, 0, 4, 0, 6, 0, 8, 0, 10, 0, 12]), &
          "sparse to itself")
END BLOCK

NULLIFY (n2n)
CALL domA%DEALLOCATE()
CALL domS%DEALLOCATE()
CALL fileA%DEALLOCATE()
CALL fileS%DEALLOCATE()
CALL DeleteFile(nameA)
CALL DeleteFile(nameS)

CONTAINS

!----------------------------------------------------------------------------
!                                                                MakeDomain
!----------------------------------------------------------------------------

! Read a Gmsh text mesh, write it to an HDF5 file and read the domain.

SUBROUTINE MakeDomain(mshName, h5Name, meshfile, dom)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file
  TYPE(FEDomain_), INTENT(INOUT) :: dom
  !! domain read from meshfile

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
END SUBROUTINE MakeDomain

!----------------------------------------------------------------------------
!                                                                DeleteFile
!----------------------------------------------------------------------------

SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to delete

  INTEGER :: unitno

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE DeleteFile

END PROGRAM main
