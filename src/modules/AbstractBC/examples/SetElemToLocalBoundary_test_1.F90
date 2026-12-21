!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the element-to-face data of a boundary condition
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
!
! square_3x2.h5 is the square [0, 10] x [0, 10] with two Quadrangle4
! cells: cell 1 has nodes 1, 5, 6, 4 and cell 2 has nodes 5, 2, 3, 6.
! The boundary is line 1, the bottom edge, with the line elements
! (1, 5) and (5, 2). Each line element is the first face of its cell.
!
! The tests check that:
!
! - before the call, IsElemToFaceInitiated and IsElemToEdgeInitiated
!   are false,
! - after the call both are true,
! - GetTotalElemToFace is 2 and GetElemToFace gives (cell 1, face 1)
!   and (cell 2, face 1),
! - GetTotalElemToEdge is 0, because the mesh is two dimensional,
! - a second call does not change the data,
! - GetDomainPointer gives the domain.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(DirichletBC_) :: obj

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

CALL obj%Initiate(boundary=boundary, dom=dom)

CALL OK(ASSOCIATED(obj%GetDomainPointer(), dom), "GetDomainPointer")

! Test 1: no data before the call
BLOCK
  CALL OK(.NOT. obj%IsElemToFaceInitiated(), &
          "before: IsElemToFaceInitiated is false")
  CALL OK(.NOT. obj%IsElemToEdgeInitiated(), &
          "before: IsElemToEdgeInitiated is false")
END BLOCK

CALL obj%SetElemToLocalBoundary()

! Test 2: flags after the call
BLOCK
  CALL OK(obj%IsElemToFaceInitiated(), &
          "after: IsElemToFaceInitiated is true")
  CALL OK(obj%IsElemToEdgeInitiated(), &
          "after: IsElemToEdgeInitiated is true")
END BLOCK

! Test 3: element-to-face data of the bottom edge
BLOCK
  CALL OK(obj%GetTotalElemToFace() .EQ. 2, "GetTotalElemToFace is 2")
  CALL OK(HasBottomFaces(), "GetElemToFace: (1, 1) and (2, 1)")
END BLOCK

! Test 4: no element-to-edge data in 2D
BLOCK
  CALL OK(obj%GetTotalElemToEdge() .EQ. 0, "GetTotalElemToEdge is 0")
END BLOCK

! Test 5: a second call keeps the data
BLOCK
  CALL obj%SetElemToLocalBoundary()
  CALL OK(obj%GetTotalElemToFace() .EQ. 2 .AND. HasBottomFaces(), &
          "second call keeps the data")
END BLOCK

CALL obj%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! True if the element-to-face data is (cell 1, face 1), (cell 2, face 1)
! in any order
FUNCTION HasBottomFaces() RESULT(ans)
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: cells(2), faces(2), ii

  DO ii = 1, 2
    CALL obj%GetElemToFace(indx=ii, localCellNumber=cells(ii), &
                           localFaceNumber=faces(ii))
  END DO

  ans = ALL(faces .EQ. 1) .AND. ANY(cells .EQ. 1) .AND. &
        ANY(cells .EQ. 2)
END FUNCTION HasBottomFaces

END PROGRAM main
