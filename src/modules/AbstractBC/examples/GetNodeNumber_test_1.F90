!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Boundary DOFs of a boundary condition in a conforming space
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
!
! square_3x2.h5 is the square [0, 10] x [0, 10] with two Quadrangle4
! cells. The boundary is line 1, the bottom edge, with nodes 1, 5, 2 and
! two line elements. The space is H1 Lagrange (not broken).
!
! - Order 1: the boundary has 3 vertex DOFs and no face DOF.
! - Order 2: the boundary has 3 vertex DOFs and 1 DOF on each of its two
!   faces, so 5 DOFs.
!
! The tests check GetTotalNodeNum, the size and start indices returned
! by GetNodeNumber, and that the DOFs are distinct and valid.

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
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
TYPE(FEDOF_) :: fedof
TYPE(DirichletBC_) :: obj
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

DO order = 1, 2
  CALL fedof%Initiate( &
    order=order, dom=dom, baseContinuity="H1", &
    baseInterpolation="Lagrange", isBrokenSpace=math%no, &
    ipType=ipopt%Equidistance, quadratureIsHomogeneous=math%yes, &
    quadratureType=[quadopt%GaussLegendre], &
    quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

  CALL obj%Initiate(boundary=boundary, dom=dom)

  ! Test 1: total number of boundary DOFs
  BLOCK
    CALL OK(obj%GetTotalNodeNum(fedof) .EQ. 2 * order + 1, &
            "order="//ToString(order)//": GetTotalNodeNum")
  END BLOCK

  ! Test 2: DOFs and start indices from GetNodeNumber
  BLOCK
    INTEGER(I4B) :: nodeNum(20), tsize, iNodeOnNode, iNodeOnFace, &
                    iNodeOnEdge
    CHARACTER(:), ALLOCATABLE :: label

    label = "order="//ToString(order)//": GetNodeNumber: "

    CALL obj%GetNodeNumber(fedof=fedof, nodeNum=nodeNum, tsize=tsize, &
                           iNodeOnNode=iNodeOnNode, &
                           iNodeOnFace=iNodeOnFace, &
                           iNodeOnEdge=iNodeOnEdge)

    CALL OK(tsize .EQ. 2 * order + 1, label//"tsize")
    CALL OK(iNodeOnNode .EQ. 1, label//"iNodeOnNode = 1")
    CALL OK(iNodeOnFace .EQ. 4, label//"iNodeOnFace = 4")
    CALL OK(iNodeOnEdge .EQ. tsize + 1, label//"iNodeOnEdge = tsize + 1")
    CALL OK(IsValid(nodeNum(1:tsize), fedof%GetTotalDOF()), &
            label//"DOFs are distinct and valid")
  END BLOCK

  CALL obj%DEALLOCATE()
  CALL fedof%DEALLOCATE()
END DO

CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! True if all dofs are in 1..n and no two are equal
FUNCTION IsValid(dofs, n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: dofs(:), n
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: ii

  ans = ALL(dofs .GE. 1) .AND. ALL(dofs .LE. n)
  DO ii = 2, SIZE(dofs)
    ans = ans .AND. ALL(dofs(1:ii - 1) .NE. dofs(ii))
  END DO
END FUNCTION IsValid

END PROGRAM main
