!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetVertexDOF and GetTotalVertexDOF of OneDimFEDOF
!
! In OneDimFEDOF the vertex dof of a node is its local node number.
! The vertex dofs come first: 1, ..., total number of nodes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)

! mesh of 3 elements on [0, 1], 4 nodes
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=3)

CALL obj%Initiate(order=3, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Lagrange", &
                  fetype=TypeFEVariableOpt%scalar, &
                  ipType=TypeQuadratureOpt%equidistance, &
                  basisType=TypePolynomialOpt%monomial, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)

! Test 1: total vertex dof equals the number of nodes
BLOCK
  CALL OK(obj%GetTotalVertexDOF() .EQ. 4, "GetTotalVertexDOF: 4")
  CALL OK(obj%GetTotalVertexDOF() .EQ. dom%GetTotalVertexNodes(), &
          "GetTotalVertexDOF: equals total vertex nodes")
END BLOCK

! Test 2: each node has one vertex dof, equal to its node number
BLOCK
  INTEGER(I4B) :: ans(4), tsize, inode
  LOGICAL :: isok
  isok = .TRUE.
  DO inode = 1, 4
    ans = 0
    CALL obj%GetVertexDOF(globalNode=inode, ans=ans, tsize=tsize, &
                          islocal=math%no)
    isok = isok .AND. (tsize .EQ. 1) .AND. (ans(1) .EQ. inode)
  END DO
  CALL OK(isok, "GetVertexDOF: one dof per node, equal to node number")
END BLOCK

! Test 3: vertex dofs do not depend on the order
BLOCK
  INTEGER(I4B) :: ans(1), tsize
  CALL obj%Initiate(order=1, mesh=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    quadratureType=TypeQuadratureOpt%gaussLegendre)
  CALL obj%GetVertexDOF(globalNode=4, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 1 .AND. ans(1) .EQ. 4, "GetVertexDOF: order 1")
  CALL OK(obj%GetTotalVertexDOF() .EQ. obj%GetTotalDOF(), &
          "order 1: all dofs are vertex dofs")
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
