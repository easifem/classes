!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetParam method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTopology_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle3
USE RefTriangle_Class, ONLY: RefTriangle_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RefTriangle_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(nsd=2, baseContinuity="H1", &
                  baseInterpolation="LagrangeInterpolation")

! Test 1: integer parameters
BLOCK
  INTEGER(I4B) :: ec(4), xidim, name, nsd

  CALL obj%GetParam(entityCounts=ec, xidimension=xidim, name=name, &
                    nsd=nsd)
  CALL OK(ALL(ec .EQ. [3, 3, 1, 0]), "entityCounts is [3, 3, 1, 0]")
  CALL OK(xidim .EQ. 2, "xidimension is 2")
  CALL OK(name .EQ. Triangle3, "name is Triangle3")
  CALL OK(nsd .EQ. 2, "nsd is 2")
END BLOCK

! Test 2: allocatable parameters
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)

  CALL obj%GetParam(xij=xij, topology=topo)
  CALL OK(ALL(SHAPE(xij) .EQ. [2, 3]), "xij has shape [2, 3]")
  CALL OK(SIZE(topo) .EQ. 7, "topology has 7 entities")
END BLOCK

! Test 3: the whole base reference element
BLOCK
  TYPE(ReferenceElement_) :: refelem

  CALL obj%GetParam(refelem=refelem)
  CALL OK(refelem%name .EQ. Triangle3, "refelem%name is Triangle3")
  CALL OK(refelem%nsd .EQ. 2, "refelem%nsd is 2")
END BLOCK

! Test 4: names of the basis
BLOCK
  TYPE(String) :: bc, bi

  CALL obj%GetParam(baseContinuity=bc, baseInterpolation=bi)
  CALL OK(bc%chars() .EQ. "H1", "baseContinuity is H1")
  CALL OK(bi%chars() .EQ. "LagrangeInterpolation", &
          "baseInterpolation is LagrangeInterpolation")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
