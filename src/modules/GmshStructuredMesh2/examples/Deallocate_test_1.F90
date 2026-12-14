!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate resets a structured grid to the empty state
!
! After Deallocate the counts are zero, the arrays are not allocated,
! the filename is empty and recombineAll is true again.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshStructuredMesh2_) :: obj
REAL(DFP) :: p1(3, 2), p2(3, 2)

CALL e%SetQuietMode(math%yes)

p1 = 0.0_DFP
p1(1, 2) = 1.0_DFP
p2 = 0.0_DFP
p2(2, 2) = 1.0_DFP

CALL obj%Initiate(filename="Deallocate_test_1.msh", &
                  pointsOnAxis1=p1, transfinitePointsOnAxis1=[3], &
                  pointsOnAxis2=p2, transfinitePointsOnAxis2=[3], &
                  recombineAll=math%no)

CALL obj%DEALLOCATE()

! Test 1: counts are zero
BLOCK
  CALL OK(ALL(obj%tPoints .EQ. 0), "tPoints is 0")
  CALL OK(obj%tEdges1 .EQ. 0, "tEdges1 is 0")
  CALL OK(obj%tEdges2 .EQ. 0, "tEdges2 is 0")
  CALL OK(obj%tEdges .EQ. 0, "tEdges is 0")
  CALL OK(obj%tSurfaces .EQ. 0, "tSurfaces is 0")
END BLOCK

! Test 2: allocatable arrays are deallocated
BLOCK
  CALL OK(.NOT. ALLOCATED(obj%allPoints), "allPoints")
  CALL OK(.NOT. ALLOCATED(obj%edges), "edges")
  CALL OK(.NOT. ALLOCATED(obj%edge_tfp), "edge_tfp")
  CALL OK(.NOT. ALLOCATED(obj%edge_coeff), "edge_coeff")
  CALL OK(.NOT. ALLOCATED(obj%edge_meshType), "edge_meshType")
  CALL OK(.NOT. ALLOCATED(obj%curveLoops), "curveLoops")
END BLOCK

! Test 3: filename is empty and recombineAll is back to true
BLOCK
  CALL OK(LEN_TRIM(obj%filename%chars()) .EQ. 0, "filename is empty")
  CALL OK(obj%recombineAll, "recombineAll is true")
END BLOCK

! Test 4: Deallocate of an empty object does nothing
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(obj%tEdges .EQ. 0, "second Deallocate")
END BLOCK

END PROGRAM main
