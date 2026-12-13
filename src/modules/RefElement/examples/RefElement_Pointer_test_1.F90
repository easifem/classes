!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing RefElement_Pointer function of RefElementFactory

PROGRAM main
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Triangle6
USE GlobalData, ONLY: Triangle3
USE RefElementFactory, ONLY: RefElement_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(AbstractRefElement_), POINTER :: ptr

! Test 1: Line3 gives a linear reference line
ptr => RefElement_Pointer(Line3)
CALL OK(ASSOCIATED(ptr), "Line3: pointer is associated")
CALL OK(ptr%GetName() .EQ. Line2, "Line3: element is RefLine_")
DEALLOCATE (ptr)

! Test 2: Triangle6 gives a linear reference triangle
ptr => RefElement_Pointer(Triangle6)
CALL OK(ptr%GetName() .EQ. Triangle3, "Triangle6: element is RefTriangle_")
DEALLOCATE (ptr)

! Test 3: the topology name works too
ptr => RefElement_Pointer(Hexahedron)
CALL OK(ptr%GetName() .EQ. Hexahedron8, &
        "Hexahedron: element is RefHexahedron_")
DEALLOCATE (ptr)

! Test 4: an unknown type gives a null pointer
ptr => RefElement_Pointer(-1)
CALL OK(.NOT. ASSOCIATED(ptr), "unknown type: pointer is null")

END PROGRAM main
