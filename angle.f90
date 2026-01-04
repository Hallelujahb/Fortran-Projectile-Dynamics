!probably still needs to be debugged, different values of v0 other than 20 are not working
implicit none

integer, parameter :: h = 10
integer :: i, n, y, x, k
real :: g, t, dt, v0, theta, pi, angle
real, dimension(1, 1) :: max
real, allocatable, dimension(:) :: min

pi = acos(-1d0)

g = 10.0
t = 0.0
dt = 0.1 
v0 = 20.0
min = 0
max = 0

do n = 1, 100
        t = t + dt


    do i = 1, 180 
        angle = i
        theta = (angle*pi)/180

        y = v0*sin(theta)*t - 0.5*(g*(t**2))
        x = v0*cos(theta)*t
        !print*,  n, i, angle, theta, x, y, t

        !the x range is between 15 - 17 and y is 15
            if (y .eq. 15 .and. x .eq. 15) then
                !print*, 'min', angle, t
                min = [min, angle]
                !print*, 'array1', min
            endif
            


            if (y .eq. 15 .and. x .eq. 17) then
                !print*, 'max', angle, t
                max(1, 1) = angle
                !print*, 'array2', max
            endif

        
        

        !needs to be debugged
        !if(y<0) cycle
        !if(x<0) cycle
        
    enddo   
    
    
    
enddo

print*, 'minimum angle', min(1)
print*, 'maximum angle ', max



end program