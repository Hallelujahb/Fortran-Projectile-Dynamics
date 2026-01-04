
integer :: i, k, xp, yp, a, b
real:: theta, teta, pi, t, dt, x, y, v0, g, rantheta

pi = acos(-1.0)
rantheta = pi*(90.0/180.0)	
v0 = 30.0
g = 9.8


!ball
    open(12,file='futbol.xyz',status ='unknown')

    teta = rantheta	

    do k =1, 100			!trial loop
	    t=0
	    dt = 0.01
	    theta = (1.0-2.0*ran())*teta

    do i =1, 100			!projectile loop
	
	
	    t = t +dt
	    y = v0*sin(theta/2)*t 
	    x =v0*cos(theta/2)*t

	
	
	    if(x.gt.10.0.and.x.lt.11.0.and.y.lt.1.and.y.gt.-1)then

	    if(rantheta.gt.0 )then
	    rantheta = rantheta - pi*(2/180.0)
	    teta = rantheta
	    endif	
	
	    print*, 1
	    write(12,*) 1 
	    write(12,*) 'Ball in'
	    write(12,*) 'A',x,y, 2
	
	
	    else
	    !print*, 0
	    write(12,*) 1
	    write(12,*) 'Ball out'
	    write(12,*) 'B',x,y, 2
	
	    endif

	enddo

    enddo
!


!goal
    open(13,file='goal.xyz',status ='unknown')
    write(13,*) 45
    write(13,*) 'Goal'

   do a = 8, 10
      do b = 0, 3
        write(13, *) 'a', a, -1, b
      enddo
    enddo

    do a = 8, 10
      do b = 0, 3
        write(13, *) 'a', a, 1, b
      enddo
    enddo

    do a = -1, 1
      do b = 0, 3
        write(13, *) 'a', 10, a, b
      enddo
    enddo

    do a = 8, 10
      do b = -1, 1
        write(13, *) 'a', a, b, 3
      enddo
    enddo

!


!ground
    open(14,file='fut_grd.xyz',status ='unknown')

    write(14,*) 121
    write(14,*) 'points'

    do yp = -5, 5
	    do xp = 1, 11

        	write(14,*) 'A', xp, yp, 0
		enddo
    enddo
!






end

