
implicit none
integer :: i, j, k, x, y
real :: pi, r, alpha, theta, teta, t, dt, v0, g, rantheta, rang, rang1, angle

pi = acos(-1d0)

!ground
    open(30,file='ground.xyz',status ='unknown')

    write(30,*) 41**2
    write(30,*) 'points'

    do i = -10, 10
	    do j = -20, 20 
	
	     write(30,*) 'A',j, 0, i
	
	    enddo

    enddo
!

!pole
    open(41,file= 'pole.xyz', status = 'unknown')

    write(41,*) 3*3*20
    write(41,*) 'stand'

    do i = 17, 20 !67, 70
        do j = -1, 1
            do k = 0, 20

                 write(41,*) 'A', i, k, j
            enddo
        enddo
    enddo
!

!ring
    open(14,file='hoop.xyz',status ='unknown')

    write(14,*) 100
    write(14,*) 'Hoop'

    do i = 1, 100
	    alpha = 2*pi*ran()
	    r = 2
	    j = 71.075 + r*cos(alpha)
		    k = r*sin(alpha)
		    write(14,*) 'd', j - 56 , 18, k
		    print*, j-56, 18	

    enddo


!

!projectile
    rantheta = pi*(3.0/8.0)
    rang = pi*(1.0/8.0)
    rang1 = rang*2
    v0 = 30.0
    g = 9.8

    open(12,file='ball.xyz',status ='unknown')

    teta = 1	

    do k =1, 100			!trial loop

	    t=0
	    dt = 0.01
	    theta = (rang - rang1*ran())*teta  + rantheta
	    
        do i =1, 300			!projectile loop
	
            t = t +dt
            y = (v0*sin(theta/2)*t - (0.5*g*(t**2))) + 9
            x = (v0*cos(theta/2)*t)/2 - 17
            angle = theta*180/pi
    
            if (y .lt. 0) exit
    
            if(x.gt.14.0 .and. x.lt.17.0 .and. y.eq.18)then
    
                if(teta .gt. 0.1 )then
                    teta = teta - 0.0055

                else
                    teta = teta
            
                endif	
                
                !print*, 1
                write(12,*) 1 
                write(12,*) 'Ball in'
                write(12,*) 'A',x,y, 0.0
                
                
            else
                !print*, 0
                write(12,*) 1
                write(12,*) 'Ball out'
                write(12,*) 'B',x,y, 0.0
        
            endif
    
        
        enddo
    
    enddo
    
!





end
    
 