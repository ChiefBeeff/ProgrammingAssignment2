## The makeCacheMatrix function creates and saves a special matrix object, which can then be used to cache its inverse
## The cacheSolve function calculates the inverse of the special matrix created by makeCacheMatrix, or if the inverse has already been 
## calculated, then cacheSolve will pull the answer from the cache

## The makeCacheMatrix function creates a closure that stores both the matrix and its inverse(which is initially recorded as NULL), and provides
## getter and setter functions to retrieve and change the value of such.

makeCacheMatrix <- function(x = matrix()) {
        inv <- NULL
        set <- function(y) {
                x <<- y
                inv <<- NULL
        }
        get <- function() x
        setinverse <- function(inverse) inv <<- inverse
        getinverse <- function() inv
        list(set = set,get = get,setinverse = setinverse, getinverse = getinverse)
}


## The cacheSolve function first checks to see if an inverse is already cached. If yes, then it returns the inverse immediately. If no,
## the function computes it using solve(), caches it, and then returns it.

cacheSolve <- function(x, ...) {
        inv <- x$getinverse()
        
        ## This will return the inverse if it has already been calculated
        if (!is.null(inv)) {
                message("loading cached inverse")
                return(inv)
        }
        
        ## If no saved interest, the following code will calcuate the inverse
        data <- x$get()
        inv <- solve(data,...)
        
        ## The following will store the inverse in the cache
        x$setinverse(inv)
        inv
}
