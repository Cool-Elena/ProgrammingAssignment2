
## Programming Assignment 2
## These functions cache the inverse of a matrix.
## If the matrix changes, the cached inverse is cleared.

## Create a matrix object that can cache its inverse.

makeCacheMatrix <- function(x = matrix()) {
  
  inv <- NULL
  
  set <- function(y) {
    x <<- y
    inv <<- NULL
  }
  
  get <- function() {
    x
  }
  
  setinverse <- function(inverse) {
    inv <<- inverse
  }
  
  getinverse <- function() {
    inv
  }
  
  list(
    set = set,
    get = get,
    setinverse = setinverse,
    getinverse = getinverse
  )
}


## Return the inverse of a matrix, using the cache if available.

cacheSolve <- function(x, ...) {
  
  inv <- x$getinverse()
  
  if (!is.null(inv)) {
    message("Getting cached inverse")
    return(inv)
  }
  
  mat <- x$get()
  inv <- solve(mat, ...)
  
  x$setinverse(inv)
  
  inv
}
