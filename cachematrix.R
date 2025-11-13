## makeCacheMatrix: creates a special "matrix" object that can cache its inverse.
makeCacheMatrix <- function(x = matrix()) {
  inv <- NULL  # initialize inverse as NULL
  
  # set function to assign new matrix and reset inverse
  set <- function(y) {
    x <<- y
    inv <<- NULL
  }
  
  # get function to return matrix
  get <- function() x
  
  # set the inverse
  setInverse <- function(inverse) inv <<- inverse
  
  # get the inverse
  getInverse <- function() inv
  
  # return list of functions
  list(set = set,
       get = get,
       setInverse = setInverse,
       getInverse = getInverse)
}


## cacheSolve: computes the inverse of the special "matrix" returned by makeCacheMatrix above.
## If the inverse has already been calculated (and the matrix has not changed),
## then the cachesolve retrieves the inverse from the cache.

cacheSolve <- function(x, ...) {
  inv <- x$getInverse()
  
  # check if inverse already exists
  if (!is.null(inv)) {
    message("getting cached data")
    return(inv)
  }
  
  # otherwise, compute inverse
  mat <- x$get()
  inv <- solve(mat, ...)  # compute matrix inverse
  x$setInverse(inv)       # cache the inverse
  inv                     # return the inverse
}
