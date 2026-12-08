# Store a matrix and its inverse in the environment shared by the accessors.
makeCacheMatrix <- function(x = matrix()) {
  inverse <- NULL

  set <- function(y) {
    x <<- y
    inverse <<- NULL
  }
  get <- function() x
  setinverse <- function(value) {
    inverse <<- value
  }
  getinverse <- function() inverse

  list(set = set, get = get,
       setinverse = setinverse, getinverse = getinverse)
}

# Reuse the inverse until set() replaces the matrix.
cacheSolve <- function(x, ...) {
  inverse <- x$getinverse()
  if (!is.null(inverse)) {
    message("getting cached data")
    return(inverse)
  }

  inverse <- solve(x$get(), ...)
  x$setinverse(inverse)
  inverse
}
