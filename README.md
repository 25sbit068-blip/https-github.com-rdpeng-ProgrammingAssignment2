# Creates a special "matrix" list object that stores matrix x and caches its inverse inv
makeCacheMatrix <- function(x = matrix()) {
  inv <- NULL  # Initializes cached inverse as NULL
  #Updates matrix x in the parent environment and resets cached inv to NULL
  set <- function(y) {
    x <<- y
    inv <<- NULL
  }

  #Returns the stored matrix x
  get <- function() x

  #Saves the computed inverse in inv using lexical scoping (<<-)[span_15](start_span)[span_15](end_span)[span_16](start_span)[span_16](end_span)[span_17](start_span)[span_17](end_span)
  setinverse <- function(inverse) inv <<- inverse

  #Retrieves the cached inverse (or NULL if not yet computed)
  getinverse <- function() inv

  #Returns helper functions as a list
  list(set = set, get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}

# Computes or retrieves the cached inverse of the special matrix created above[span_24](start_span)[span_24](end_span)[span_25](start_span)[span_25](end_span)
cacheSolve <- function(x, ...) {
  inv <- x$getinverse()  # Checks for an existing cached inverse
  #If cached, prints a message and returns the cached inverse without recomputing
  if (!is.null(inv)) {
    message("getting cached data")
    return(inv)
  }

  #Otherwise gets the matrix, computes its inverse with solve(), caches it, and returns it
  data <- x$get()
  inv <- solve(data, ...)
  x$setinverse(inv)
  inv
}
