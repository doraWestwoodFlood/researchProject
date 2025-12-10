module ParticleSwarm where 
import Control.Monad.Random 
import System.Random        
import Data.List           
import Data.Ord (comparing)
import Control.Monad (replicateM)


--TODO: Use functors (fmap) and nat transformation like the paper? Also make sure swarm has cfg as a part of it (can you do nested structs?)

type Vector = [Double]

-- Particle data. pBestPos stores the personal best of each particle.
data Particle = Particle
  { position :: Vector
  , velocity :: Vector
  , pBestPos :: Vector  
  , pBestVal :: Double  
  } deriving (Show)

-- Swarm data. gBestPos is used for the social component. 
data Swarm = Swarm
  { particles :: [Particle]
  , gBestPos  :: Vector 
  , gBestVal  :: Double
  } deriving (Show)

-- Coeffients for the different components
data Config = Config
  { w  :: Double -- IneGt
  , c1 :: Double -- Cognitive coefficient 
  , c2 :: Double -- Social coefficient 
  }

--Vector operations 
add :: Vector -> Vector -> Vector
add = zipWith (+)

sub :: Vector -> Vector -> Vector
sub = zipWith (-)

scale :: Double -> Vector -> Vector
scale s = map (* s) -- Scale used with config since we are scaling each different component. 

-- Advances the entire swarm by one time step
stepSwarm :: Config 
          -> (Vector -> Double)   -- The Fitness Function
          -> Swarm                -- Current State
          -> Rand StdGen Swarm    -- Next State (wrapped in Random Monad)

stepSwarm cfg fitnessFunc currentSwarm = do
    -- Evolve every particle 
    newParticles <- mapM (updateParticle cfg (gBestPos currentSwarm) fitnessFunc) (particles currentSwarm)
    
    {-
    Gets the list of particles from current swarm, and mapsM (due to random monad) onto it
    update particle, where cfg is the config defined above, and it updates based on the gBestPos of the current swarm
    -}

    -- Find the new Global Best from the updated population
    let bestCandidate = minimumBy (comparing pBestVal) newParticles 
    let (candPos, candVal) = (pBestPos bestCandidate, pBestVal bestCandidate)
    --This code lets us find the best candidate in this generation, and store is position and value

    -- Update global best if the new candidate is better
    let (newGPos, newGVal) = 
          if candVal < gBestVal currentSwarm
          then (candPos, candVal)
          else (gBestPos currentSwarm, gBestVal currentSwarm)
    --We then compare it to the global best and update if needed

    return $ Swarm newParticles newGPos newGVal

-- Updates a single particle
updateParticle :: Config -> Vector -> (Vector -> Double) -> Particle -> Rand StdGen Particle
updateParticle cfg gBest fitnessFunc p = do
    -- Generate stochastic factors r1, r2 
    r1 <- getRandomR (0.0, 1.0)
    r2 <- getRandomR (0.0, 1.0)

    -- Calculate terms for velocity update 
    let inertia   = scale (w cfg) (velocity p)
    let cognitive = scale ((c1 cfg) * r1) (sub (pBestPos p) (position p))
    let social    = scale ((c2 cfg) * r2) (sub gBest (position p))
    
    -- Update Velocity
    let newVel = add inertia (add cognitive social)

    -- Update Position [cite: 58]
    let newPos = add (position p) newVel
    
    -- Evaluate Fitness
    let newVal = fitnessFunc newPos

    -- Updates the Personal Best
    let (newPBestPos, newPBestVal) = 
          if newVal < pBestVal p
          then (newPos, newVal)
          else (pBestPos p, pBestVal p)

    return $ p { position = newPos
               , velocity = newVel
               , pBestPos = newPBestPos
               , pBestVal = newPBestVal
               }

-- Runs the PSO for a fixed number of iterations
runPSO :: Config 
       -> (Vector -> Double) -- Fitness Function
       -> Swarm              -- Initial State
       -> Int                -- Iterations
       -> Rand StdGen Swarm  -- Final State

runPSO _ _ swarm 0 = return swarm
runPSO cfg fitFunc swarm n = do
    nextSwarm <- stepSwarm cfg fitFunc swarm
    runPSO cfg fitFunc nextSwarm (n - 1)

-- Sphere as a benchmark
sphere :: Vector -> Double
sphere xs = sum (map (^2) xs)

rastrigin :: Vector -> Double
rastrigin xs = 10 * n + sum (map term xs)
  where
    n = fromIntegral (length xs)
    term x = x**2 - 10 * cos (2 * pi * x)

-- | Initialize a random swarm
initSwarm :: Int -> Int -> Rand StdGen Swarm
-- Inital amount of particles (numParticles) and dimension (dim) of each particle into a swarm
initSwarm numParticles dim = do
    -- Generates the swarm from the random particles
    ps <- replicateM numParticles (createParticle dim)
    
    -- Calculate initial global best
    let bestP = minimumBy (comparing pBestVal) ps
    return $ Swarm ps (pBestPos bestP) (pBestVal bestP)
  where
    createParticle d = do
        pos <- replicateM d (getRandomR (-10.0, 10.0))
        vel <- replicateM d (getRandomR (-1.0, 1.0))
        let val = sphere pos
        return $ Particle pos vel pos val

main :: IO ()
main = do

    let config = Config { w = 0.7, c1 = 1.4, c2 = 1.4 }
    
    -- Initialize Generator
    g <- newStdGen
    
    -- Create Initial Swarm 
    let initialInteraction = evalRand (initSwarm 100 2) g
    
    print "Initial Global Best:"
    print (gBestVal initialInteraction)

    -- Runs it for 50 Iterations
    let finalSwarm = evalRand (runPSO config rastrigin initialInteraction 50) g

    print "Final Global Best:"
    print (gBestVal finalSwarm)
    print "at position:"
    print (gBestPos finalSwarm)