(ns com.phronemophobic.clj-webgpu.d3
  (:require [clojure.core.matrix :as mat]
            [com.phronemophobic.clj-webgpu.d3.matrix-util :as mutil]
            [clj-manifold3d.core :as mf]
            [clojure.math :as math]
            [clojure.java.io :as io]

            
            [tech.v3.datatype.functional :as dfn]
            [tech.v3.tensor :as dtt]
            [tech.v3.datatype :as dtype]
            [tech.v3.datatype.protocols :as dtype-proto]
            [tech.v3.datatype.struct :as dt-struct]
            [tech.v3.datatype.ffi :as dt-ffi]
            [tech.v3.datatype.native-buffer :as native-buffer]

            [com.phronemophobic.clogif :as gif]
            [membrane.ui :as ui]
            [membrane.skia :as skia]
            [com.phronemophobic.clj-webgpu.impl.shader :as shader]
            [com.phronemophobic.clj-webgpu.compute :as wgpu])
  (:import [manifold3d.linalg DoubleVec3 DoubleVec2 IntegerVec4Vector 
            DoubleVec3Vector DoubleVec4Vector IntegerVec3Vector IntegerVec3 MatrixTransforms DoubleVec4]
           ;;java.awt.image.BufferedImage
           )
  (:gen-class))

(declare calc-normals)

(defn mesh->verts [mesh]
  (let [pos (.vertProperties mesh)
        buf (float-array
             (eduction
              (mapcat (fn [i]
                        (eduction
                         (map (fn [j]
                                (.get pos (+ (* i 3)
                                             j))))
                         (range 3))))
              (.toIntArray (.triVerts mesh))))]
    (identity mesh)
    buf))

(defn triangle-normal
  "Calculate the normal of a triangle given its vertices."
  [[v1 v2 v3]]
  (let [edge1 (mat/sub v2 v1)
        edge2 (mat/sub v3 v1)
        normal (mat/cross edge1 edge2)]
    (mat/normalise normal)))



(defn mesh->normals [mesh]
  "Calculate normals for a sequence of triangles."
  [mesh]
  (let [pos (.vertProperties mesh)
        normals
        (float-array
         (eduction
          #_(map #(.get pos %))
          (mapcat (fn [i]
                    (eduction
                     (map (fn [j]
                            (.get pos (+ (* i 3)
                                         j))))
                     (range 3))))
          (partition-all 3)
          (partition-all 3)
          ;; off by one error sometimes?
          ;; not sure whose fault it is
          (filter #(= 3 (count %)))
          (mapcat (fn [triangle]
                    (let [norm (triangle-normal triangle)]
                      [norm norm norm])))
          cat
          (.toIntArray (.triVerts mesh))))]
    (identity pos)
    (identity mesh)
    normals))

(defn pipeline-3d [{:keys [vertex-shader
                           fragment-shader]}]
  {:primitive {:topology :TriangleList
               ;; :cullMode :Front
               :cullMode :Back
               ;; :cullMode :None
               }
   :vertex (merge
            {:entryPoint "vs_main"}
            vertex-shader)
   :fragment (merge
              {:entryPoint "fs_main"
               :targets [{:format :RGBA8UnormSrgb
                          :blend
                          {:color
                           {:srcFactor :SrcAlpha
                            :dstFactor :OneMinusSrcAlpha
                            :operation :Add}
                           :alpha
                           {:srcFactor :Zero
                            :dstFactor :One
                            :operation :Add}}
                          :writeMask :All}]}
              fragment-shader)
   :depthStencil {:stencilReadMask 0
                  :stencilWriteMask 0
                  :depthBias 0
                  :depthBiasSlopeScale 0
                  :depthBiasClamp 0
                  :depthWriteEnabled 1
                  :depthCompare :Less
                  :format :Depth24Plus
                  :stencilBack {:compare :Always
                                :failOp  :Keep
                                :depthFailOp :Keep
                                :passOp :Keep}
                  :stencilFront {:compare :Always
                                 :failOp  :Keep
                                 :depthFailOp :Keep
                                 :passOp :Keep}}
   :multisample {:count (int 1)
                 :mask (int -1)
                 :alphaToCoverageEnabled (int 0)}})


(defn render-pass-3d [{:keys [depth-texture-view texture-view]}]
  {:depthStencilAttachment
   {:depthClearValue 1.0
    :depthLoadOp :Clear
    :depthStoreOp :Store
    :view depth-texture-view}
   :colorAttachments
   [{:view texture-view
     :loadOp :Clear
     :resolveTarget 0
     :storeOp :Store
     :clearValue 
     #_{:r 1
      :g 1
      :b 1
      :a 1}
     {:r 0.05
      :g 0.05
      :b 0.05
      :a 1}
     #_{:r 0.9
        :g 0.1
        :b 0.2
        :a 1.0}}]})


(defn extents
  "Returns a map with :minx, :miny, :minz, :maxx, :maxy, and :maxz"
  [verts]
  (transduce
   (comp (partition-all 3))
   (completing
    (fn [{:keys [minx miny minz maxx maxy maxz]} [x y z]]
      {:minx (min minx x)
       :miny (min miny y)
       :minz (min minz z)
       :maxx (max maxx x)
       :maxy (max maxy y)
       :maxz (max maxz z)}))
   {:minx Double/POSITIVE_INFINITY
    :miny Double/POSITIVE_INFINITY
    :minz Double/POSITIVE_INFINITY

    :maxx Double/NEGATIVE_INFINITY
    :maxy Double/NEGATIVE_INFINITY
    :maxz Double/NEGATIVE_INFINITY}
   verts))

(defn extents2
    "Returns a map with :minx, :miny, :minz, :maxx, :maxy, and :maxz"
  [mesh]
  (let [
        buf (native-buffer/wrap-address 
             (-> (.vertProperties mesh) .data .address)
             (* 4 (.size (.vertProperties mesh)))
             :float32
             (dtype-proto/platform-endianness)
             nil)
        ten (-> (dtt/->tensor buf)
                (dtt/reshape [(quot (.size (.vertProperties mesh)) 3)
                              3]))
        
        [maxx maxy maxz] (dtt/reduce-axis ten #(apply dfn/max %) 0)
        [minx miny minz] (dtt/reduce-axis ten #(apply dfn/min %) 0)]
    {:minx minx
     :miny miny
     :minz minz
     
     :maxx maxx
     :maxy maxy
     :maxz maxz}))

(defn center-camera [verts]
  (let [{:keys [minx miny minz maxx maxy maxz]} (extents verts)

        ;; find largest dim
        max-size (max (- maxx minx)
                      (- maxy miny)
                      (- maxz minz))
        scale (/ 1.0 max-size)

        mat
        #_(ortho-mat minx maxx miny maxy minz maxz)
        (mat/mmul
         ;; scale largest side to 1.0
         (mutil/scale scale
                      scale
                      scale)
         ;; center at origin
         (mutil/translate (- (- minx) (/ (- maxx minx) 2))
                          (- (- miny) (/ (- maxy miny) 2))
                          (- (- minz) (/ (- maxz minz) 2))))]
    mat))

(defn normalize-object-mat [verts]
  (let [{:keys [minx miny minz maxx maxy maxz]} (extents verts)

        ;; find largest dim
        max-size (max (- maxx minx)
                      (- maxy miny)
                      (- maxz minz))
        scale (/ 1.0 max-size)

        mat
        #_(ortho-mat minx maxx miny maxy minz maxz)
        (mat/mmul
         ;; scale largest side to 1.0
         (mutil/scale scale
                      scale
                      scale)
         ;; center at origin
         (mutil/translate (- (- minx) (/ (- maxx minx) 2))
                          (- (- miny) (/ (- maxy miny) 2))
                          (- (- minz) (/ (- maxz minz) 2))))]
    mat))

(defn draw-mesh [mesh rot]
  (let [width 640
        height 640

        verts (if (instance? (class (float-array 0)) mesh)
                mesh
                (mesh->verts mesh))

        ctx (wgpu/create-context)

        shader (wgpu/create-shader ctx
                                   {:src 
                                    #_(slurp
                                     (io/resource "com/phronemophobic/clj_webgpu/shaders/model_lighting.wgsl"))
                                    (shader/preprocess-shader
                                     (io/file "../lygia")
                                     (slurp
                                      "../clj-webgpu/shaders/default.wgsl"))})
        draw-figure-pipeline
        (wgpu/create-render-pipeline ctx
                                     (pipeline-3d  {:fragment-shader {:module shader}
                                                    :vertex-shader {:module shader}}))
        
        [offscreen-texture
         offscreen-texture-view]
        (wgpu/create-texture+view ctx
                                  {:dimension :3D
                                   :size {:width width
                                          :height height
                                          :depthOrArrayLayers 1}
                                   :format :RGBA8UnormSrgb
                                   :mipLevelCount 1
                                   :sampleCount 1
                                   :usage #{:RenderAttachment :CopySrc}}
                                  {:label "offscreentexture"
                                   :baseArrayLayer 0
                                   :arrayLayerCount 1
                                   :baseMipLevel 0
                                   :mipLevelCount 1
                                   :aspect :All})

        [depth-texture
         depth-texture-view]
        (wgpu/create-texture+view ctx
                                  {:size {:width width
                                          :height height
                                          :depthOrArrayLayers 1}
                                   :mipLevelCount 1
                                   :sampleCount 1
                                   :dimension :2D
                                   :format :Depth24Plus
                                   :usage #{:RenderAttachment}}
                                  {:label "depth texture"
                                   :aspect :DepthOnly
                                   :baseArrayLayer 0
                                   :arrayLayerCount 1
                                   :baseMipLevel 0
                                   :mipLevelCount 1
                                   :format :Depth24Plus})

        model-mat (mat/mmul
                   (apply mutil/rotate rot)
                   (mutil/rotate 1 0 0) 
                   (normalize-object-mat verts))
        
        
        camera-mat (mat/mmul
                    (mutil/perspective-fov (* 1/2 Math/PI) 1 0.1 20)
                    (mutil/translate 0 0 -1))

        light-mat (do
                    (apply mutil/rotate rot))

        camera-matrix-uni (wgpu/create-buffer ctx {:usage #{:Uniform
                                                            :CopyDst}
                                                   :type :f32
                                                   :length 16})

        _ (wgpu/copy-to-buffer ctx
                               camera-matrix-uni
                               (dtype/make-container :native-heap
                                                     :float32 
                                                     (into []
                                                           cat
                                                           (mat/transpose
                                                            camera-mat))))
        
        model-matrix-uni (wgpu/create-buffer ctx {:usage #{:Uniform
                                                           :CopyDst}
                                                  :type :f32
                                                  :length 16})
        
        _ (wgpu/copy-to-buffer ctx
                               model-matrix-uni
                               (dtype/make-container :native-heap
                                                     :float32 
                                                     (into []
                                                           cat
                                                           (mat/transpose
                                                            model-mat))))

        uni2-matrix
        (dtype/make-container :native-heap
                              :float32
                              (into []
                                    cat
                                    (mat/transpose
                                     light-mat)))

        uni2 (wgpu/create-buffer ctx {:usage #{:Uniform
                                               :CopyDst}
                                      :type :f32
                                      :length 16})

        _ (wgpu/copy-to-buffer ctx uni2 uni2-matrix)

        texture (wgpu/load-texture ctx (ui/image "/Users/adrian/workspace/clj-media/Clojure_logo.png"))

        sampler (wgpu/create-sampler ctx)

        buf1 (wgpu/create-buffer ctx {:usage #{:Storage :CopyDst}
                                      :type :f32
                                      :length (alength verts)})
        
        

        _ (wgpu/copy-to-buffer ctx buf1 (dtype/make-container :native-heap :float32 verts))

        normals (mesh->normals mesh)
        normal-buf (wgpu/create-buffer ctx {:usage #{:Storage :CopyDst}
                                            :type :f32
                                            :length (alength normals)})
        _ (wgpu/copy-to-buffer ctx normal-buf (dtype/make-container :native-heap :float32 normals))
        draw-figure
        {
         :render-pass
         (render-pass-3d {:texture-view offscreen-texture-view
                          :depth-texture-view depth-texture-view})
         
         :draws [{:vertex-count (/ (alength verts) 3)
                  :pipeline draw-figure-pipeline
                  :bindings [
                             camera-matrix-uni
                             buf1
                             normal-buf
                             texture
                             sampler
                             uni2
                             model-matrix-uni
                             ]}]
         }
        _ (do (prn "submitting...")
              (flush))

        _ (wgpu/submit
           ctx
           [#_(compute-pass
               {:bindings [uni buf2 input-texture]})

            draw-figure
            ])
        _ (do (prn "we submitted!")
              (flush)) 

        ;; wait for queue to 
        _ (wgpu/poll (:device ctx) true)
        _ (do (prn "now save the texture...")
              (flush))

        buf (wgpu/save-texture2 ctx nil offscreen-texture width height)]
    buf))





(defn ^:private  apply-transform [mat verts]
  (let [pts (mat/transpose
             (into []
                   (comp (partition-all 3)
                         (map (fn [[x y z]]
                                [x y z 1.0])))
                   verts))
        [xs ys zs ws] (mat/mmul mat pts)]
    (clojure.pprint/pprint
     [xs
      ys
      zs
      (mapv / zs ws)]
     )))

(comment
  (def my-mesh
    (-> (mf/import-mesh "/Users/adrian/Downloads/36ee14ff-06a6-47e1-9601-cbd3daf2e491.glb")))
  (def verts (mesh->verts my-mesh))
  (wgpu/save-png
   (-> (draw-mesh my-mesh)
       wgpu/->buffered-image)
   "draw-mesh.png")

  (center-camera
   (-> (mesh->verts (cube 10 20 30))
       
       
       )

   (defn )

   (-> (mf/cube 10 10 10)
       mf/get-mesh
       (mesh->verts))

   )
  (animate (-> (mf/cube 10 10 10)
               mf/get-mesh
               ))

  (clojure.pprint/pprint
   (let [verts (-> (mf/cube 10 20 30)
                   mf/get-mesh
                   (mesh->verts))]
     (apply-transform
      (center-camera verts)
      verts)))
  ,)






(comment
  (def my-mesh (mf/import-mesh "/Users/adrian/Downloads/Klein_Smoother_no_base.STL"))
  (animate my-mesh)
  ,)
(defn -main [& args]
  
  (let [;; mesh (mf/import-mesh "/Users/adrian/Downloads/36ee14ff-06a6-47e1-9601-cbd3daf2e491.glb")
        mesh (mf/import-mesh "/Users/adrian/Downloads/Klein_Smoother_no_base.STL")
        #_#_mesh (-> (mf/difference
                      (mf/cube [5 5 5] true)
                      (mf/cylinder 10
                                   5))
                     mf/get-mesh)
        
        _ (wgpu/create-context)
        native-buf (time (draw-mesh mesh [0 0 0]))
        [w h] [640 640]
        buf (byte-array (native-buffer/native-buffer-byte-len native-buf))
        _ (dtype/copy! native-buf buf)
        pm (skia/pixmap 0 buf w h  skia/kRGBA_8888_SkColorType skia/kUnpremul_SkAlphaType (* w 4))]
    (skia/save-image "doesitwork2.png" pm)
    )
  (prn "done"))


(comment
  (-main)
  
  (defn perspective-camera [{:keys [near far fov aspect]}])
  (defn directional-light [{:keys [pos color intensity]}])
  
  ;; shaders namespace with include support wgsl
  
  
  (render
   {:camera (perspective-camera {})
    ;; :lights [(directional-light {})]
    :scene
    [{:mesh (mesh)
      :material (pbr)}
     (cube)]})
  ,)

(defn init! [{:keys [width height] :as ctx}]
  (let [gpu-context (wgpu/create-context)

        [offscreen-texture
         offscreen-texture-view]
        (wgpu/create-texture+view gpu-context
                                  {:dimension :3D
                                   :size {:width width
                                          :height height
                                          :depthOrArrayLayers 1}
                                   :format :RGBA8UnormSrgb
                                   :mipLevelCount 1
                                   :sampleCount 1
                                   :usage #{:RenderAttachment :CopySrc}}
                                  {:baseArrayLayer 0
                                   :arrayLayerCount 1
                                   :baseMipLevel 0
                                   :mipLevelCount 1
                                   :aspect :All})

        mesh-shader (wgpu/create-shader gpu-context
                                        {:src 
                                         #_(slurp
                                            (io/resource "com/phronemophobic/clj_webgpu/shaders/model_lighting.wgsl"))
                                         (shader/preprocess-shader
                                          (io/file "../lygia")
                                          (slurp
                                           "../clj-webgpu/shaders/default3.wgsl"))})
        
        [depth-texture
         depth-texture-view]
        (wgpu/create-texture+view gpu-context
                                  {:size {:width width
                                          :height height
                                          :depthOrArrayLayers 1}
                                   :mipLevelCount 1
                                   :sampleCount 1
                                   :dimension :2D
                                   :format :Depth24Plus
                                   :usage #{:RenderAttachment}}
                                  {
                                   :aspect :DepthOnly
                                   :baseArrayLayer 0
                                   :arrayLayerCount 1
                                   :baseMipLevel 0
                                   :mipLevelCount 1
                                   :format :Depth24Plus})]
    (merge
     ctx
     {:gpu-context gpu-context
      :uniform {:view+projection (wgpu/create-buffer gpu-context
                                                     {:usage #{:Uniform
                                                               :CopyDst}
                                                      :type :f32
                                                      :length 16})
                :model (wgpu/create-buffer gpu-context {:usage #{:Uniform
                                                                 :CopyDst}
                                                        :type :f32
                                                        :length 16})}
      :render-pass (render-pass-3d {:texture-view offscreen-texture-view
                                    :depth-texture-view depth-texture})
      :texture {:screen offscreen-texture
                :depth depth-texture}
      :texture-view {:screen offscreen-texture-view
                     :depth depth-texture-view}
      
      
      :shader {:mesh mesh-shader}
      
      
      :pipeline {:mesh (wgpu/create-render-pipeline gpu-context
                                                    (-> (pipeline-3d  {:fragment-shader {:module mesh-shader}
                                                                       :vertex-shader {:module mesh-shader}})
                                                        (assoc-in [:depthStencil :depthBias] 1)
                                                        (assoc-in [:depthStencil :depthBiasSlopeScale] 0.5)))}})))


(defn check-init [_]
  (time  (init! {:width 100 :height 100}))
  (println "done."))

(defmulti prep-draw (fn [ctx draw]
                      (:type draw)))

(defmethod prep-draw :mesh [ctx draw]
  (let [{:keys [gpu-context]} ctx
        view+projection-uniform (-> ctx :uniform :view+projection)

        {:keys [mesh id model-matrix]} draw
        
        {:keys [model-uniform
                triverts
                xyz
                normals
                vertex-count]
         :as instance} 
        (if-let [instance (get-in ctx [:instance id])]
          instance
          (let [triverts (.triVerts mesh)
                triverts-buffer (wgpu/create-buffer gpu-context
                                             {:usage #{:Storage :CopyDst}
                                              :type :i32
                                              :length (.size triverts)})


                _ (wgpu/copy-to-buffer gpu-context 
                                       triverts-buffer
                                       (native-buffer/wrap-address 
                                        (-> triverts .data .address)
                                        (* 4 (.size triverts))))

                xyz (.vertProperties mesh)
                xyz-buffer (wgpu/create-buffer gpu-context
                                        {:usage #{:Storage :CopyDst}
                                         :type :f32
                                         :length (.size xyz)})
                
                _ (wgpu/copy-to-buffer gpu-context
                                       xyz-buffer
                                       (native-buffer/wrap-address 
                                        (-> xyz .data .address)
                                        (* 4 (.size xyz))))
                

                ;; we should also have a uniform specific to the normals
                ;; https://webgpufundamentals.org/webgpu/lessons/webgpu-lighting-directional.html
                ;; jump to "There is one problem which I don’t"
                normals (calc-normals mesh)
                normals-buffer (wgpu/create-buffer gpu-context
                                                   {:usage #{:Storage :CopyDst}
                                                    :type :f32
                                                    :length (count normals)})
                
                _ (wgpu/copy-to-buffer gpu-context
                                       normals-buffer
                                       normals)
                
                model-uniform (wgpu/create-buffer gpu-context
                                                  {:usage #{:Uniform
                                                            :CopyDst}
                                                   :type :f32
                                                   :length 16})]
            
            
            {:vertex-count (.size triverts)
             :triverts triverts-buffer
             :normals normals-buffer
             :xyz xyz-buffer
             :model-uniform model-uniform}))
        ctx (assoc-in ctx [:instance id] instance)
        
        model-matrix (:model-matrix draw)
        _ (wgpu/copy-to-buffer gpu-context
                               model-uniform
                               (dtype/make-container :native-heap
                                                     :float32 
                                                     (into []
                                                           cat
                                                           (mat/transpose
                                                            (or model-matrix
                                                                (mutil/identity))))))
        
        
        gpu-draw {:vertex-count vertex-count
                  :pipeline (-> ctx :pipeline :mesh)
                  :bindings [view+projection-uniform
                             triverts
                             xyz
                             normals
                             model-uniform]}]
    [ctx gpu-draw]))

(defmethod prep-draw :wireframe [ctx draw]
  (let [{:keys [gpu-context]} ctx
        view+projection-uniform (-> ctx :uniform :view+projection)

        {:keys [mesh id model-matrix]} draw
        
        [ctx shader-module]
        (if-let [shader-module (-> ctx :shader :wireframe)]
          [ctx shader-module]
          (let [shader-module (wgpu/create-shader gpu-context
                                                  {:src (slurp "../clj-webgpu/shaders/wireframe.wgsl")})]
            [(assoc-in ctx [:shader :wireframe] shader-module)
             shader-module]))

        {:keys [model-uniform
                alpha-threshold-uniform
                thickness-uniform
                triverts
                xyz
                normals
                vertex-count
                pipeline]
         :as instance} 
        (if-let [instance (get-in ctx [:instance id])]
          instance
          (let [triverts (.triVerts mesh)
                triverts-buffer (wgpu/create-buffer gpu-context
                                             {:usage #{:Storage :CopyDst}
                                              :type :i32
                                              :length (.size triverts)})


                _ (wgpu/copy-to-buffer gpu-context 
                                       triverts-buffer
                                       (native-buffer/wrap-address 
                                        (-> triverts .data .address)
                                        (* 4 (.size triverts))))

                xyz (.vertProperties mesh)
                xyz-buffer (wgpu/create-buffer gpu-context
                                        {:usage #{:Storage :CopyDst}
                                         :type :f32
                                         :length (.size xyz)})
                
                _ (wgpu/copy-to-buffer gpu-context
                                       xyz-buffer
                                       (native-buffer/wrap-address 
                                        (-> xyz .data .address)
                                        (* 4 (.size xyz))))
                

                ;; we should also have a uniform specific to the normals
                ;; https://webgpufundamentals.org/webgpu/lessons/webgpu-lighting-directional.html
                ;; jump to "There is one problem which I don’t"
                normals (calc-normals mesh)
                normals-buffer (wgpu/create-buffer gpu-context
                                                   {:usage #{:Storage :CopyDst}
                                                    :type :f32
                                                    :length (count normals)})
                
                _ (wgpu/copy-to-buffer gpu-context
                                       normals-buffer
                                       normals)
                
                model-uniform (wgpu/create-buffer gpu-context
                                                  {:usage #{:Uniform
                                                            :CopyDst}
                                                   :type :f32
                                                   :length 16})
                
                thickness-uniform (wgpu/create-buffer gpu-context
                                                      {:usage #{:Uniform
                                                                :CopyDst}
                                                       :type :f32
                                                       :length 1})
                alpha-threshold-uniform (wgpu/create-buffer gpu-context
                                                            {:usage #{:Uniform
                                                                      :CopyDst}
                                                             :type :f32
                                                             :length 1})
                
                pipeline
                (wgpu/create-render-pipeline
                 gpu-context
                 (-> (pipeline-3d {:fragment-shader
                                   {:module shader-module}
                                   :vertex-shader
                                   {:module shader-module}})
                     (assoc-in [:depthStencil :depthCompare] :LessEqual)))]
            
            
            {:vertex-count (.size triverts)
             :triverts triverts-buffer
             :normals normals-buffer
             :xyz xyz-buffer
             :model-uniform model-uniform
             :thickness-uniform thickness-uniform
             :alpha-threshold-uniform alpha-threshold-uniform
             :pipeline pipeline}))
        ctx (assoc-in ctx [:instance id] instance)
        
        model-matrix (:model-matrix draw)
        _ (wgpu/copy-to-buffer gpu-context
                               model-uniform
                               (dtype/make-container :native-heap
                                                     :float32 
                                                     (into []
                                                           cat
                                                           (mat/transpose
                                                            (or model-matrix
                                                                (mutil/identity))))))
        
        
        gpu-draw {:vertex-count vertex-count
                  :pipeline pipeline
                  :bindings [view+projection-uniform
                             triverts
                             xyz
                             normals
                             model-uniform
                             thickness-uniform
                             alpha-threshold-uniform]}]
    (wgpu/copy-to-buffer gpu-context
                         thickness-uniform
                         (dtype/make-container :native-heap
                                               :float32
                                               [(or (:thickness draw)
                                                    2)]))
    (wgpu/copy-to-buffer gpu-context
                         alpha-threshold-uniform
                         (dtype/make-container :native-heap
                                               :float32
                                               [(or (:alpha-threshold draw )
                                                    0.5)]))
    
    [ctx gpu-draw]))

(defmethod prep-draw :render-shader [ctx draw]
  (let [{:keys [gpu-context]} ctx
        {:keys [id bindings drawf shader]} draw
        
        [ctx shader-module]
        (if-let [shader-module (-> ctx :shader (get shader))]
          [ctx shader-module]
          (let [shader-module (wgpu/create-shader gpu-context
                                                  {:src (if-let [resource (:resource shader)]
                                                          (slurp resource)
                                                          (:src shader))})]
            [(assoc-in ctx [:shader shader] shader-module)
             shader-module]))

        {:keys [buffers pipeline]
         :as instance} 
        (if-let [instance (get-in ctx [:instance id])]
          instance
          (let [;; create buffers
                buffers
                (into {}
                      (map (fn [[k {:keys [type opts] :as m}]]
                             [k (case type
                                  :sampler (wgpu/create-sampler gpu-context)
                                  
                                  :texture (wgpu/load-texture gpu-context
                                                              (:view m))
                                  
                                  :buffer
                                  (let [buffer (wgpu/create-buffer gpu-context
                                                                   opts)]
                                    (when-let [data (:data m)]
                                      (wgpu/copy-to-buffer gpu-context
                                                           buffer
                                                           data))
                                    buffer))]))
                      bindings)
                
                pipeline
                (wgpu/create-render-pipeline
                 gpu-context
                 (pipeline-3d {:fragment-shader
                               {:module shader-module}
                               :vertex-shader
                               {:module shader-module}}))]
            {:buffers buffers
             :pipeline pipeline}))
        ctx (assoc-in ctx [:instance id] instance)
        
        
        gpu-draw (drawf ctx buffers)
        gpu-draw (merge
                  {:pipeline pipeline}
                  gpu-draw)
        #_{:vertex-count vertex-count
                  :pipeline (-> ctx :pipeline :mesh)
                  :bindings [camera-uniform
                             vertex-buffer
                             normal-buffer
                             model-uniform
                             
                             ]}]
    (doseq [[buffer data] (:data gpu-draw)]
      (wgpu/copy-to-buffer gpu-context
                           buffer
                           data))
    [ctx gpu-draw]))

(defn draw! [ctx scene] 
  (let [gpu-context (:gpu-context ctx)
        view+projection-uniform (-> ctx :uniform :view+projection)
        
        [ctx view+projection-buf] (if-let [view+projection-buf (:view+projection-buf ctx)]
                                    [ctx view+projection-buf]
                                    (let [view+projection-buf (dtype/make-container :native-heap
                                                                                    :float32 
                                                                                    16)]
                                      [(assoc ctx :view+projection-buf view+projection-buf)
                                       view+projection-buf]))
        
        
        ctx (assoc ctx :camera (:camera scene))
        ctx (assoc ctx :projection (:projection scene))
        
        _ (wgpu/copy-to-buffer gpu-context
                               view+projection-uniform
                               (dtype/copy! 
                                (let [camera-mat (mutil/->matrix (:camera scene))
                                      projection-mat (mutil/->matrix (assoc (:projection scene)
                                                                      :width (:width ctx)
                                                                      :height (:height ctx)))
                                      mat (mat/mmul
                                           projection-mat
                                           (mat/inverse camera-mat))]
                                  (into []
                                        cat
                                        (mat/transpose mat)))
                                view+projection-buf))
        
        
        [ctx gpu-draws]
        (loop [ctx ctx
               draws (seq (:draw scene))
               gpu-draws []]
          (if (not draws)
            [ctx gpu-draws]
            (let [draw (first draws)]
              (if draw
                (let [[ctx gpu-draw] (prep-draw ctx draw)]
                  (recur ctx (next draws) (conj gpu-draws gpu-draw)))
                ;; draw is nil
                ;; continue
                (recur ctx (next draws) gpu-draws)))))
        
        draw-pass {:render-pass (:render-pass ctx)
                   :draws gpu-draws}]
    (wgpu/submit gpu-context
                 [draw-pass])
    ctx))

(defn ctx->pixmap [ctx pm]
  (let [{:keys [gpu-context width height]} ctx
        offscreen-texture (-> ctx :texture :screen)
        pm (wgpu/save-texture3 gpu-context pm offscreen-texture width height)]
    pm))

(defn check-draw [_]
  (let [ctx (init! {:width 640 :height 640})
        
        my-mesh
        (-> (mf/cube [1 1 1 ] true)
                    (mf/get-mesh))
        #_(mf/import-mesh "/Users/adrian/Downloads/Klein_Smoother_no_base.STL")

        ctx (draw! 
             ctx
             {:camera {:translate {:z 10}
                       :type :camera/first-person}
              :projection {:type :projection/perspective}
              :draw 
              (into []
                    (map (fn [i]
                           {:id (random-uuid)
                            :type :mesh
                            :mesh my-mesh
                            #_#_:model-matrix
                            (mat/mmul
                             (mutil/translate i 0 (* 2 i))
                             (mutil/rotate 1 0 0)
                             (normalize-object-mat verts)
                             )}))
                    (range 1))})
        
        pm (ctx->pixmap ctx nil)]
    (skia/save-image "woohoo.png" pm)
    (prn "done")))


(defn check-redraw [_]
  (let [width 441
        height 517
        ctx (init! {:width width :height height})
        
        my-mesh (-> #_(mf/sphere 1 100)
                    (mf/cube 1 1 1 true)
                    mf/get-mesh)
        #_(mf/import-mesh "/Users/adrian/Downloads/Klein_Smoother_no_base.STL")
        verts (mesh->verts my-mesh)

        pm* (volatile! (ctx->pixmap ctx nil))
        ctx* (volatile! ctx)
        camera* (volatile! 
                 {:type :camera/first-person
                  ;; :rotate {:y Math/PI}
                  :translate {:x 0
                              :y 0
                              :z -1}})
        
        draws [{:id [:mesh 0]
                :type :mesh
                :mesh my-mesh
                :model-matrix (mutil/translate 0 0 -10)}
               {:id [:mesh 1]
                :type :mesh
                :mesh (-> (mf/sphere 1 100)
                          mf/get-mesh)
                :model-matrix
                (mat/mmul
                 (mutil/translate 0 3 -10))}
               {:id [:mesh 2]
                :type :mesh
                :mesh (-> (mf/difference (mf/cylinder 3 1 1 100 true)
                                         (mf/sphere 1.2 100 ))
                          mf/get-mesh)
                :model-matrix
                (mat/mmul
                 (mutil/translate -3 0 -10))}]
        view-fn (fn []
                  (time
                   (do
                     (vswap! ctx* draw!
                             {:camera @camera*
                              :projection {:type :projection/perspective}
                              :draw draws})
                     (let [pm (vreset! pm* (ctx->pixmap @ctx* @pm*))]
                       [(ui/on
                         :key-press
                         (fn [s]
                           (prn s)
                           (let [dist 0.1]
                             (case s
                               ("w" :kp_8) (vswap! camera* update-in [:translate :z] - dist)
                               ("s" :kp_2) (vswap! camera* update-in [:translate :z] + dist)
                               
                               :left (vswap! camera* update-in [:translate :x] - dist)
                               :right (vswap! camera* update-in [:translate :x] + dist)
                               :up (vswap! camera* update-in [:translate :y] + dist)
                               :down (vswap! camera* update-in [:translate :y] - dist)
                               nil)))
                         pm)
                        (ui/translate
                         10 50
                         (ui/label (pr-str @camera*)))]))))
        ]

    (skia/run-sync view-fn
                   {:window-start-width width
                    :window-start-height height})

    (prn "done")
    (shutdown-agents)))


(defn check-draw-shader [_]
  (let [width 441
        height 517
        ctx (init! {:width width :height height})
        

        pm* (volatile! (ctx->pixmap ctx nil))
        ctx* (volatile! ctx)
        camera* (volatile! 
                 {:type :camera/first-person
                  :translate {:x 0
                              :y 5
                              :z 0}
                  :rotate {;; :y Math/PI
                           :y 0
                           :z 0
                           :x (/ Math/PI -8)}})
        sphere-mat* (volatile! (mutil/translate 0 0 -10))
        
        camera-inverse-buf (dtype/make-container :native-heap
                                                 :float32 
                                                 16)
        grid-size-buf (dtype/make-container :native-heap
                                            :float32 
                                            [1.0])

        my-draw {:id (random-uuid)
                 :type :render-shader
                 :bindings {:camera-inverse {:type :buffer
                                             :opts {:usage #{:Uniform
                                                             :CopyDst}
                                                    :type :f32
                                                    :length 16}}
                            :grid-size {:type :buffer
                                        :opts {:usage #{:Uniform
                                                        :CopyDst}
                                               :type :f32
                                               :length 1}
                                        :data grid-size-buf}}
                 
                 :drawf (fn [ctx bindings]
                          {:vertex-count 6
                           :data {(:camera-inverse bindings)
                                  (dtype/copy! 
                                   (into []
                                         cat
                                         (mat/transpose
                                          (mat/inverse
                                           (let [camera-mat (mutil/->matrix (:camera ctx))
                                                 projection-mat (mutil/->matrix (assoc (:projection ctx)
                                                                                 :width (:width ctx)
                                                                                 :height (:height ctx)))
                                                 mat (mat/mmul
                                                      projection-mat
                                                      (mat/inverse camera-mat))]
                                             mat))))
                                   camera-inverse-buf)}
                           :bindings [(-> ctx :uniform :view+projection)
                                      (:camera-inverse bindings)
                                      (:grid-size bindings)]})
                 :shader {:resource "../clj-webgpu/shaders/grid.wgsl"}}
        
        view-fn (fn []
                  (do ;; time
                   (do
                     (vswap! ctx* draw!
                             {:camera @camera*
                              :projection {:type :projection/perspective}
                              :draw 
                              [
                               {:id [:mesh 1]
                                :type :mesh
                                :mesh (-> (mf/sphere 1 100)
                                          mf/get-mesh)
                                :model-matrix @sphere-mat*}
                               my-draw]})
                     (let [pm (vreset! pm* (ctx->pixmap @ctx* @pm*))]
                       (ui/on
                        :key-press
                        (fn [s]
                          ;; (prn s)
                          (let [dist 0.12]
                            (case s
                              ("w" :kp_8) (vswap! camera* update-in [:rotate :x] - (/ Math/PI 10))
                              ("s" :kp_2) (vswap! camera* update-in [:rotate :x] + (/ Math/PI 10))
                              ("a" ) (vswap! camera* update-in [:rotate :y] - 0.005)
                              ("d" ) (vswap! camera* update-in [:rotate :y] + 0.005)
                               
                               :left (vswap! camera* update-in [:translate :x] - dist)
                               :right (vswap! camera* update-in [:translate :x] + dist)
                               :up (vswap! camera* update-in [:translate :y] + dist)
                               :down (vswap! camera* update-in [:translate :y] - dist)

                              nil)))
                        pm)))))]
    (skia/run-sync view-fn
                   {:window-start-width width
                    :window-start-height height})

    (prn "done")
    (System/exit 0)))


(defn check-draw-texture [_]
  (let [width 441
        height 517
        ctx (init! {:width width :height height})
        
        my-mesh (-> (mf/sphere 1 100)
                    mf/get-mesh)
        verts (dtype/make-container 
               :native-heap :float32
               (mesh->verts my-mesh))
        normals (dtype/make-container 
                 :native-heap :float32
                 (mesh->normals my-mesh))

        pm* (volatile! (ctx->pixmap ctx nil))
        ctx* (volatile! ctx)
        camera* (volatile! 
                 {:type :camera/first-person
                  :rotate {;; :y Math/PI
                           }
                  :translate {:x 0
                              :y 0
                              :z -1}})
        
        draw-texture {:id (random-uuid)
                      :type :render-shader
                      :bindings {:texture {:type :texture
                                           :view 
                                           #_(ui/image "/Users/adrian/workspace/clj-media/Clojure_logo.png")
                                           (ui/label (slurp "deps.edn"))}
                                 :model-matrix {:type :buffer
                                                :opts {:usage #{:Uniform
                                                                :CopyDst}
                                                       :type :f32
                                                       :length 16}
                                                :data (dtype/make-container :native-heap
                                                                            :float32 
                                                                            (into []
                                                                                  cat
                                                                                  (mat/transpose
                                                                                   (mutil/translate
                                                                                    0 0 -10))))}
                                 :sampler {:type :sampler}
                                 :verts {:type :buffer
                                         :opts {:usage #{:Storage :CopyDst}
                                                :type :f32
                                                :length (count verts)}
                                         :data verts}
                                 :normals {:type :buffer
                                           :opts {:usage #{:Storage :CopyDst}
                                                  :type :f32
                                                  :length (count normals)}
                                           :data normals}}
                      
                      :drawf (fn [ctx bindings]
                               {:vertex-count (quot (count verts) 3)
                                :bindings [(-> ctx :uniform :view+projection)
                                           (:model-matrix bindings)
                                           (:verts bindings)
                                           (:normals bindings)
                                           (:texture bindings)
                                           (:sampler bindings)]})
                      :shader {:resource "../clj-webgpu/shaders/texturetest.wgsl"}}
        draw-texture2 {:id (random-uuid)
                      :type :render-shader
                      :bindings {:texture {:type :texture
                                           :view 
                                           (ui/image "/Users/adrian/workspace/clj-media/Clojure_logo.png")}
                                 :model-matrix {:type :buffer
                                                :opts {:usage #{:Uniform
                                                                :CopyDst}
                                                       :type :f32
                                                       :length 16}
                                                :data (dtype/make-container :native-heap
                                                                            :float32 
                                                                            (into []
                                                                                  cat
                                                                                  (mat/transpose
                                                                                   (mutil/translate
                                                                                    0 2 -10))))}
                                 :sampler {:type :sampler}
                                 :verts {:type :buffer
                                         :opts {:usage #{:Storage :CopyDst}
                                                :type :f32
                                                :length (count verts)}
                                         :data verts}
                                 :normals {:type :buffer
                                           :opts {:usage #{:Storage :CopyDst}
                                                  :type :f32
                                                  :length (count normals)}
                                           :data normals}}
                      
                      :drawf (fn [ctx bindings]
                               {:vertex-count (quot (count verts) 3)
                                :bindings [(-> ctx :uniform :view+projection)
                                           (:model-matrix bindings)
                                           (:verts bindings)
                                           (:normals bindings)
                                           (:texture bindings)
                                           (:sampler bindings)]})
                      :shader {:resource "../clj-webgpu/shaders/texturetest.wgsl"}}

        view-fn (fn []
                  (time
                   (do
                     (vswap! ctx* draw!
                             {:camera @camera*
                              :projection {:type :projection/perspective}
                              :draw 
                              [draw-texture
                               draw-texture2]})
                     (let [pm (vreset! pm* (ctx->pixmap @ctx* @pm*))]
                       (ui/on
                        :key-press
                        (fn [s]
                          (prn s)
                          (let [dist 0.12]
                            (case s
                              ("w" :kp_8) (vswap! camera* update-in [:translate :z] - dist)
                              ("s" :kp_2) (vswap! camera* update-in [:translate :z] + dist)
                              
                              :left (vswap! camera* update-in [:translate :x] - dist)
                              :right (vswap! camera* update-in [:translate :x] + dist)
                              :up (vswap! camera* update-in [:translate :y] + dist)
                              :down (vswap! camera* update-in [:translate :y] - dist)
                              nil)))
                        pm)))))
        ]
    (skia/run-sync view-fn
                   {:window-start-width width
                    :window-start-height height})

    (prn "done")
    (shutdown-agents)))


(defn calc-normals [mesh]
  
   (let [
         
         ctx (wgpu/create-context)
         
         shader (wgpu/create-shader ctx {:src (slurp "../clj-webgpu/shaders/calcnormal.wgsl")})
         pipeline
         (wgpu/create-compute-pipeline  ctx
                                        {:shader shader})
         
         
         triverts (.triVerts mesh)
         triverts-buffer (wgpu/create-buffer ctx {:usage #{:Storage
                                                           :CopyDst
                                                           :CopySrc}
                                                  :type :i32
                                                  :length (.size triverts)})
         _ (wgpu/copy-to-buffer ctx
                                triverts-buffer
                                (native-buffer/wrap-address 
                                 (-> triverts .data .address)
                                 (* 4 (.size triverts))))
         
         xyz (.vertProperties mesh)
         xyz-buffer (wgpu/create-buffer ctx {:usage #{:Storage
                                                      :CopyDst
                                                      :CopySrc}
                                             :type :f32
                                             :length (.size xyz)})
         _ (wgpu/copy-to-buffer ctx
                                xyz-buffer
                                (native-buffer/wrap-address 
                                 (-> xyz .data .address)
                                 (* 4 (.size xyz))))

         length-storage (wgpu/create-buffer ctx {:usage #{:Storage
                                                          :CopyDst
                                                          :CopySrc}
                                                 :type :i32
                                                 :length 1})
         _ (wgpu/copy-to-buffer ctx
                                length-storage
                                (dtype/make-container
                                 :native-heap
                                 :int32 [(.size triverts)]))
         
         output (wgpu/create-buffer ctx {:usage #{:Storage
                                                  :CopyDst
                                                  :CopySrc}
                                         :type :f32
                                         :length (.size triverts)})
         
         staging (wgpu/create-buffer ctx {:usage #{:MapRead
                                                   :CopyDst}
                                          :type :f32
                                          :length (.size triverts)})
         
         workgroup-size 256 
         _ (wgpu/submit
            ctx
            [{:compute-pass true
              :pipeline pipeline
              :dispatch-work-groups {:x (long (Math/ceil (/ (.size triverts)
                                                            256)))}
              :bind-groups [[triverts-buffer xyz-buffer length-storage output]]}
             {:copy-pass true
              :source output
              :destination staging}])
 
         
         ;; wait for queue to 
         _ (wgpu/poll (:device ctx) true)
         
         result (wgpu/copy-from-buffer ctx staging (dtype/make-container
                                                    :native-heap :float32 (.size triverts)))]
  
     result))

(defn check-calc-normals [_]
  (let [mesh (mf/import-mesh "/Users/adrian/Downloads/Klein_Smoother_no_base.STL")]
    (prn (count (time (calc-normals mesh))))
    (prn "done")))

(defn check-draw-wireframe [_]
  (let [width 441
        height 517
        ctx (init! {:width width :height height})
        

        pm* (volatile! (ctx->pixmap ctx nil))
        ctx* (volatile! ctx)
        show-sphere? (volatile! true)
        
        camera* (volatile! 
                 ((requiring-resolve 'com.phronemophobic.clj-webgpu.camera.orbit/make)
                  {:radius 5}))
        sphere-mat* (volatile! (mutil/translate 0 0 0))
        
        camera-inverse-buf (dtype/make-container :native-heap
                                                 :float32 
                                                 16)
        grid-size-buf (dtype/make-container :native-heap
                                            :float32 
                                            [1.0])

        mesh (-> (mf/sphere 1 100)
                 mf/get-mesh)
        view-fn (fn []
                  (do ;; time
                   (do
                     (vswap! ctx* draw!
                             {:camera @camera*
                              :projection {:type :projection/perspective}
                              :draw 
                              [
                               (when @show-sphere?
                                 {:id [:mesh 1]
                                  :type :mesh
                                  :mesh mesh
                                  :model-matrix @sphere-mat*})
                               (when @show-sphere?
                                 {:id [:wireframe 1]
                                  :type :wireframe
                                  :mesh mesh
                                  :alpha-threshold 0.5
                                  :thickness 2
                                  :model-matrix @sphere-mat*})
                               ]})
                     (let [pm (vreset! pm* (ctx->pixmap @ctx* @pm*))]
                       [
                        (ui/on
                         :mouse-down
                         (fn [_]
                           (vswap! show-sphere? not)
                           nil)
                         
                         :key-press
                         (fn [s]
                           ;; (prn s)
                           (let [dist 0.12]
                             (case s
                               ("w" :kp_8) (vswap! camera* update-in [:tilt]  - (/ Math/PI 10))
                               ("s" :kp_2) (vswap! camera* update-in [:tilt ] + (/ Math/PI 10))
                               ;; ("a" ) (vswap! camera* update-in [:rotate :y] - 0.005)
                               ;; ("d" ) (vswap! camera* update-in [:rotate :y] + 0.005)
                               
                               :left (vswap! camera* (requiring-resolve 'com.phronemophobic.clj-webgpu.camera.orbit/track) [(- dist) 0])
                               :right (vswap! camera* (requiring-resolve 'com.phronemophobic.clj-webgpu.camera.orbit/track) [(+ dist) 0])
                               ;; :up (vswap! camera* update-in [:radius] - 0.1)
                               ;; :down (vswap! camera* update-in [:radius] + 0.1)
                               :up (vswap! camera* (requiring-resolve 'com.phronemophobic.clj-webgpu.camera.orbit/track) [0 (- dist) ])
                               :down (vswap! camera* (requiring-resolve 'com.phronemophobic.clj-webgpu.camera.orbit/track) [0 (+ dist) ])


                               
                               nil)))
                         pm)
                        (ui/translate
                         4 20
                         (ui/fill-bordered
                          [1 1 1 ]
                          3
                          (ui/label (pr-str (assoc @camera* :show-sphere @show-sphere?)))))]))))]
    (skia/run-sync view-fn
                   {:window-start-width width
                    :window-start-height height})

    (prn "done")
    (System/exit 0)))

