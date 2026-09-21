import { defineConfig } from "vite";
import { plugin as elmPlugin } from "vite-plugin-elm";

export default defineConfig({
  plugins: [
    elmPlugin(),
  ],
  root: "src",
  build: {
    outDir: "../dist",
    emptyOutDir: true,
    rollupOptions: {
      output: {
        assetFileNames: "assets/[name][extname]",
      },
    },
  },
});
