import js from "@eslint/js";

export default [
  js.configs.recommended,
  {
    files: ["www/src/js/**/*.js"],
    languageOptions: {
      ecmaVersion: "latest",
      sourceType: "module",
      globals: {
        document: "readonly",
        window: "readonly",
        Shiny: "readonly"
      }
    }
  }
];

