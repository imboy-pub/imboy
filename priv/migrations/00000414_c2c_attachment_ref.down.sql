DROP TRIGGER trg_c2c_attachment_capture ON public.msg_store_staging;
DROP TRIGGER trg_c2c_attachment_capture ON public.msg_c2c;
DROP TRIGGER trg_c2c_attachment_capture ON public.msg_store;
DROP FUNCTION public.fn_c2c_attachment_capture();
DROP FUNCTION public.fn_c2c_attachment_key(text);
DROP TABLE public.c2c_attachment_ref;
