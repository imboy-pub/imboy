DROP TRIGGER group_notice_reset_publication_notified ON public.group_notice;
DROP FUNCTION public.group_notice_reset_publication_notified();
ALTER TABLE public.group_notice DROP COLUMN publication_notified;
